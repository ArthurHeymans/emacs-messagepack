;;; messagepack-tests.el --- Tests for messagepack.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Arthur Heymans

;; Author: Arthur Heymans <arthur@aheymans.xyz>
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Tests for messagepack.el.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'json)
(require 'messagepack)

(defvar messagepack-test-suite-file nil
  "Path to kawanet/msgpack-test-suite JSON file, or nil to skip it.")

(defun messagepack-test--roundtrip (value &rest options)
  "Encode and decode VALUE with OPTIONS."
  (apply #'messagepack-decode (messagepack-encode value) options))

(ert-deftest messagepack-test-scalars ()
  (should (eq nil (messagepack-decode (unibyte-string #xc0))))
  (should (eq :false (messagepack-decode (unibyte-string #xc2))))
  (should (eq nil (messagepack-decode (unibyte-string #xc2) :false-value nil)))
  (should (eq t (messagepack-decode (unibyte-string #xc3))))
  (should (equal (unibyte-string #xc0) (messagepack-encode nil)))
  (should (equal (unibyte-string #xc2) (messagepack-encode :false)))
  (should (equal (unibyte-string #xc3) (messagepack-encode t))))

(ert-deftest messagepack-test-integers ()
  (dolist (n '(0 1 127 128 255 256 65535 65536
                 -1 -32 -33 -128 -129 -32768 -32769
                 -2147483648 -2147483649
                 4294967295 4294967296
                 -9223372036854775808 9223372036854775807))
    (should (= n (messagepack-test--roundtrip n))))
  (should (equal (unibyte-string #xff) (messagepack-encode -1)))
  (should (equal (unibyte-string #xcc #x80) (messagepack-encode 128)))
  (should (equal (unibyte-string #xd0 #xdf) (messagepack-encode -33))))

(ert-deftest messagepack-test-strings-and-binary ()
  (should (equal "hello" (messagepack-test--roundtrip "hello")))
  (should (equal "éλ🙂" (messagepack-test--roundtrip "éλ🙂")))
  (let* ((bytes (unibyte-string 0 1 2 255))
         (encoded (messagepack-encode (messagepack-bin-make bytes)))
         (decoded (messagepack-decode encoded)))
    (should (equal (unibyte-string #xc4 4 0 1 2 255) encoded))
    (should (messagepack-bin-p decoded))
    (should (equal bytes (messagepack-bin-bytes decoded)))
    (should (equal bytes (messagepack-decode encoded :bin-type 'string)))
    (should (equal encoded (messagepack-encode decoded)))))

(ert-deftest messagepack-test-arrays ()
  (should (equal [1 2 3] (messagepack-test--roundtrip [1 2 3] :array-type 'vector)))
  (should (equal '(1 2 3) (messagepack-test--roundtrip [1 2 3])))
  (should (equal (unibyte-string #x90)
                 (messagepack-encode (messagepack-array-make nil)))))

(ert-deftest messagepack-test-maps ()
  (should (equal '((a . 1) (b . 2))
                 (messagepack-test--roundtrip '((a . 1) (b . 2)))))
  (should (equal '(:a 1 :b 2)
                 (messagepack-decode (messagepack-encode '((a . 1) (b . 2)))
                                     :map-type 'plist)))
  (let ((table (messagepack-decode (messagepack-encode '((a . 1) (b . 2)))
                                   :map-type 'hash-table)))
    (should (= 1 (gethash "a" table)))
    (should (= 2 (gethash "b" table))))
  ;; Regression against the older msgpack.el bug: map16/map32 headers must use
  ;; concat, not pass a byte string to `unibyte-string'.
  (let ((pairs (mapcar (lambda (i) (cons (intern (format "k%d" i)) i))
                       (number-sequence 1 16))))
    (should (= #xde (aref (messagepack-encode pairs) 0)))
    (should (equal pairs (messagepack-test--roundtrip pairs)))))

(ert-deftest messagepack-test-floats ()
  (should (= 0.15625 (messagepack-decode (unibyte-string #xca #x3e #x20 #x00 #x00))))
  (should (= 0.15625 (messagepack-decode (unibyte-string #xcb #x3f #xc4 #x00 #x00 #x00 #x00 #x00 #x00))))
  (dolist (f '(0.0 -0.0 1.1 -1.1 123.456 1.0e+INF -1.0e+INF))
    (let ((decoded (messagepack-test--roundtrip f)))
      (if (zerop f)
          (should (= (copysign 1.0 f) (copysign 1.0 decoded)))
        (should (= f decoded))))))

(ert-deftest messagepack-test-ext ()
  (let* ((ext (messagepack-ext-make 42 (unibyte-string 1 2 3)))
         (decoded (messagepack-test--roundtrip ext)))
    (should (messagepack-ext-p decoded))
    (should (= 42 (messagepack-ext-type decoded)))
    (should (equal (unibyte-string 1 2 3) (messagepack-ext-data decoded)))))

(ert-deftest messagepack-test-timestamp ()
  (let* ((seconds -1)
         (nanoseconds 123456789)
         (encoded (concat (unibyte-string #xc7 12 #xff)
                          (messagepack-unsigned-to-bytes nanoseconds 4)
                          (messagepack-signed-to-bytes seconds 8)))
         (decoded (messagepack-decode encoded)))
    (should (= seconds (floor (time-to-seconds decoded))))
    (should (= nanoseconds
               (- (car decoded) (* seconds 1000000000))))))

(ert-deftest messagepack-test-empty-containers ()
  (should (equal (unibyte-string #xc0) (messagepack-encode nil)))
  (should (equal (unibyte-string #x90)
                 (messagepack-encode (messagepack-array-make nil))))
  (should (equal (unibyte-string #x80)
                 (messagepack-encode (messagepack-map-make nil)))))

(ert-deftest messagepack-test-truncated ()
  (should-error (messagepack-decode (unibyte-string #xa5 ?h ?e))
                :type 'end-of-buffer)
  (should-not (messagepack-readable-p (unibyte-string #xa5 ?h ?e)))
  (should (messagepack-readable-p (unibyte-string #xa2 ?h ?i))))

(defun messagepack-test--hex-to-bytes (hex)
  "Convert dash-separated HEX bytes to a unibyte string."
  (apply #'unibyte-string
         (mapcar (lambda (part) (string-to-number part 16))
                 (split-string hex "-" t))))

(defun messagepack-test--json-value-to-expected (value)
  "Convert JSON test suite VALUE to the expected decoded Lisp value."
  (cond
   ((eq value :json-false) :false)
   ((eq value :json-null) nil)
   ((vectorp value)
    (vconcat (mapcar #'messagepack-test--json-value-to-expected value)))
   ((listp value)
    (mapcar (lambda (pair)
              (cons (symbol-name (car pair))
                    (messagepack-test--json-value-to-expected (cdr pair))))
            value))
   (t value)))

(defun messagepack-test--suite-entry-expected (entry)
  "Return expected decoded value for a conformance suite ENTRY."
  (cond
   ((assq 'nil entry) nil)
   ((assq 'bool entry) (if (eq (cdr (assq 'bool entry)) :json-false) :false t))
   ((assq 'binary entry)
    (messagepack-bin-make
     (messagepack-test--hex-to-bytes (cdr (assq 'binary entry)))))
   ((assq 'bignum entry)
    (string-to-number (cdr (assq 'bignum entry))))
   ((assq 'number entry) (cdr (assq 'number entry)))
   ((assq 'string entry) (cdr (assq 'string entry)))
   ((assq 'array entry)
    (vconcat (mapcar #'messagepack-test--json-value-to-expected
                     (cdr (assq 'array entry)))))
   ((assq 'map entry)
    (messagepack-test--json-value-to-expected (cdr (assq 'map entry))))
   ((assq 'timestamp entry)
    (let* ((parts (cdr (assq 'timestamp entry)))
           (seconds (aref parts 0))
           (nanoseconds (aref parts 1)))
      (cons (+ (* seconds 1000000000) nanoseconds) 1000000000)))
   ((assq 'ext entry)
    (let ((ext (cdr (assq 'ext entry))))
      (messagepack-ext-make (aref ext 0)
                            (messagepack-test--hex-to-bytes (aref ext 1)))))
   (t (error "Unsupported test suite entry: %S" entry))))

(defun messagepack-test--equal-decoded-p (expected actual)
  "Return non-nil if EXPECTED and ACTUAL decoded values are equivalent."
  (cond
   ((and (numberp expected) (numberp actual))
    (= expected actual))
   ((and (messagepack-bin-p expected) (messagepack-bin-p actual))
    (equal (messagepack-bin-bytes expected) (messagepack-bin-bytes actual)))
   ((and (messagepack-ext-p expected) (messagepack-ext-p actual))
    (and (= (messagepack-ext-type expected) (messagepack-ext-type actual))
         (equal (messagepack-ext-data expected) (messagepack-ext-data actual))))
   (t (equal expected actual))))

(ert-deftest messagepack-test-external-conformance-suite ()
  (skip-unless (and messagepack-test-suite-file
                    (file-exists-p messagepack-test-suite-file)))
  (let* ((json-object-type 'alist)
         (json-array-type 'vector)
         (json-false :json-false)
         (json-null :json-null)
         (suite (json-read-file messagepack-test-suite-file)))
    (dolist (group suite)
      (cl-loop for entry across (cdr group)
               for expected = (messagepack-test--suite-entry-expected entry)
               do (cl-loop for hex across (cdr (assq 'msgpack entry))
                           for bytes = (messagepack-test--hex-to-bytes hex)
                           for actual = (messagepack-decode bytes
                                                            :array-type 'vector
                                                            :map-type 'alist
                                                            :key-type 'string)
                           do (should (messagepack-test--equal-decoded-p
                                       expected actual)))))))

(provide 'messagepack-tests)
;;; messagepack-tests.el ends here
