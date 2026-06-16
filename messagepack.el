;;; messagepack.el --- MessagePack encoder/decoder -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Arthur Heymans

;; Author: Arthur Heymans <arthur@aheymans.xyz>
;; Maintainer: Arthur Heymans <arthur@aheymans.xyz>
;; URL: https://github.com/ArthurHeymans/emacs-messagepack
;; Keywords: lisp, data
;; Package-Requires: ((emacs "27.1"))
;; Version: 0.1.0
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

;; A small MessagePack implementation for Emacs Lisp.
;;
;; The primary API is:
;;
;;   (messagepack-encode OBJECT)
;;   (messagepack-decode BYTES &key array-type map-type key-type bin-type
;;                                 null-value false-value)
;;   (messagepack-read &key array-type map-type key-type bin-type
;;                               null-value false-value)
;;
;; Unlike older Emacs MessagePack APIs, the default false value is distinct
;; from nil, so decoding is lossless by default:
;;
;;   MessagePack nil   -> nil
;;   MessagePack false -> :false
;;
;; Use `messagepack-bin-make' for MessagePack bin values and
;; `messagepack-ext-make' for extension values.

;;; Code:

(require 'cl-lib)

(defgroup messagepack nil
  "MessagePack encoder and decoder."
  :group 'lisp
  :prefix "messagepack-")

(defcustom messagepack-null nil
  "Default Lisp value used for MessagePack nil."
  :type 'sexp)

(defcustom messagepack-false :false
  "Default Lisp value used for MessagePack false.
Keep this distinct from nil if you need lossless decoding."
  :type 'sexp)

(defcustom messagepack-array-type 'list
  "Default container type for decoded MessagePack arrays.
Must be either `list' or `vector'."
  :type '(choice (const list) (const vector)))

(defcustom messagepack-map-type 'alist
  "Default container type for decoded MessagePack maps.
Must be one of `alist', `plist', or `hash-table'."
  :type '(choice (const alist) (const plist) (const hash-table)))

(defcustom messagepack-key-type nil
  "Default type for decoded string map keys.
Must be one of nil, `string', `symbol', or `keyword'.  When nil, the key
conversion is selected from `messagepack-map-type': strings for hash tables,
symbols for alists, and keywords for plists."
  :type '(choice (const :tag "Infer from map type" nil)
                 (const string)
                 (const symbol)
                 (const keyword)))

(defcustom messagepack-bin-type 'messagepack-bin
  "Default type for decoded MessagePack bin values.
Must be either `messagepack-bin' for a lossless wrapper or `string' for a
bare unibyte string."
  :type '(choice (const messagepack-bin) (const string)))

(cl-defstruct (messagepack-bin (:constructor nil)
                               (:constructor messagepack-bin--make (bytes))
                               (:copier nil))
  "Wrapper for a MessagePack bin value."
  bytes)

(defun messagepack-bin-make (bytes)
  "Return a MessagePack bin wrapper around unibyte string BYTES."
  (messagepack-bin--make (messagepack--check-unibyte-string bytes)))

(cl-defstruct (messagepack-ext (:constructor nil)
                               (:constructor messagepack-ext--make (type data))
                               (:copier nil))
  "Wrapper for a MessagePack extension value."
  type data)

(defun messagepack-ext-make (type data)
  "Return a MessagePack ext wrapper with TYPE and unibyte DATA.
TYPE must be in the signed 8-bit range [-128, 127]."
  (unless (and (integerp type) (<= -128 type 127))
    (signal 'args-out-of-range (list type -128 127)))
  (messagepack-ext--make type (messagepack--check-unibyte-string data)))

(cl-defstruct (messagepack-array (:constructor nil)
                                 (:constructor messagepack-array-make (elements))
                                 (:copier nil))
  "Wrapper forcing ELEMENTS to encode as a MessagePack array."
  elements)

(cl-defstruct (messagepack-map (:constructor nil)
                               (:constructor messagepack-map-make (pairs))
                               (:copier nil))
  "Wrapper forcing PAIRS to encode as a MessagePack map."
  pairs)

(defun messagepack--check-count (count max what)
  "Signal if COUNT exceeds MAX for WHAT."
  (unless (and (integerp count) (<= 0 count max))
    (error "%s length out of MessagePack range: %S" what count)))

(defun messagepack--check-unibyte-string (bytes)
  "Signal unless BYTES is a unibyte string, then return BYTES."
  (unless (and (stringp bytes) (not (multibyte-string-p bytes)))
    (signal 'wrong-type-argument (list 'unibyte-string-p bytes)))
  bytes)

(defun messagepack--signed-from-unsigned (unsigned size)
  "Interpret UNSIGNED as a SIZE-byte signed two's-complement integer."
  (let* ((bits (* 8 size))
         (sign-bit (ash 1 (1- bits))))
    (if (zerop (logand unsigned sign-bit))
        unsigned
      (- unsigned (ash 1 bits)))))

(defun messagepack--unsigned-to-bytes (integer size)
  "Return INTEGER as SIZE big-endian bytes."
  (let ((limit (ash 1 (* 8 size))))
    (unless (and (integerp integer) (<= 0 integer (1- limit)))
      (signal 'args-out-of-range (list integer 0 (1- limit))))
    (let ((bytes (make-string size 0))
          (index (1- size)))
      (while (>= index 0)
        (aset bytes index (logand integer #xff))
        (setq integer (ash integer -8)
              index (1- index)))
      bytes)))

(defun messagepack--signed-to-bytes (integer size)
  "Return signed INTEGER as SIZE big-endian two's-complement bytes."
  (let* ((bits (* 8 size))
         (min (- (ash 1 (1- bits))))
         (max (1- (ash 1 (1- bits)))))
    (unless (and (integerp integer) (<= min integer max))
      (signal 'args-out-of-range (list integer min max)))
    (messagepack--unsigned-to-bytes
     (if (< integer 0) (+ integer (ash 1 bits)) integer)
     size)))

(defun messagepack-read-byte ()
  "Read and return one byte from the current buffer."
  (when (eobp)
    (signal 'end-of-buffer nil))
  (prog1 (following-char)
    (forward-char 1)))

(defun messagepack-read-bytes (count)
  "Read COUNT raw bytes from the current buffer."
  (when (> (+ (point) count) (point-max))
    (goto-char (point-max))
    (signal 'end-of-buffer nil))
  (prog1 (buffer-substring-no-properties (point) (+ (point) count))
    (forward-char count)))

(defun messagepack-read-uint (size)
  "Read SIZE big-endian bytes as an unsigned integer."
  (let ((n 0))
    (dotimes (_ size n)
      (setq n (+ (ash n 8) (messagepack-read-byte))))))

(defun messagepack-read-int (size)
  "Read SIZE big-endian bytes as a signed integer."
  (messagepack--signed-from-unsigned (messagepack-read-uint size) size))

(defun messagepack-unsigned-to-bytes (integer size)
  "Return unsigned INTEGER as SIZE big-endian bytes."
  (messagepack--unsigned-to-bytes integer size))

(defun messagepack-signed-to-bytes (integer size)
  "Return signed INTEGER as SIZE big-endian two's-complement bytes."
  (messagepack--signed-to-bytes integer size))

(defun messagepack-bytes-to-unsigned (bytes)
  "Return big-endian BYTES as an unsigned integer."
  (let ((n 0))
    (cl-loop for b across bytes
             do (setq n (+ (ash n 8) b)))
    n))

(defun messagepack-bytes-to-signed (bytes)
  "Return big-endian BYTES as a signed two's-complement integer."
  (messagepack--signed-from-unsigned (messagepack-bytes-to-unsigned bytes)
                                     (length bytes)))

(defun messagepack--bits-to-float (bits exponent-bits fraction-bits bias)
  "Convert IEEE-754 BITS to an Emacs float.
EXPONENT-BITS, FRACTION-BITS, and BIAS describe the float format."
  (let* ((sign (if (zerop (logand bits (ash 1 (+ exponent-bits fraction-bits))))
                   1.0
                 -1.0))
         (fraction-mask (1- (ash 1 fraction-bits)))
         (exponent-mask (1- (ash 1 exponent-bits)))
         (fraction (logand bits fraction-mask))
         (exponent (logand (ash bits (- fraction-bits)) exponent-mask)))
    (cond
     ((= exponent exponent-mask)
      (if (zerop fraction)
          (if (< sign 0) -1.0e+INF 1.0e+INF)
        0.0e+NaN))
     ((zerop exponent)
      (if (zerop fraction)
          (copysign 0.0 sign)
        (* sign (ldexp (float fraction) (- 1 bias fraction-bits)))))
     (t
      (* sign
         (ldexp (+ 1.0 (/ (float fraction) (float (ash 1 fraction-bits))))
                (- exponent bias)))))))

(defun messagepack-read-float32 ()
  "Read a big-endian IEEE-754 binary32 float."
  (messagepack--bits-to-float (messagepack-read-uint 4) 8 23 127))

(defun messagepack-read-float64 ()
  "Read a big-endian IEEE-754 binary64 float."
  (messagepack--bits-to-float (messagepack-read-uint 8) 11 52 1023))

(defun messagepack--float64-bits (float)
  "Return the IEEE-754 binary64 representation of FLOAT as an integer."
  (let ((sign-bit (if (< (copysign 1.0 float) 0.0) (ash 1 63) 0)))
    (cond
     ((isnan float)
      (logior sign-bit #x7ff8000000000000))
     ((= (abs float) 1.0e+INF)
      (logior sign-bit #x7ff0000000000000))
     ((zerop float)
      sign-bit)
     (t
      (let* ((abs-float (abs float))
             (split (frexp abs-float))
             (mantissa (car split))
             (exponent (cdr split)))
        (if (< exponent -1021)
            ;; Subnormal: value = fraction * 2^-1074.
            (let ((fraction (round (ldexp abs-float 1074))))
              ;; Rounding the largest subnormal can produce the smallest normal.
              (if (>= fraction (ash 1 52))
                  (logior sign-bit (ash 1 52))
                (logior sign-bit fraction)))
          ;; Normal: value = (1 + fraction/2^52) * 2^(biased-1023).
          (let* ((biased (+ exponent 1022))
                 (fraction (round (* (- (* 2.0 mantissa) 1.0)
                                     (float (ash 1 52))))))
            (when (= fraction (ash 1 52))
              (setq fraction 0
                    biased (1+ biased)))
            (logior sign-bit (ash biased 52) fraction))))))))

(defun messagepack--float64-to-bytes (float)
  "Return FLOAT as big-endian IEEE-754 binary64 bytes."
  (messagepack--unsigned-to-bytes (messagepack--float64-bits float) 8))

(defun messagepack--read-utf8 (count)
  "Read COUNT bytes and decode them as UTF-8."
  (decode-coding-string (messagepack-read-bytes count) 'utf-8 t))

(defun messagepack--read-bin (count)
  "Read COUNT bytes as a MessagePack bin value."
  (let ((bytes (messagepack-read-bytes count)))
    (pcase messagepack-bin-type
      ('messagepack-bin (messagepack-bin-make bytes))
      ('string bytes)
      (other (error "Invalid messagepack-bin-type: %S" other)))))

(defun messagepack--convert-key (key)
  "Convert decoded map KEY according to the current key options."
  (if (stringp key)
      (pcase (or messagepack-key-type
                 (pcase messagepack-map-type
                   ('hash-table 'string)
                   ('alist 'symbol)
                   ('plist 'keyword)
                   (_ 'string)))
        ('string key)
        ('symbol (intern key))
        ('keyword (intern (concat ":" key)))
        (other (error "Invalid messagepack-key-type: %S" other)))
    key))

(defun messagepack--read-array (count)
  "Read a MessagePack array with COUNT elements."
  (pcase messagepack-array-type
    ('list
     (cl-loop repeat count collect (messagepack--read)))
    ('vector
     (let ((values (make-vector count nil))
           (index 0))
       (while (< index count)
         (aset values index (messagepack--read))
         (setq index (1+ index)))
       values))
    (other (error "Invalid messagepack-array-type: %S" other))))

(defun messagepack--read-map (count)
  "Read a MessagePack map with COUNT key/value pairs."
  (pcase messagepack-map-type
    ('alist
     (cl-loop repeat count
              collect (cons (messagepack--convert-key (messagepack--read))
                            (messagepack--read))))
    ('plist
     (cl-loop repeat count
              nconc (list (messagepack--convert-key (messagepack--read))
                          (messagepack--read))))
    ('hash-table
     (let ((table (make-hash-table :test 'equal :size count)))
       (cl-loop repeat count
                do (puthash (messagepack--convert-key (messagepack--read))
                            (messagepack--read)
                            table))
       table))
    (other (error "Invalid messagepack-map-type: %S" other))))

(defun messagepack--timestamp-time (seconds nanoseconds)
  "Return Emacs time value for SECONDS plus NANOSECONDS."
  (cons (+ (* seconds 1000000000) nanoseconds) 1000000000))

(defun messagepack--decode-timestamp (length data)
  "Decode MessagePack timestamp extension DATA of LENGTH."
  (pcase length
    (4
     (messagepack--timestamp-time (messagepack-bytes-to-unsigned data) 0))
    (8
     (let* ((value (messagepack-bytes-to-unsigned data))
            (nanoseconds (ash value -34))
            (seconds (logand value (1- (ash 1 34)))))
       (messagepack--timestamp-time seconds nanoseconds)))
    (12
     (let ((nanoseconds (messagepack-bytes-to-unsigned (substring data 0 4)))
           (seconds (messagepack-bytes-to-signed (substring data 4 12))))
       (messagepack--timestamp-time seconds nanoseconds)))
    (_
     (messagepack-ext-make -1 data))))

(defun messagepack--read-ext (length)
  "Read an extension value with LENGTH bytes of data."
  (let ((type (messagepack-read-int 1))
        (data (messagepack-read-bytes length)))
    (if (= type -1)
        (messagepack--decode-timestamp length data)
      (messagepack-ext-make type data))))

(defun messagepack--read ()
  "Read one MessagePack object using the current dynamic decode options."
  (let ((byte (messagepack-read-byte)))
    (cond
     ;; Fixed families.
     ((<= byte #x7f) byte)
     ((<= #x80 byte #x8f) (messagepack--read-map (logand byte #x0f)))
     ((<= #x90 byte #x9f) (messagepack--read-array (logand byte #x0f)))
     ((<= #xa0 byte #xbf) (messagepack--read-utf8 (logand byte #x1f)))
     ((<= #xe0 byte #xff) (- byte 256))
     (t
      (pcase byte
        (#xc0 messagepack-null)
        (#xc1 (error "Invalid MessagePack prefix 0xc1"))
        (#xc2 messagepack-false)
        (#xc3 t)
        (#xc4 (messagepack--read-bin (messagepack-read-uint 1)))
        (#xc5 (messagepack--read-bin (messagepack-read-uint 2)))
        (#xc6 (messagepack--read-bin (messagepack-read-uint 4)))
        (#xc7 (messagepack--read-ext (messagepack-read-uint 1)))
        (#xc8 (messagepack--read-ext (messagepack-read-uint 2)))
        (#xc9 (messagepack--read-ext (messagepack-read-uint 4)))
        (#xca (messagepack-read-float32))
        (#xcb (messagepack-read-float64))
        (#xcc (messagepack-read-uint 1))
        (#xcd (messagepack-read-uint 2))
        (#xce (messagepack-read-uint 4))
        (#xcf (messagepack-read-uint 8))
        (#xd0 (messagepack-read-int 1))
        (#xd1 (messagepack-read-int 2))
        (#xd2 (messagepack-read-int 4))
        (#xd3 (messagepack-read-int 8))
        (#xd4 (messagepack--read-ext 1))
        (#xd5 (messagepack--read-ext 2))
        (#xd6 (messagepack--read-ext 4))
        (#xd7 (messagepack--read-ext 8))
        (#xd8 (messagepack--read-ext 16))
        (#xd9 (messagepack--read-utf8 (messagepack-read-uint 1)))
        (#xda (messagepack--read-utf8 (messagepack-read-uint 2)))
        (#xdb (messagepack--read-utf8 (messagepack-read-uint 4)))
        (#xdc (messagepack--read-array (messagepack-read-uint 2)))
        (#xdd (messagepack--read-array (messagepack-read-uint 4)))
        (#xde (messagepack--read-map (messagepack-read-uint 2)))
        (#xdf (messagepack--read-map (messagepack-read-uint 4)))
        (_ (error "Invalid MessagePack prefix: 0x%02x" byte)))))))

;;;###autoload
(cl-defun messagepack-read (&key
                            (array-type messagepack-array-type)
                            (map-type messagepack-map-type)
                            (key-type messagepack-key-type)
                            (bin-type messagepack-bin-type)
                            (null-value messagepack-null)
                            (false-value messagepack-false))
  "Read one MessagePack object from the current unibyte buffer.
Point is advanced past the object.

ARRAY-TYPE, MAP-TYPE, KEY-TYPE, BIN-TYPE, NULL-VALUE, and FALSE-VALUE override
the corresponding dynamic defaults for this read and all nested values."
  (let ((messagepack-array-type array-type)
        (messagepack-map-type map-type)
        (messagepack-key-type key-type)
        (messagepack-bin-type bin-type)
        (messagepack-null null-value)
        (messagepack-false false-value))
    (messagepack--read)))

;;;###autoload
(cl-defun messagepack-decode (bytes &key
                                    (array-type messagepack-array-type)
                                    (map-type messagepack-map-type)
                                    (key-type messagepack-key-type)
                                    (bin-type messagepack-bin-type)
                                    (null-value messagepack-null)
                                    (false-value messagepack-false))
  "Decode the first MessagePack object in unibyte string BYTES.
ARRAY-TYPE, MAP-TYPE, KEY-TYPE, BIN-TYPE, NULL-VALUE, and FALSE-VALUE
are the same keyword arguments as for `messagepack-read'."
  (messagepack--check-unibyte-string bytes)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert bytes)
    (goto-char (point-min))
    (messagepack-read :array-type array-type
                      :map-type map-type
                      :key-type key-type
                      :bin-type bin-type
                      :null-value null-value
                      :false-value false-value)))

(defun messagepack-decode-file (file &rest args)
  "Decode the first MessagePack object in FILE.
ARGS are forwarded to `messagepack-read'."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (goto-char (point-min))
    (apply #'messagepack-read args)))

(defun messagepack--encode-count (count fixed-base fixed-max marker16 marker32 what)
  "Encode COUNT with MessagePack length prefixes.
Use FIXED-BASE through FIXED-MAX for fixed values, MARKER16 and MARKER32
for wider values, and report WHAT in range errors."
  (messagepack--check-count count #xffffffff what)
  (cond
   ((<= count fixed-max)
    (unibyte-string (logior fixed-base count)))
   ((<= count #xffff)
    (concat (unibyte-string marker16)
            (messagepack--unsigned-to-bytes count 2)))
   (t
    (concat (unibyte-string marker32)
            (messagepack--unsigned-to-bytes count 4)))))

(defun messagepack--encode-integer (integer)
  "Encode INTEGER as MessagePack."
  (cond
   ((<= 0 integer #x7f)
    (unibyte-string integer))
   ((<= -32 integer -1)
    (unibyte-string (+ 256 integer)))
   ((<= 0 integer #xff)
    (concat (unibyte-string #xcc) (messagepack--unsigned-to-bytes integer 1)))
   ((<= 0 integer #xffff)
    (concat (unibyte-string #xcd) (messagepack--unsigned-to-bytes integer 2)))
   ((<= 0 integer #xffffffff)
    (concat (unibyte-string #xce) (messagepack--unsigned-to-bytes integer 4)))
   ((<= 0 integer #xffffffffffffffff)
    (concat (unibyte-string #xcf) (messagepack--unsigned-to-bytes integer 8)))
   ((<= -128 integer 127)
    (concat (unibyte-string #xd0) (messagepack--signed-to-bytes integer 1)))
   ((<= (- (ash 1 15)) integer (1- (ash 1 15)))
    (concat (unibyte-string #xd1) (messagepack--signed-to-bytes integer 2)))
   ((<= (- (ash 1 31)) integer (1- (ash 1 31)))
    (concat (unibyte-string #xd2) (messagepack--signed-to-bytes integer 4)))
   ((<= (- (ash 1 63)) integer (1- (ash 1 63)))
    (concat (unibyte-string #xd3) (messagepack--signed-to-bytes integer 8)))
   (t
    (signal 'args-out-of-range
            (list integer (- (ash 1 63)) #xffffffffffffffff)))))

(defun messagepack--encode-string (string)
  "Encode STRING as a MessagePack UTF-8 str value."
  (let* ((bytes (encode-coding-string string 'utf-8))
         (length (length bytes)))
    (messagepack--check-count length #xffffffff "string")
    (concat
     (cond
      ((<= length 31)
       (unibyte-string (logior #xa0 length)))
      ((<= length #xff)
       (concat (unibyte-string #xd9)
               (messagepack--unsigned-to-bytes length 1)))
      ((<= length #xffff)
       (concat (unibyte-string #xda)
               (messagepack--unsigned-to-bytes length 2)))
      (t
       (concat (unibyte-string #xdb)
               (messagepack--unsigned-to-bytes length 4))))
     bytes)))

(defun messagepack--encode-bin (bytes)
  "Encode unibyte string BYTES as a MessagePack bin value."
  (messagepack--check-unibyte-string bytes)
  (let ((length (length bytes)))
    (messagepack--check-count length #xffffffff "bin")
    (concat
     (cond
      ((<= length #xff)
       (concat (unibyte-string #xc4)
               (messagepack--unsigned-to-bytes length 1)))
      ((<= length #xffff)
       (concat (unibyte-string #xc5)
               (messagepack--unsigned-to-bytes length 2)))
      (t
       (concat (unibyte-string #xc6)
               (messagepack--unsigned-to-bytes length 4))))
     bytes)))

(defun messagepack--encode-array (sequence)
  "Encode SEQUENCE as a MessagePack array."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert (messagepack--encode-count (length sequence) #x90 15 #xdc #xdd
                                       "array"))
    (if (vectorp sequence)
        (cl-loop for item across sequence
                 do (insert (messagepack-encode item)))
      (dolist (item sequence)
        (insert (messagepack-encode item))))
    (buffer-string)))

(defun messagepack--alist-p (object)
  "Return non-nil if OBJECT is a non-empty alist."
  (and (consp object)
       (cl-every #'consp object)))

(defun messagepack--plist-p (object)
  "Return non-nil if OBJECT is a keyword plist."
  (let ((tail object)
        (ok t))
    (while (and ok tail)
      (if (and (consp tail) (keywordp (car tail))
               (consp (cdr tail)))
          (setq tail (cddr tail))
        (setq ok nil)))
    (and ok (null tail) (consp object))))

(defun messagepack--plist-to-alist (plist)
  "Return PLIST as an alist."
  (let (alist)
    (while plist
      (push (cons (pop plist) (pop plist)) alist))
    (nreverse alist)))

(defun messagepack--encode-map (pairs)
  "Encode PAIRS as a MessagePack map."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert (messagepack--encode-count (length pairs) #x80 15 #xde #xdf "map"))
    (dolist (pair pairs)
      (insert (messagepack-encode (car pair)))
      (insert (messagepack-encode (cdr pair))))
    (buffer-string)))

(defun messagepack--encode-hash-table (table)
  "Encode hash TABLE as a MessagePack map without first building an alist."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert (messagepack--encode-count (hash-table-count table) #x80 15
                                       #xde #xdf "map"))
    (maphash (lambda (key value)
               (insert (messagepack-encode key))
               (insert (messagepack-encode value)))
             table)
    (buffer-string)))

(defun messagepack--encode-ext (ext)
  "Encode EXT as a MessagePack extension."
  (let* ((type (messagepack-ext-type ext))
         (data (messagepack-ext-data ext))
         (length (length data)))
    (messagepack--check-count length #xffffffff "ext")
    (concat
     (pcase length
       (1 (unibyte-string #xd4))
       (2 (unibyte-string #xd5))
       (4 (unibyte-string #xd6))
       (8 (unibyte-string #xd7))
       (16 (unibyte-string #xd8))
       ((guard (<= length #xff))
        (concat (unibyte-string #xc7)
                (messagepack--unsigned-to-bytes length 1)))
       ((guard (<= length #xffff))
        (concat (unibyte-string #xc8)
                (messagepack--unsigned-to-bytes length 2)))
       (_
        (concat (unibyte-string #xc9)
                (messagepack--unsigned-to-bytes length 4))))
     (messagepack--signed-to-bytes type 1)
     data)))

;;;###autoload
(defun messagepack-encode (object)
  "Return MessagePack encoding of OBJECT as a unibyte string."
  (cond
   ((eq object messagepack-null)
    (unibyte-string #xc0))
   ((eq object messagepack-false)
    (unibyte-string #xc2))
   ((eq object t)
    (unibyte-string #xc3))
   ((integerp object)
    (messagepack--encode-integer object))
   ((floatp object)
    (concat (unibyte-string #xcb) (messagepack--float64-to-bytes object)))
   ((messagepack-bin-p object)
    (messagepack--encode-bin (messagepack-bin-bytes object)))
   ((messagepack-ext-p object)
    (messagepack--encode-ext object))
   ((messagepack-array-p object)
    (messagepack--encode-array (messagepack-array-elements object)))
   ((messagepack-map-p object)
    (messagepack--encode-map (messagepack-map-pairs object)))
   ((stringp object)
    (messagepack--encode-string object))
   ((keywordp object)
    (messagepack--encode-string (substring (symbol-name object) 1)))
   ((symbolp object)
    (messagepack--encode-string (symbol-name object)))
   ((vectorp object)
    (messagepack--encode-array object))
   ((hash-table-p object)
    (messagepack--encode-hash-table object))
   ((messagepack--alist-p object)
    (messagepack--encode-map object))
   ((messagepack--plist-p object)
    (messagepack--encode-map (messagepack--plist-to-alist object)))
   ((listp object)
    (messagepack--encode-array object))
   (t
    (signal 'wrong-type-argument (list 'messagepack-encodable-p object)))))

(defun messagepack-hex-string (bytes)
  "Return lowercase hexadecimal representation of unibyte BYTES."
  (mapconcat (lambda (byte) (format "%02x" byte)) bytes ""))

(defun messagepack-readable-p (bytes)
  "Return non-nil if BYTES contain a complete first MessagePack object."
  (condition-case nil
      (progn (messagepack-decode bytes) t)
    (end-of-buffer nil)))

(provide 'messagepack)
;;; messagepack.el ends here
