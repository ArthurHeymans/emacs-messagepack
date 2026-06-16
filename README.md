# emacs-messagepack

`messagepack.el` is a MessagePack encoder/decoder for Emacs Lisp.

It is a new implementation rather than a drop-in replacement for the older
`msgpack.el` package.  The different package/feature prefix is intentional: it
allows the API to be stricter and more explicit without silently changing
existing `msgpack.el` users.

## Design goals

- Implement the MessagePack format families for nil, bool, signed/unsigned
  integers, floats, UTF-8 strings, binary data, arrays, maps, extensions, and
  timestamp extensions.
- Decode losslessly by default where Emacs Lisp has ambiguous native values.
  MessagePack `false` decodes to `:false`, and MessagePack `bin` decodes to a
  `messagepack-bin` wrapper.
- Make binary data explicit with `messagepack-bin-make` so arbitrary bytes are
  not accidentally encoded as UTF-8 strings.
- Prefer keyword arguments for decode policy instead of requiring global dynamic
  `let` bindings.
- Keep small endian helpers for RPC/framing users:
  `messagepack-unsigned-to-bytes`, `messagepack-signed-to-bytes`,
  `messagepack-bytes-to-unsigned`, and `messagepack-bytes-to-signed`.

## Basic API

```elisp
(require 'messagepack)

(messagepack-encode object)
(messagepack-decode bytes &key array-type map-type key-type bin-type
                    null-value false-value)
(messagepack-read &key array-type map-type key-type bin-type
                  null-value false-value)
(messagepack-decode-file file &rest read-args)
```

`messagepack-encode` returns a unibyte string.  `messagepack-decode` expects a
unibyte string and returns the first object in it.  `messagepack-read` reads one
object from the current buffer and advances point; the buffer should be unibyte.

Example:

```elisp
(messagepack-decode
 (messagepack-encode '((version . "2.0")
                       (method . "file.exists")
                       (params . ((path . "/tmp/x")))))
 :map-type 'alist
 :key-type 'symbol
 :array-type 'list)
;; => ((version . "2.0") (method . "file.exists") (params (path . "/tmp/x")))
```

## Decode options

### `:array-type`

Controls decoded MessagePack arrays:

- `list` — default
- `vector`

### `:map-type`

Controls decoded MessagePack maps:

- `alist` — default
- `plist`
- `hash-table`

### `:key-type`

Controls decoded string keys in maps:

- `nil` — infer from `:map-type`
  - `alist` -> symbols
  - `plist` -> keywords
  - `hash-table` -> strings
- `string`
- `symbol`
- `keyword`

### `:bin-type`

Controls decoded MessagePack bin values:

- `messagepack-bin` — default, returns a `messagepack-bin` wrapper and preserves
  the distinction between MessagePack `str` and `bin` on re-encode.
- `string` — returns a bare unibyte string, useful for APIs that want raw bytes
  directly.

### `:null-value` and `:false-value`

By default:

- MessagePack nil -> `nil`
- MessagePack false -> `:false`
- MessagePack true -> `t`

You can opt into JSON/old-`msgpack.el` style false-as-nil decoding:

```elisp
(messagepack-decode bytes :false-value nil)
```

Be aware that the default `:false` sentinel is reserved by the encoder:

```elisp
(messagepack-encode :false) ; MessagePack false, not string "false"
```

Use a different `messagepack-false` binding or encode the string `"false"` when
that distinction matters.

## Encoding values

Native values encode as follows:

| Lisp value | MessagePack value |
| --- | --- |
| `nil` | nil |
| `messagepack-false` default `:false` | false |
| `t` | true |
| integer | integer, smallest valid integer format |
| float | float64 |
| string | UTF-8 str |
| `messagepack-bin` | bin |
| `messagepack-ext` | ext |
| vector | array |
| hash table | map |
| non-empty alist | map |
| non-empty keyword plist | map |
| other list | array |
| symbol/keyword | string without keyword colon |

Ambiguous empty containers need wrappers because `nil` is already MessagePack
nil:

```elisp
(messagepack-encode nil)                         ; nil / c0
(messagepack-encode (messagepack-array-make nil)) ; empty array / 90
(messagepack-encode (messagepack-map-make nil))   ; empty map / 80
```

Use wrappers when the heuristic is not what you want:

```elisp
(messagepack-encode (messagepack-array-make '((a . 1))))
(messagepack-encode (messagepack-map-make '((a . 1))))
```

Binary data must be explicit:

```elisp
(let ((raw-bytes (unibyte-string 0 1 2 255)))
  (messagepack-encode `((stdin . ,(messagepack-bin-make raw-bytes)))))
```

Extension data is also explicit:

```elisp
(messagepack-encode (messagepack-ext-make 42 (unibyte-string 1 2 3)))
```

Timestamp extensions with type `-1` are decoded to Emacs time values.  Timestamp
encoding is not yet a separate high-level API; use `messagepack-ext-make` if you
need to construct a timestamp extension manually.

## Compatibility notes for `msgpack.el` users

This package intentionally changes some defaults:

- Feature and public prefix are `messagepack`, not `msgpack`.
- MessagePack false decodes to `:false` by default instead of `nil`.
- MessagePack bin decodes to a wrapper by default instead of a bare string.
- Decode policy is passed as keyword arguments, though the defaults are also
  available as custom variables.
- Empty array/map encoding requires `messagepack-array-make` or
  `messagepack-map-make`.

Projects that need old-style byte decoding can use:

```elisp
(messagepack-decode bytes :bin-type 'string :false-value nil)
```

## Tests and CI

Run the local tests with:

```sh
emacs -Q --batch -L . -l messagepack-tests.el -f ert-run-tests-batch-and-exit
```

Byte compile with:

```sh
emacs -Q --batch -L . -f batch-byte-compile messagepack.el
```

The GitHub Actions workflow also downloads and runs the MIT-licensed
[`kawanet/msgpack-test-suite`](https://github.com/kawanet/msgpack-test-suite)
decode conformance fixtures.

## License

Copyright (C) 2026 Arthur Heymans.

`messagepack.el` is free software under the GNU General Public License, either
version 3 of the License, or (at your option) any later version.  See
[`COPYING`](COPYING) for the full license text.
