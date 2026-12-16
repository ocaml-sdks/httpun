Unreleased
--------------

- client, server: support tunnels with `` `CONNECT ``
  ([#140](https://github.com/anmonteiro/httpun/pull/140))
- types: add `Headers.singleton`
  ([#146](https://github.com/anmonteiro/httpun/pull/146))
- httpun: fail to parse a status line whose reason phrase holds a control
  character other than HTAB, and a request line whose method or target holds
  one. A bare LF in the reason phrase hid the next field line in it.
- httpun: unfold obs-fold (a field line continued on the next line, which
  starts with whitespace) in responses, which failed to parse, and reject it in
  requests with a clearer error.
- httpun: read Transfer-Encoding as a list of codings, across field lines, and
  frame a message as chunked when chunked is the last coding, as in
  `Transfer-Encoding: gzip, chunked`; only a last field line of exactly
  `chunked` counted before.
- httpun: close the connection after an HTTP/1.0 message with
  Transfer-Encoding, even with `Connection: keep-alive`.
- httpun: read Connection as a list of case-insensitive options, across field
  lines: `Connection: Close` and `Connection: keep-alive, close` now close the
  connection, and `Connection: Keep-Alive` keeps an HTTP/1.0 one.
- server: close the connection after a response without a declared length,
  whose body only the connection's end delimits.
- httpun: take a Content-Length of decimal digits only: `0x10`, `1_0`, `+2` and
  the like, read as OCaml numbers before, are now invalid.
- httpun: fail to parse a field line with a bare LF or CR, or a NUL, in its
  name or value, where a bare LF in a value hid the next line in it; trim only
  spaces and tabs around a field value.

0.2.0 2024-09-04
--------------

- client: report exceptions before closing the response body
  ([#135](https://github.com/anmonteiro/httpun/pull/135))
- server: process requests after EOF
  ([#136](https://github.com/anmonteiro/httpun/pull/136))
- surface (body) write errors through `flush`
  ([#138](https://github.com/anmonteiro/httpun/pull/138))
    - `Body.Writer.flush` now takes a callback of the type
       ``([ `Written | ` Closed] -> unit)``, informing the caller whether the
       previous writes have been written or whether the output channel was
       closed.

0.1.0 2024-06-08
--------------

- Initial public release
