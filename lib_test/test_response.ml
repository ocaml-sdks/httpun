open Httpun
open Response
open Helpers

let body_length = Alcotest.of_pp Response.Body_length.pp_hum

let check =
  let alco = Alcotest.result (Alcotest.of_pp pp_hum) Alcotest.string in
  fun message ~expect input ->
    let actual =
      Angstrom.parse_string ~consume:All Httpun_private.Parse.response input
    in
    Alcotest.check alco message expect actual

let test_parse_valid () =
  check
    "OK response without headers"
    ~expect:(Ok (Response.create `OK))
    "HTTP/1.1 200 OK\r\n\r\n"

let test_parse_invalid_error () =
  check
    "OK response without a status message"
    ~expect:(Error ": char ' '")
    "HTTP/1.1 200\r\n\r\n";
  check
    "OK response without a status message"
    ~expect:(Error ": status-code empty")
    "HTTP/1.1 OK\r\n\r\n";
  check
    "OK response without a status message"
    ~expect:(Error ": status-code too long: \"999999937377999999999200\"")
    "HTTP/1.1 999999937377999999999200\r\n\r\n"

let test_parse_reason_phrase () =
  (* From RFC9112§4: reason-phrase = 1*( HTAB / SP / VCHAR / obs-text ) *)
  let ok reason = Ok (Response.create ~reason `OK) in
  check "empty" ~expect:(ok "") "HTTP/1.1 200 \r\n\r\n";
  check "spaces" ~expect:(ok " O K") "HTTP/1.1 200  O K\r\n\r\n";
  check "a tab" ~expect:(ok "O\tK") "HTTP/1.1 200 O\tK\r\n\r\n";
  check
    "obs-text"
    ~expect:(ok "\xc3\x87a va")
    "HTTP/1.1 200 \xc3\x87a va\r\n\r\n";
  (* A reader that ends the line at the LF sees a Content-Length field, which
     must not become part of the reason phrase. *)
  check
    "a bare LF"
    ~expect:(Error "eol: string")
    "HTTP/1.1 200 OK\nContent-Length: 2\r\n\r\n";
  check "a bare CR" ~expect:(Error "eol: string") "HTTP/1.1 200 OK\rX\r\n\r\n";
  check "a NUL" ~expect:(Error "eol: string") "HTTP/1.1 200 O\000K\r\n\r\n";
  check
    "a control character"
    ~expect:(Error "eol: string")
    "HTTP/1.1 200 O\001K\r\n\r\n";
  check "DEL" ~expect:(Error "eol: string") "HTTP/1.1 200 O\127K\r\n\r\n"

let test_parse_obs_fold () =
  (* From RFC9112§5.2: "A user agent that receives an obs-fold in a response
     message [...] MUST replace each received obs-fold with one or more SP
     octets prior to interpreting the field value." *)
  let ok headers =
    Ok (Response.create ~headers:(Headers.of_list headers) `OK)
  in
  check
    "a continuation line"
    ~expect:(ok [ "X-A", "b c"; "Content-Length", "2" ])
    "HTTP/1.1 200 OK\r\nX-A: b\r\n c\r\nContent-Length: 2\r\n\r\n";
  check
    "continuation lines, with tabs"
    ~expect:(ok [ "X-A", "b c d"; "X-B", "e" ])
    "HTTP/1.1 200 OK\r\nX-A: b \r\n\t c \r\n  d\r\nX-B: e\r\n\r\n";
  check
    "an empty value, then a continuation line"
    ~expect:(ok [ "X-A", "b" ])
    "HTTP/1.1 200 OK\r\nX-A:\r\n b\r\n\r\n";
  check
    "a continuation line of whitespace"
    ~expect:(ok [ "X-A", "b" ])
    "HTTP/1.1 200 OK\r\nX-A: b\r\n \r\n\r\n";
  check
    "whitespace before the first field line"
    ~expect:(Error "header: count_while1")
    "HTTP/1.1 200 OK\r\n X-A: b\r\n\r\n"

let test_parse_field_line_characters () =
  (* From RFC9110§5.5: "Field values containing CR, LF, or NUL characters are
     invalid and dangerous, due to the varying ways that implementations might
     parse and interpret those characters; a recipient of CR, LF, or NUL within
     a field value MUST either reject the message or replace each of those
     characters with SP before further processing or forwarding of that
     message." *)
  let ok headers =
    Ok (Response.create ~headers:(Headers.of_list headers) `OK)
  in
  check
    "a bare LF in a value"
    ~expect:(Error "header > eol: string")
    "HTTP/1.1 200 OK\r\nX: a\nContent-Length: 5\r\n\r\n";
  check
    "a bare CR in a value"
    ~expect:(Error "header > eol: string")
    "HTTP/1.1 200 OK\r\nX: a\rb\r\n\r\n";
  check
    "a NUL in a value"
    ~expect:(Error "header > eol: string")
    "HTTP/1.1 200 OK\r\nX: a\000b\r\n\r\n";
  check
    "a bare LF in a name"
    ~expect:(Error "header: char ':'")
    "HTTP/1.1 200 OK\r\nX\nContent-Length: 5\r\n\r\n";
  (* From RFC9110§5.5: OWS around the value is not part of it; other characters
     are. *)
  check
    "whitespace around a value"
    ~expect:(ok [ "X", "a \t b" ])
    "HTTP/1.1 200 OK\r\nX: \t a \t b \t \r\n\r\n";
  check
    "a form feed at the end of a value"
    ~expect:(ok [ "X", "a\012" ])
    "HTTP/1.1 200 OK\r\nX: a\012\r\n\r\n"

let test_body_length () =
  let check message request_method response ~expect =
    let actual = Response.body_length response ~request_method in
    Alcotest.check body_length message expect actual
  in
  let res status headers = Response.create status ~headers in
  check "requested HEAD" ~expect:(`Fixed 0L) `HEAD (res `OK Headers.empty);
  check
    "requested CONNECT"
    ~expect:`Close_delimited
    `CONNECT
    (res `OK Headers.empty);
  check
    "status: informational"
    ~expect:(`Fixed 0L)
    `GET
    (res `Continue Headers.empty);
  check
    "status: no content"
    ~expect:(`Fixed 0L)
    `GET
    (res `No_content Headers.empty);
  check
    "status: not modified"
    ~expect:(`Fixed 0L)
    `GET
    (res `Not_modified Headers.empty);
  check "no header" ~expect:`Close_delimited `GET (res `OK Headers.empty);
  check
    "single fixed"
    ~expect:(`Fixed 10L)
    `GET
    (res `OK Headers.(encoding_fixed 10));
  check
    "negative fixed"
    ~expect:(`Error `Internal_server_error)
    `GET
    (res `OK Headers.(encoding_fixed (-10)));
  check
    "multiple fixed"
    ~expect:(`Error `Internal_server_error)
    `GET
    (res `OK Headers.(encoding_fixed 10 @ encoding_fixed 20));
  check "chunked" ~expect:`Chunked `GET (res `OK Headers.encoding_chunked);
  check
    "chunked multiple times"
    ~expect:`Chunked
    `GET
    (res `OK Headers.(encoding_chunked @ encoding_chunked));
  let encoding_gzip = Headers.of_list [ "transfer-encoding", "gzip" ] in
  check
    "non-chunked transfer-encoding"
    ~expect:`Close_delimited
    `GET
    (res `OK encoding_gzip);
  check
    "chunked after non-chunked"
    ~expect:`Chunked
    `GET
    (res `OK Headers.(encoding_gzip @ encoding_chunked));
  check
    "chunked before non-chunked"
    ~expect:`Close_delimited
    `GET
    (res `OK Headers.(encoding_chunked @ encoding_gzip));
  check
    "chunked case-insensitive"
    ~expect:`Chunked
    `GET
    (res `OK Headers.(of_list [ "transfer-encoding", "CHUNKED" ]))

let test_transfer_coding_list () =
  (* From RFC9112§6.3: "If a Transfer-Encoding header field is present in a
     response and the chunked transfer coding is not the final encoding, the
     message body length is determined by reading the connection until it is
     closed by the server." The codings are a list, across field lines. *)
  let chunked = `Chunked
  and not_chunked = `Close_delimited in
  List.iter
    (fun (values, expect) ->
       let headers =
         Headers.of_list
           (List.map (fun value -> "transfer-encoding", value) values)
       in
       Alcotest.check
         body_length
         (String.concat " / " values)
         expect
         (Response.body_length
            ~request_method:`GET
            (Response.create `OK ~headers)))
    [ [ "gzip, chunked" ], chunked
    ; [ "gzip,chunked" ], chunked
    ; [ "GZIP , Chunked " ], chunked
    ; [ "gzip,\tchunked" ], chunked
    ; [ "chunked," ], chunked
    ; [ "gzip, , chunked" ], chunked
    ; [ "gzip"; "x, chunked" ], chunked
    ; [ "chunked, gzip" ], not_chunked
    ; [ "chunked"; "gzip, x" ], not_chunked
    ; [ "gzip, chunked"; "" ], chunked
    ; [ "" ], not_chunked
    ; [ "chunkedx" ], not_chunked
    ; [ "gzip chunked" ], not_chunked
    ]

let test_content_length_digits () =
  (* From RFC9110§8.6: Content-Length = 1*DIGIT *)
  List.iter
    (fun (value, expect) ->
       Alcotest.check
         body_length
         (Printf.sprintf "%S" value)
         (match expect with
         | Some n -> `Fixed n
         | None -> `Error `Internal_server_error)
         (Response.body_length
            ~request_method:`GET
            (Response.create
               `OK
               ~headers:(Headers.of_list [ "content-length", value ]))))
    [ "0", Some 0L
    ; "2", Some 2L
    ; "007", Some 7L
    ; "9223372036854775807", Some Int64.max_int
    ; "9223372036854775808", None
    ; "99999999999999999999", None
    ; "0x10", None
    ; "0o7", None
    ; "0b1", None
    ; "1_0", None
    ; "+2", None
    ; "-1", None
    ; "-0", None
    ; "", None
    ; "1 2", None
    ; "2,", None
    ]

let tests =
  [ "parse valid", `Quick, test_parse_valid
  ; "parse invalid error", `Quick, test_parse_invalid_error
  ; "parse field line characters", `Quick, test_parse_field_line_characters
  ; "parse reason phrase", `Quick, test_parse_reason_phrase
  ; "parse obs-fold", `Quick, test_parse_obs_fold
  ; "body length", `Quick, test_body_length
  ; "content-length digits", `Quick, test_content_length_digits
  ; "transfer coding list", `Quick, test_transfer_coding_list
  ]
