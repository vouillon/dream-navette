(* The same requests, to the same application, on Dream's server and on
   navette's: both must answer the same. *)

open Lwt.Syntax
module Ws = Navette_ws.Client.Make (Httpc_lwt)

type server = {
  name : string;
  serve :
    ?tls:bool ->
    ?error_handler:Dream.error_handler ->
    ?max_body_size:int ->
    ?builtins:bool ->
    ?socket_path:string ->
    port:int ->
    stop:unit Lwt.t ->
    Dream.handler ->
    unit Lwt.t;
}

let dream =
  {
    name = "dream";
    serve =
      (fun ?tls
        ?error_handler
        ?max_body_size
        ?builtins
        ?socket_path
        ~port
        ~stop
        app
      ->
        Dream.serve ~interface:"127.0.0.1" ?tls ?error_handler ?max_body_size
          ?builtins ?socket_path ~port ~stop app);
  }

let navette =
  {
    name = "navette";
    serve =
      (fun ?tls
        ?error_handler
        ?max_body_size
        ?builtins
        ?socket_path
        ~port
        ~stop
        app
      ->
        Dream_navette.serve ~interface:"127.0.0.1" ?tls ?error_handler
          ?max_body_size ?builtins ?socket_path ~port ~stop app);
  }

(* {1 Helpers} *)

let failures = ref 0

let check name what expected actual =
  if expected <> actual then begin
    incr failures;
    Printf.printf "FAIL %s: %s: %S, not %S\n%!" name what actual expected
  end

let fail name format =
  Printf.ksprintf
    (fun m ->
      incr failures;
      Printf.printf "FAIL %s: %s\n%!" name m)
    format

let free_port () =
  let s = Unix.socket PF_INET SOCK_STREAM 0 in
  Unix.bind s (ADDR_INET (Unix.inet_addr_loopback, 0));
  let port =
    match Unix.getsockname s with ADDR_INET (_, p) -> p | _ -> assert false
  in
  Unix.close s;
  port

let connect address =
  let s =
    Lwt_unix.socket ~cloexec:true
      (Unix.domain_of_sockaddr address)
      SOCK_STREAM 0
  in
  Lwt.catch
    (fun () ->
      let+ () = Lwt_unix.connect s address in
      s)
    (fun exn ->
      let* () = Lwt_unix.close s in
      Lwt.fail exn)

let local port = Unix.ADDR_INET (Unix.inet_addr_loopback, port)

let rec wait_for ?(tries = 100) address =
  Lwt.catch
    (fun () ->
      let* s = connect address in
      Lwt_unix.close s)
    (fun exn ->
      if tries = 0 then Lwt.fail exn
      else
        let* () = Lwt_unix.sleep 0.05 in
        wait_for ~tries:(tries - 1) address)

let send_all s data =
  let rec go off =
    if off < String.length data then
      let* n = Lwt_unix.write_string s data off (String.length data - off) in
      go (off + n)
    else Lwt.return_unit
  in
  go 0

(* What comes until the other side closes, or for 2 seconds. *)
let read_all s =
  let b = Bytes.create 65536 and out = Buffer.create 1024 in
  let rec go () =
    let* n =
      Lwt.catch
        (fun () -> Lwt_unix.read s b 0 65536)
        (function
          | Unix.Unix_error (ECONNRESET, _, _) -> Lwt.return 0
          | exn -> Lwt.fail exn)
    in
    if n = 0 then Lwt.return_unit
    else begin
      Buffer.add_subbytes out b 0 n;
      go ()
    end
  in
  let+ () = Lwt.pick [ go (); Lwt_unix.sleep 2. ] in
  Buffer.contents out

(* What a server answers to [data], until it closes the connection. *)
let raw address data =
  let* s = connect address in
  Lwt.finalize
    (fun () ->
      let* () = send_all s data in
      read_all s)
    (fun () -> Lwt_unix.close s)

let with_server server ?tls ?error_handler ?max_body_size ?builtins ?socket_path
    app f =
  let port = free_port () in
  let stop, resolve = Lwt.wait () in
  let address =
    match socket_path with
    | Some path -> Unix.ADDR_UNIX path
    | None -> local port
  in
  let running =
    server.serve ?tls ?error_handler ?max_body_size ?builtins ?socket_path ~port
      ~stop app
  in
  Lwt.finalize
    (fun () ->
      let* () = Lwt.choose [ wait_for address; running ] in
      if not (Lwt.is_sleeping running) then
        failwith (server.name ^ ": the server stopped");
      Lwt_unix.with_timeout 30. (fun () -> f port))
    (fun () ->
      if Lwt.is_sleeping stop then Lwt.wakeup_later resolve ();
      running)

(* {1 The application} *)

let events = ref []
let event e = events := e :: !events

let rec wait_event ?(tries = 100) e =
  if List.mem e !events then Lwt.return_true
  else if tries = 0 then Lwt.return_false
  else
    let* () = Lwt_unix.sleep 0.05 in
    wait_event ~tries:(tries - 1) e

let rec echo_messages ws =
  let* message = Dream.receive ws in
  match message with
  | Some "close 4001" -> Dream.close_websocket ~code:4001 ws
  | Some "parts" ->
      let* () = Dream.send ~end_of_message:`Continues ws "one, " in
      let* () = Dream.send ~end_of_message:`End_of_message ws "two" in
      echo_messages ws
  | Some m ->
      let* () = Dream.send ws m in
      echo_messages ws
  | None ->
      event "websocket closed";
      Lwt.return_unit

let app =
  Dream.router
    [
      Dream.get "/" (fun _ -> Dream.html "Good morning!");
      Dream.get "/headers" (fun request ->
          let all name = String.concat "|" (Dream.headers request name) in
          Dream.respond
            ~headers:[ ("X-A", "1"); ("X-A", "2"); ("Set-Cookie", "c=d") ]
            (Printf.sprintf "%s; %s; tls %b" (all "x-one") (all "X-Two")
               (Dream.tls request)));
      Dream.get "/client" (fun request ->
          Dream.respond
            (if String.starts_with ~prefix:"127.0.0.1:" (Dream.client request)
             then "ok"
             else Dream.client request));
      Dream.post "/echo" (fun request ->
          let* body = Dream.body request in
          Dream.respond body);
      Dream.post "/echo-stream" (fun request ->
          Dream.stream (fun response ->
              let rec go () =
                let* chunk = Dream.read (Dream.body_stream request) in
                match chunk with
                | None -> Lwt.return_unit
                | Some chunk ->
                    let* () = Dream.write response chunk in
                    let* () = Dream.flush response in
                    go ()
              in
              go ()));
      Dream.post "/ignore" (fun _ -> Dream.respond "ignored");
      Dream.get "/length" (fun _ ->
          Dream.stream
            ~headers:[ ("Content-Length", "6") ]
            (fun response ->
              let* () = Dream.write response "abc" in
              Dream.write response "def"));
      Dream.get "/empty" (fun _ -> Dream.empty `No_Content);
      Dream.get "/raise" (fun _ -> failwith "oops");
      Dream.get "/forever" (fun _ ->
          Dream.stream (fun response ->
              let rec go () =
                let* () = Dream.write response (String.make 1000 'a') in
                let* () = Dream.flush response in
                let* () = Lwt_unix.sleep 0.001 in
                go ()
              in
              Lwt.catch go (fun _ ->
                  event "writer stopped";
                  Lwt.return_unit)));
      (* Does not catch the exception of its writes. *)
      Dream.get "/forever-uncaught" (fun _ ->
          Dream.stream (fun response ->
              let rec go () =
                let* () = Dream.write response (String.make 1000 'a') in
                let* () = Lwt_unix.sleep 0.001 in
                go ()
              in
              Lwt.finalize go (fun () ->
                  event "uncaught writer stopped";
                  Lwt.return_unit)));
      Dream.get "/websocket" (fun _ -> Dream.websocket echo_messages);
      Dream.get "/websocket-send" (fun _ ->
          Dream.websocket (fun ws ->
              let rec go () =
                let* () = Dream.send ws (String.make 1000 'a') in
                let* () = Lwt_unix.sleep 0.001 in
                go ()
              in
              Lwt.catch go (fun _ ->
                  event "sender stopped";
                  Lwt.return_unit)));
    ]

(* {1 Tests} *)

let show_response (r : string Httpc_lwt.response_of) =
  (* Without [Content-Length], which Dream does not send over HTTP/2:
     [test_content_length] checks it. *)
  let keep (name, _) =
    List.mem
      (String.lowercase_ascii name)
      [ "content-type"; "x-a"; "set-cookie"; "location" ]
  in
  let headers =
    List.filter keep r.headers
    |> List.map (fun (n, v) -> String.lowercase_ascii n ^ ": " ^ v)
    |> List.sort compare
  in
  let body =
    if String.length r.body > 200 then
      Printf.sprintf "%d bytes, %s" (String.length r.body)
        (Digest.to_hex (Digest.string r.body))
    else r.body
  in
  Printf.sprintf "%d [%s] %s" r.status (String.concat "; " headers) body

let request client ?headers ?body meth url =
  let+ result = Httpc_lwt.request client ?headers ?body meth url in
  match result with
  | Ok r -> show_response r
  | Error e -> "error: " ^ Httpc_lwt.error_to_string e

let large = String.init 3_000_000 (fun i -> Char.chr (i * 7 land 255))

(* The responses of a server to all these, one after the other. *)
let responses client base =
  let get ?headers path = (path, `GET, headers, None) in
  let post path (body : Httpc_lwt.body) = (path, `POST, None, Some body) in
  let stream () =
    let n = ref 0 in
    Httpc_lwt.stream (fun () ->
        incr n;
        Lwt.return
          (if !n > 50 then None else Some (String.make 1000 (Char.chr !n))))
  in
  Lwt_list.map_s
    (fun (path, meth, headers, body) ->
      let+ r = request client ?headers ?body meth (base ^ path) in
      (path, r))
    [
      get "/";
      ("/", `HEAD, None, None);
      get "/nothing";
      get "/headers" ~headers:[ ("X-One", "a"); ("X-Two", "b"); ("X-One", "c") ];
      get "/client";
      get "/length";
      get "/empty";
      get "/raise";
      post "/echo" (String "");
      post "/echo" (String "hello");
      post "/echo" (String large);
      post "/echo" (stream ());
      post "/echo-stream" (String large);
      post "/echo-stream" (stream ());
      post "/ignore" (String (String.sub large 0 100_000));
      get "/";
    ]

let client () = Httpc_lwt.create ()

(* The certificate is Dream's own, for development: it is not checked. *)
let tls_client () =
  let authenticator ?ip:_ ~host:_ _ = Ok None in
  Httpc_lwt.create ~tls:(Httpc.Client.Ocaml_tls authenticator) ()

(* [differences] are the answers of navette that are known not to be those of
   Dream. *)
let compare_servers ?(differences = []) name run =
  let* dream_answers = run dream in
  let+ navette_answers = run navette in
  if List.map fst dream_answers <> List.map fst navette_answers then
    fail name "not the same requests";
  List.iter2
    (fun (what, answer) (_, actual) ->
      match List.assoc_opt what differences with
      | None -> check name what answer actual
      | Some expected ->
          check name what expected actual;
          if answer = expected then
            fail name "%s: Dream now answers the same" what)
    dream_answers navette_answers

let test_http () =
  compare_servers "http" (fun server ->
      with_server server app (fun port ->
          responses (client ()) (Printf.sprintf "http://127.0.0.1:%d" port)))

let test_https () =
  compare_servers "https" (fun server ->
      with_server server ~tls:true app (fun port ->
          responses (tls_client ()) (Printf.sprintf "https://127.0.0.1:%d" port)))

let test_content_length () =
  let get ~tls port path =
    let client = if tls then tls_client () else client () in
    let scheme = if tls then "https" else "http" in
    let+ r =
      Httpc_lwt.request client `GET
        (Printf.sprintf "%s://127.0.0.1:%d%s" scheme port path)
    in
    match r with
    | Error e -> Httpc_lwt.error_to_string e
    | Ok r ->
        List.filter_map
          (fun (n, v) ->
            if String.lowercase_ascii n = "content-length" then Some v else None)
          r.headers
        |> String.concat ","
  in
  Lwt_list.iter_s
    (fun tls ->
      with_server navette ~tls app (fun port ->
          Lwt_list.iter_s
            (fun (path, expected) ->
              let+ actual = get ~tls port path in
              check "content-length" path expected actual)
            [ ("/", "13"); ("/length", "6"); ("/empty", ""); ("/nothing", "0") ]))
    [ false; true ]

let test_socket_path () =
  let path = Filename.temp_file "dream" ".sock" in
  Sys.remove path;
  let* () =
    compare_servers "socket_path" (fun server ->
        let+ response =
          with_server server ~socket_path:path app (fun _ ->
              raw (ADDR_UNIX path)
                "GET / HTTP/1.1\r\nHost: a\r\nConnection: close\r\n\r\n")
        in
        [
          ("status", String.sub response 0 15);
          ("body", String.sub response (String.length response - 13) 13);
          ("socket left", string_of_bool (Sys.file_exists path));
        ])
  in
  (* A socket that a program left behind is replaced; a file is not. *)
  let s = Unix.socket PF_UNIX SOCK_STREAM 0 in
  Unix.bind s (ADDR_UNIX path);
  Unix.close s;
  let* () =
    with_server navette ~socket_path:path app (fun _ -> Lwt.return_unit)
  in
  close_out (open_out path);
  let+ refused =
    Lwt.catch
      (fun () ->
        let+ () =
          navette.serve ~socket_path:path ~port:0 ~stop:Lwt.return_unit app
        in
        false)
      (fun _ -> Lwt.return_true)
  in
  if not (refused && Sys.file_exists path) then
    fail "socket_path" "a file was replaced";
  Sys.remove path

let describe (e : Dream.error) =
  Printf.sprintf "%s %s %s %s request %b respond %b"
    (match e.condition with
    | `Response r -> string_of_int (Dream.status_to_int (Dream.status r))
    | `String _ -> "string"
    | `Exn exn -> Printexc.to_string exn)
    (match e.layer with
    | `App -> "app"
    | `HTTP -> "http"
    | `HTTP2 -> "http2"
    | `TLS -> "tls"
    | `WebSocket -> "websocket")
    (match e.caused_by with `Server -> "server" | `Client -> "client")
    (match e.severity with
    | `Error -> "error"
    | `Warning -> "warning"
    | `Info -> "info"
    | `Debug -> "debug")
    (e.request <> None) e.will_send_response

(* What the error handler is told, and its page. *)
let test_errors () =
  let run ~builtins server =
    let told = ref [] in
    let page =
      Dream.error_template (fun error _ response ->
          told := describe error :: !told;
          let* () = Lwt_unix.sleep 0.01 in
          Dream.set_header response "Content-Type" Dream.text_html;
          Dream.set_body response
            (Printf.sprintf "page %d"
               (Dream.status_to_int (Dream.status response)));
          Lwt.return response)
    in
    with_server server ~builtins ~error_handler:page app (fun port ->
        let base = Printf.sprintf "http://127.0.0.1:%d" port in
        let one what f =
          told := [];
          let+ r = f () in
          [ (what, r); (what ^ ", told", String.concat ", " (List.rev !told)) ]
        in
        let c = client () in
        let get path () = request c `GET (base ^ path) in
        let* a = one "/nothing" (get "/nothing") in
        let* b = one "/raise" (get "/raise") in
        let invalid what data =
          one what (fun () ->
              let+ r = raw (local port) data in
              let has sub =
                let n = String.length sub in
                let rec go i =
                  i + n <= String.length r
                  && (String.sub r i n = sub || go (i + 1))
                in
                go 0
              in
              if r = "" then "no answer"
              else
                Printf.sprintf "400 %b, page %b" (has "HTTP/1.1 400")
                  (has "page 400"))
        in
        let* c = invalid "not a request" "GARBAGE\r\n\r\n" in
        let+ d =
          invalid "bad header" "GET / HTTP/1.1\r\nHost: a\r\nno colon\r\n\r\n"
        in
        a @ b @ c @ d)
  in
  (* Dream waits for more after a first line of one word. *)
  let invalid =
    [
      ("not a request", "400 true, page true");
      ( "not a request, told",
        "string http client warning request false respond true" );
    ]
  in
  let* () =
    compare_servers "errors" ~differences:invalid (run ~builtins:true)
  in
  (* Nor does it say which request made the application fail. *)
  let failed =
    ( "/raise, told",
      "Failure(\"oops\") http server error request true respond true" )
  in
  compare_servers "errors, no builtins" ~differences:(failed :: invalid)
    (run ~builtins:false)

let test_max_body_size () =
  compare_servers "max_body_size" (fun server ->
      with_server server ~max_body_size:1000 app (fun port ->
          let base = Printf.sprintf "http://127.0.0.1:%d" port in
          let c = client () in
          let post (body : Httpc_lwt.body) () =
            request c ~body `POST (base ^ "/echo")
          in
          let chunks =
            let n = ref 0 in
            Httpc_lwt.stream (fun () ->
                incr n;
                Lwt.return
                  (if !n > 20 then None else Some (String.make 100 'a')))
          in
          let* a = post (String (String.make 1000 'a')) () in
          let* b = post (String (String.make 1001 'a')) () in
          let* c' = post chunks () in
          let+ d = post (String "again") () in
          [ ("1000", a); ("1001", b); ("in chunks", c'); ("after", d) ]))

let ws_result = function
  | Ok x -> x
  | Error e -> failwith (Ws.error_to_string e)

let ws_connect client url =
  let+ result = Ws.connect client url in
  match ws_result result with
  | `Connected ws -> ws
  | `Rejected (r : Httpc_lwt.response) ->
      Printf.ksprintf failwith "WebSocket refused with %d" r.status

let test_websocket ~tls () =
  let name = if tls then "wss" else "ws" in
  let run server =
    events := [];
    with_server server ~tls app (fun port ->
        let url = Printf.sprintf "%s://127.0.0.1:%d/websocket" name port in
        let client = if tls then tls_client () else client () in
        let* ws = ws_connect client url in
        let show = function
          | Ok (Some (Navette_ws.Text s)) ->
              "text " ^ Digest.to_hex (Digest.string s)
          | Ok (Some (Binary s)) -> "binary " ^ Digest.to_hex (Digest.string s)
          | Ok None -> "end"
          | Error e -> Ws.error_to_string e
        in
        let ask what m =
          let* sent = Ws.send ws (Navette_ws.Text m) in
          ws_result sent;
          let+ r = Ws.receive ws in
          (what, show r)
        in
        let* a = ask "short" "hello" in
        let* b = ask "200 bytes" (String.make 200 'b') in
        let* c = ask "70000 bytes" (String.make 70_000 'c') in
        let* d = ask "1 MB" (String.make 1_000_000 'd') in
        let* e = ask "close" "close 4001" in
        let code =
          ( "code",
            match Ws.close_code ws with
            | Some c -> string_of_int c
            | None -> "none" )
        in
        let* ws = ws_connect client url in
        let* _ = Ws.close ws in
        let+ closed = wait_event "websocket closed" in
        [ a; b; c; d; e; code; ("closed by the client", string_of_bool closed) ])
  in
  let* () = compare_servers name run in
  (* Only navette joins them: Dream sends two messages. *)
  with_server navette ~tls app (fun port ->
      let url = Printf.sprintf "%s://127.0.0.1:%d/websocket" name port in
      let client = if tls then tls_client () else client () in
      let* ws = ws_connect client url in
      let* _ = Ws.send ws (Text "parts") in
      let* r = Ws.receive ws in
      (match r with
      | Ok (Some (Text "one, two")) -> ()
      | _ -> fail name "the fragments of a message are not joined");
      let+ _ = Ws.close ws in
      ())

let upgrade_request path =
  Printf.sprintf
    "GET %s HTTP/1.1\r\n\
     Host: a\r\n\
     Connection: Upgrade\r\n\
     Upgrade: websocket\r\n\
     Sec-WebSocket-Version: 13\r\n\
     Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\
     \r\n"
    path

(* A client that leaves without a word: the application learns it, and the
   server does not spin (Dream's issues 411 and 467). *)
let test_client_leaves () =
  let leave port path ~after data =
    events := [];
    let* s = connect (local port) in
    let* () = send_all s data in
    let b = Bytes.create 100 in
    let* _ = Lwt_unix.read s b 0 100 in
    let* () = send_all s after in
    let* () = Lwt_unix.sleep 0.05 in
    (* A reset, not an orderly end. *)
    Lwt_unix.setsockopt_optint s SO_LINGER (Some 0);
    let+ () = Lwt_unix.close s in
    ignore path
  in
  with_server navette app (fun port ->
      let one path ~after data expected =
        let* () = leave port path ~after data in
        let* told = wait_event expected in
        if not told then fail "client leaves" "%s: no %S" path expected;
        let before = Sys.time () in
        let+ () = Lwt_unix.sleep 0.5 in
        let used = Sys.time () -. before in
        if used > 0.2 then
          fail "client leaves" "%s: %.2f s of CPU in 0.5 s" path used
      in
      let* () =
        one "/websocket"
          (upgrade_request "/websocket")
          ~after:"" "websocket closed"
      in
      (* In the middle of a message of 100 bytes. *)
      let* () =
        one "/websocket"
          (upgrade_request "/websocket")
          ~after:"\x81\xe4\x00\x00\x00\x00abc" "websocket closed"
      in
      let* () =
        one "/websocket-send"
          (upgrade_request "/websocket-send")
          ~after:"" "sender stopped"
      in
      let* () =
        one "/forever" "GET /forever HTTP/1.1\r\nHost: a\r\n\r\n" ~after:""
          "writer stopped"
      in
      (* It is not an error of the application. Dream sets this hook at the first
         request. *)
      let hook = !Lwt.async_exception_hook in
      (Lwt.async_exception_hook :=
         fun exn ->
           fail "client leaves" "async exception %s" (Printexc.to_string exn));
      let+ () =
        one "/forever-uncaught"
          "GET /forever-uncaught HTTP/1.1\r\nHost: a\r\n\r\n" ~after:""
          "uncaught writer stopped"
      in
      Lwt.async_exception_hook := hook)

(* A request to open a WebSocket that is not valid: the error handler chooses
   the page. *)
let test_bad_handshake () =
  compare_servers "bad handshake" (fun server ->
      let told = ref [] in
      let error_handler =
        Dream.error_template (fun error _ response ->
            told := describe error :: !told;
            Dream.set_body response "page";
            Lwt.return response)
      in
      with_server server ~error_handler app (fun port ->
          let+ r =
            raw (local port)
              "GET /websocket HTTP/1.1\r\nHost: a\r\nConnection: close\r\n\r\n"
          in
          let n = String.length r in
          [
            ("status", String.sub r 0 (min n 12));
            ("body", String.sub r (max 0 (n - 4)) (min n 4));
            ("told", String.concat ", " (List.rev !told));
          ]))

let test_drain () =
  let slow_started, start = Lwt.wait () in
  let app _ =
    Lwt.wakeup_later start ();
    let* () = Lwt_unix.sleep 0.3 in
    Dream.respond "done"
  in
  let port = free_port () in
  let stop, resolve = Lwt.wait () in
  let server =
    Dream_navette.serve ~interface:"127.0.0.1" ~port ~stop ~drain_timeout:5. app
  in
  let* () = wait_for (local port) in
  let response =
    request (client ()) `GET (Printf.sprintf "http://127.0.0.1:%d/" port)
  in
  let* () = slow_started in
  Lwt.wakeup_later resolve ();
  let* () = server in
  let* accepts =
    Lwt.catch
      (fun () ->
        let* s = connect (local port) in
        let+ () = Lwt_unix.close s in
        true)
      (fun _ -> Lwt.return_false)
  in
  if accepts then fail "drain" "still accepts connections";
  let+ response = response in
  check "drain" "response" "200 [] done" response

let test_config () =
  let config = { Httpd.Server.default_config with max_target = 100 } in
  let port = free_port () in
  let stop, resolve = Lwt.wait () in
  let server =
    Dream_navette.serve ~interface:"127.0.0.1" ~port ~stop ~config app
  in
  let* () = wait_for (local port) in
  let* response =
    request (client ()) `GET
      (Printf.sprintf "http://127.0.0.1:%d/%s" port (String.make 200 'a'))
  in
  Lwt.wakeup_later resolve ();
  let+ () = server in
  if not (String.starts_with ~prefix:"414" response) then
    fail "config" "%s" response

let () =
  Dream.initialize_log ~enable:(Sys.getenv_opt "LOG" <> None) ();
  Sys.(set_signal sigpipe Signal_ignore);
  Lwt_main.run
    (Lwt_list.iter_s
       (fun (name, test) ->
         let start = Unix.gettimeofday () in
         let+ () =
           Lwt.catch test (fun exn ->
               fail name "%s" (Printexc.to_string exn);
               Lwt.return_unit)
         in
         Printf.printf "%s: %.1f s\n%!" name (Unix.gettimeofday () -. start))
       [
         ("http", test_http);
         ("https", test_https);
         ("content-length", test_content_length);
         ("socket_path", test_socket_path);
         ("errors", test_errors);
         ("max_body_size", test_max_body_size);
         ("ws", test_websocket ~tls:false);
         ("wss", test_websocket ~tls:true);
         ("client leaves", test_client_leaves);
         ("bad handshake", test_bad_handshake);
         ("drain", test_drain);
         ("config", test_config);
       ]);
  if !failures > 0 then begin
    Printf.printf "%d failures\n" !failures;
    exit 1
  end
