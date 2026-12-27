(* Adapted from Dream's src/http, which is released under the MIT license.
   Copyright 2021 Anton Bachin. *)

open Lwt.Syntax
module Body_size_limit = Dream__server.Body_size_limit
module Helpers = Dream__server.Helpers
module Log = Dream__server.Log
module Message = Dream_pure.Message
module Server = Httpd_lwt_ssl

let log = Errors.log

(* The httpd handler that calls the application. *)
let httpd_handler ~websocket ~error_handler application (req : Server.request) =
  Log.set_up_exception_hook ();
  let client =
    match req.peer with
    | Some address -> Adapt.address_to_string address
    | None -> "unknown"
  in
  let request : Dream.request =
    Helpers.request ~client
      ~method_:
        (Dream_pure.Method.string_to_method
           (Navette_kit.Method.to_string req.meth))
      ~target:req.target ~tls:req.https ~headers:req.headers
      (Adapt.request_stream req.body)
  in
  (* [Dream.logger] shows the number of the socket. *)
  if Sys.unix then
    Option.iter
      (fun socket ->
        Message.set_field request Log.fd_field
          (Obj.magic (Lwt_unix.unix_file_descr socket) : int))
      (Server.socket req);
  let forward response =
    let+ response = Helpers.suppress_body_for_head request response in
    if Body_size_limit.exceeded request && req.protocol = `Http1 then
      Message.set_header response "Connection" "close";
    Message.set_content_length_headers response;
    Server.response
      ~headers:(Message.all_headers response)
      (Dream.status_to_int (Message.status response))
      (Adapt.response_body response)
  in
  Lwt.catch
    (fun () ->
      let* response = application request in
      match Message.get_websocket response with
      | None -> forward response
      | Some ((client_stream, _) as dream_websocket) ->
          let upgrade =
            (* Like [Dream.run], which leaves the origin to the application. *)
            Adapt.Ws.upgrade ~origins:`Any ~config:websocket
              ~headers:(Message.all_headers response)
              req
              (Adapt.websocket client_stream)
          in
          if upgrade.status = 101 then Lwt.return upgrade
          else
            let* () = Message.close_websocket dream_websocket in
            let* response =
              Errors.websocket_handshake error_handler request response
                (Printf.sprintf "WebSocket handshake refused with %i"
                   upgrade.status)
            in
            forward response)
    (fun exn ->
      let* response = Errors.uncaught error_handler request exn in
      forward response)

let check_headers next_handler request =
  let+ response = next_handler request in
  if
    List.exists
      (fun (name, _) -> String.trim name = "")
      (Dream.all_headers response)
  then
    log.warning (fun log ->
        log ~request "A response header is empty or contains only whitespace");
  response

let is_loopback interface = interface = "localhost" || interface = "127.0.0.1"

let tls_context ~protocols ~interface certificate_file key_file =
  match (certificate_file, key_file) with
  | Some cert_file, Some key_file ->
      Server.context ~protocols ~cert_file ~key_file ()
  | None, None ->
      if not (is_loopback interface) then begin
        log.warning (fun log ->
            log "Using a development SSL certificate on a public interface");
        log.warning (fun log ->
            log "See arguments ~certificate_file and ~key_file")
      end;
      let get = function Ok x -> x | Error (`Msg m) -> failwith m in
      let certificates =
        get
          (X509.Certificate.decode_pem_multiple
             Dream__certificate.localhost_certificate)
      and key =
        get
          (X509.Private_key.decode_pem
             Dream__certificate.localhost_certificate_key)
      in
      Server.context ~protocols ~certificate:(certificates, key) ()
  | _ -> invalid_arg "Must specify exactly one pair of certificate and key"

let resolve ~function_name ~interface ~port = function
  | Some path ->
      (* A socket that an earlier run left, but no other file. *)
      let+ () =
        Lwt.catch
          (fun () ->
            let* stat = Lwt_unix.lstat path in
            match stat.st_kind with
            | S_SOCK -> Lwt_unix.unlink path
            | _ -> Lwt.return_unit)
          (function
            | Unix.Unix_error (ENOENT, _, _) -> Lwt.return_unit
            | exn -> Lwt.fail exn)
      in
      Unix.ADDR_UNIX path
  | None -> (
      let+ addresses =
        Lwt_unix.getaddrinfo interface (string_of_int port)
          [ AI_SOCKTYPE SOCK_STREAM ]
      in
      match addresses with
      | [] ->
          Printf.ksprintf failwith "%s: no interface with address %s"
            function_name interface
      | address :: _ -> address.ai_addr)

let listening_socket address =
  let socket =
    Lwt_unix.socket ~cloexec:true
      (Unix.domain_of_sockaddr address)
      SOCK_STREAM 0
  in
  Lwt.catch
    (fun () ->
      if Unix.domain_of_sockaddr address <> PF_UNIX then
        Lwt_unix.setsockopt socket SO_REUSEADDR true;
      let+ () = Lwt_unix.bind socket address in
      Lwt_unix.listen socket 1024;
      socket)
    (fun exn ->
      let* () = Lwt_unix.close socket in
      Lwt.fail exn)

let default_port = 8080

let get_port = function
  | Some port -> port
  | None -> (
      try int_of_string (Sys.getenv "DREAM_PORT")
      with Not_found -> default_port)

let on_termination_signal () =
  let stop, resolver = Lwt.wait () in
  let handle signal =
    ignore
      (Lwt_unix.on_signal signal (fun _ ->
           if Lwt.is_sleeping stop then Lwt.wakeup_later resolver ()))
  in
  handle Sys.sigterm;
  handle Sys.sigint;
  stop

let serve_as function_name ~interface ~port ~socket_path ~stop ~error_handler
    ~tls ~certificate_file ~key_file ~builtins ~max_body_size ~ignore_sigpipe
    ~config ~websocket ~drain_timeout application =
  (* httpd ignores the signal by itself: put it back as it was. *)
  let sigpipe =
    if Sys.unix && not ignore_sigpipe then
      Some (Sys.signal Sys.sigpipe Signal_ignore)
    else None
  in
  Lwt.catch
    (fun () ->
      let application =
        if max_body_size = max_int then application
        else Dream.body_size_limit max_body_size application
      in
      let application =
        if builtins then
          check_headers (Errors.application error_handler application)
        else application
      in
      let context =
        if tls then
          Some
            (tls_context ~protocols:config.Httpd.Server.protocols ~interface
               certificate_file key_file)
        else None
      in
      let server =
        Server.create ?context ~config
          ~on_error:(fun _request exn _backtrace ->
            Errors.report error_handler None (`Exn exn) `Server)
          ~on_refused:(Errors.refused error_handler)
          ~refusal_page:(Errors.refusal_page error_handler)
          (httpd_handler ~websocket ~error_handler application)
      in
      Option.iter (Sys.set_signal Sys.sigpipe) sigpipe;
      let* address = resolve ~function_name ~interface ~port socket_path in
      let* socket = listening_socket address in
      let stop_listening () =
        let* () = Lwt_unix.close socket in
        match address with
        | ADDR_UNIX path ->
            Lwt.catch
              (fun () -> Lwt_unix.unlink path)
              (fun _ -> Lwt.return_unit)
        | ADDR_INET _ -> Lwt.return_unit
      in
      let* () =
        Lwt.finalize
          (fun () ->
            Lwt.pick [ Server.listen server socket; Lwt.protected stop ])
          stop_listening
      in
      match drain_timeout with
      | None -> Lwt.return_unit
      | Some timeout -> Server.drain ~timeout server)
    (fun exn ->
      Errors.log_exception (function_name ^ ": exception") exn;
      Lwt.fail exn)

let default_interface = "localhost"

let serve ?(interface = default_interface) ?port ?socket_path ?stop
    ?(error_handler = Errors.default) ?(tls = false) ?certificate_file ?key_file
    ?(builtins = true) ?(max_body_size = Body_size_limit.default_max_body_size)
    ?(ignore_sigpipe = true) ?(config = Httpd.Server.default_config)
    ?(websocket = Navette_ws.default_config) ?drain_timeout application =
  let stop =
    match stop with Some stop -> stop | None -> on_termination_signal ()
  in
  serve_as "Dream_navette.serve" ~interface ~port:(get_port port) ~socket_path
    ~stop ~error_handler ~tls ~certificate_file ~key_file ~builtins
    ~max_body_size ~ignore_sigpipe ~config ~websocket ~drain_timeout application

let run ?(interface = default_interface) ?port ?socket_path ?stop
    ?(error_handler = Errors.default) ?(tls = false) ?certificate_file ?key_file
    ?(builtins = true) ?(max_body_size = Body_size_limit.default_max_body_size)
    ?(greeting = true) ?(ignore_sigpipe = true)
    ?(config = Httpd.Server.default_config)
    ?(websocket = Navette_ws.default_config) ?drain_timeout application =
  let port = get_port port in
  if greeting then begin
    let scheme = if tls then "https" else "http" in
    (match socket_path with
    | Some path -> Dream.log "Running on %s" path
    | None when is_loopback interface ->
        Dream.log "Running at %s://localhost:%i" scheme port
    | None ->
        Dream.log "Running on %s:%i (%s://localhost:%i)" interface port scheme
          port);
    Dream.log "Type Ctrl+C to stop"
  end;
  let stop =
    match stop with Some stop -> stop | None -> on_termination_signal ()
  in
  Lwt_main.run
    (serve_as "Dream_navette.run" ~interface ~port ~socket_path ~stop
       ~error_handler ~tls ~certificate_file ~key_file ~builtins ~max_body_size
       ~ignore_sigpipe ~config ~websocket ~drain_timeout application)
