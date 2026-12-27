(* Adapted from Dream's src/http, which is released under the MIT license.
   Copyright 2021 Anton Bachin. *)

(* Reports the errors that happen below the application to its error handler,
   and makes responses of what the handler returns. *)

module Message = Dream_pure.Message

let log = Dream.sub_log "dream.http"

let log_exception what exn =
  let backtrace = Printexc.get_backtrace () in
  log.error (fun log -> log "%s: %s" what (Printexc.to_string exn));
  String.split_on_char '\n' backtrace
  |> List.iter (fun line ->
      if line <> "" then log.error (fun log -> log "%s" line))

(* As Dream does without [~error_handler]: the errors are logged, and the
   responses are empty. *)
let default = Dream.error_template (fun _ _ response -> Lwt.return response)
let empty () = Dream.response ~status:`Internal_Server_Error ""

(* The response of the handler. If it fails, or gives none, the response is an
   empty 500: the one that it was given may hold something that is not for the
   client. *)
let respond (handler : Dream.error_handler) error =
  Lwt.catch
    (fun () ->
      Lwt.map
        (function Some response -> response | None -> empty ())
        (handler error))
    (fun exn ->
      log_exception "Error handler raised" exn;
      Lwt.return (empty ()))

(* The errors that the application lets through, or answers. *)
let application handler = Dream.catch (respond handler)

(* An exception of the application with [~builtins:false]. *)
let uncaught handler request exn =
  respond handler
    {
      condition = `Exn exn;
      layer = `HTTP;
      caused_by = `Server;
      request = Some request;
      response = None;
      client = Some (Dream.client request);
      severity = `Error;
      will_send_response = true;
    }

(* What httpd answers itself, if there is something to answer. *)
let report ?(layer = `HTTP) (handler : Dream.error_handler) client condition
    caused_by =
  Lwt.async (fun () ->
      Lwt.catch
        (fun () ->
          Lwt.map ignore
            (handler
               {
                 condition;
                 layer;
                 caused_by;
                 request = None;
                 response = None;
                 client = Option.map Adapt.address_to_string client;
                 severity =
                   (match caused_by with
                   | `Server -> `Error
                   | `Client -> `Warning);
                 will_send_response = false;
               }))
        (fun exn ->
          log_exception "Error handler raised" exn;
          Lwt.return_unit))

let refused handler client (refusal : Httpd.Server.refusal) =
  let report ?layer message =
    report ?layer handler client (`String message) `Client
  in
  match refusal with
  (* [refusal_page] reports these, and answers them. *)
  | Refused_request _ -> ()
  | Refused_connection reason -> report reason
  | Slow_client { during = `Handshake; _ } ->
      report ~layer:`TLS "Timeout during the handshake"
  | Slow_client _ -> report "Client too slow"

(* The headers and the body of the response to a request that is not valid.
   httpd chooses its status. *)
let refusal_page handler (refused : Httpd.Server.refused_request) =
  let open Lwt.Syntax in
  let* response =
    respond handler
      {
        condition = `String (Printf.sprintf "Bad request (%i)" refused.status);
        layer = `HTTP;
        caused_by = `Client;
        request = None;
        response = None;
        client = Option.map Adapt.address_to_string refused.peer;
        severity = `Warning;
        will_send_response = true;
      }
  in
  let+ body = Dream.body response in
  (Dream.all_headers response, body)

let websocket_handshake handler request response message =
  respond handler
    {
      condition = `String message;
      layer = `WebSocket;
      caused_by = `Client;
      request = Some request;
      response = Some response;
      client = Some (Dream.client request);
      severity = `Warning;
      will_send_response = true;
    }
