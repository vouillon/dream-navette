(* Adapted from Dream's src/http, which is released under the MIT license.
   Copyright 2021 Anton Bachin. *)

(* Between the streams of Dream and those of httpd. *)

module Stream = Dream_pure.Stream
module Message = Dream_pure.Message
module Server = Httpd_lwt_ssl
module Ws = Navette_ws.Server.Make (Httpd_lwt_ssl)

let address_to_string : Unix.sockaddr -> string = function
  | ADDR_UNIX path -> path
  | ADDR_INET (address, port) ->
      Printf.sprintf "%s:%i" (Unix.string_of_inet_addr address) port

(* A request's body, as a Dream stream. *)
let request_stream body =
  let read ~data ~flush:_ ~ping:_ ~pong:_ ~close ~exn =
    Lwt.on_any
      (Server.Body.next_slice body)
      (function
        | Ok (Some { Server.Body.buf; off; len }) -> data buf off len true false
        | Ok None -> close 1000
        | Error error -> exn (Failure (Httpd.Server.error_to_string error)))
      exn
  in
  (* Closing the stream does not end the request: httpd deals with what is left
     of the body once the response is complete. *)
  Stream.stream
    (Stream.reader ~read ~close:ignore ~abort:ignore)
    Stream.no_writer

(* A response's body, as an httpd stream. httpd asks for a piece once the
   one before is written, so there is nothing to do for a flush. *)
let response_body response =
  let stream = Message.client_stream response in
  let ended = ref false in
  let next () =
    let piece, resolver = Lwt.wait () in
    let finish result =
      ended := true;
      if Lwt.is_sleeping piece then Lwt.wakeup_later_result resolver result
    in
    let rec read () =
      Stream.read stream
        ~data:(fun buffer off len _binary _fin ->
          (* An empty piece would say nothing to httpd. *)
          if len = 0 then read ()
          else
            Lwt.wakeup_later resolver
              (Some (Bigstringaf.substring buffer ~off ~len)))
        ~flush:read
        ~ping:(fun _ _ _ -> read ())
        ~pong:(fun _ _ _ -> read ())
        ~close:(fun _code -> finish (Ok None))
        ~exn:(fun exn -> finish (Error exn))
    in
    read ();
    piece
  in
  (* The client left, or the server closes: the application's next write raises
     [End_of_file]. Dream logs it as an error if the application lets it through,
     unless the response has the mark that it gives to those of [HEAD]
     requests. *)
  let release () =
    if not !ended then begin
      Message.set_field response Dream__server.Helpers.head_body_dropped ();
      Stream.close stream 1000
    end
  in
  let length =
    Option.bind (Message.header response "Content-Length") (fun s ->
        Int64.of_string_opt (String.trim s))
  in
  Server.stream ?length ~release next

(* Joins the stream of a Dream WebSocket to an open WebSocket, until the
   application closes its side. *)
let websocket stream ws =
  let read ~data ~flush:_ ~ping:_ ~pong:_ ~close ~exn =
    let message binary s =
      let len = String.length s in
      data (Bigstringaf.of_string ~off:0 ~len s) 0 len binary true
    in
    Lwt.on_any (Ws.receive ws)
      (function
        | Ok (Some (Navette_ws.Text s)) -> message false s
        | Ok (Some (Binary s)) -> message true s
        | Ok None | Error _ ->
            close (Option.value ~default:1005 (Ws.close_code ws)))
      exn
  in
  let close_websocket code =
    Lwt.map ignore
      (if Navette_ws.Close_code.is_valid_wire code then Ws.close ~code ws
       else Ws.close ws)
  in
  let on_close code = Lwt.async (fun () -> close_websocket code) in
  Stream.forward
    (Stream.reader ~read ~close:on_close ~abort:(fun _ -> on_close 1005))
    stream;
  (* The fragments of a message are joined: navette-ws sends whole messages. *)
  let pending = Buffer.create 256 in
  let rec outgoing () =
    let event, resolver = Lwt.wait () in
    let set e = Lwt.wakeup_later resolver e in
    let sub b off len = Bigstringaf.substring b ~off ~len in
    Stream.read stream
      ~data:(fun b off len binary fin ->
        Buffer.add_string pending (sub b off len);
        set (`Data (binary, fin)))
      ~flush:(fun () -> set `Flush)
      ~ping:(fun b off len -> set (`Ping (sub b off len)))
      ~pong:(fun b off len -> set (`Pong (sub b off len)))
      ~close:(fun code -> set (`Close code))
      ~exn:(fun _ -> set (`Close 1005));
    let continue = function
      | Ok () -> outgoing ()
      | Error _ ->
          Stream.close stream 1005;
          Lwt.return_unit
    in
    Lwt.bind event (function
      | `Data (_, false) | `Flush -> outgoing ()
      | `Data (binary, true) ->
          let s = Buffer.contents pending in
          Buffer.clear pending;
          Lwt.bind
            (Ws.send ws (if binary then Navette_ws.Binary s else Text s))
            continue
      | `Ping payload -> Lwt.bind (Ws.ping ~payload ws) continue
      | `Pong payload -> Lwt.bind (Ws.pong ~payload ws) continue
      | `Close code -> close_websocket code)
  in
  outgoing ()
