(** Runs {{:https://camlworks.github.io/dream/} Dream} applications on
    navette's HTTP server.

    {!run} and {!serve} replace [Dream.run] and [Dream.serve]. The rest of the
    application does not change:

    {[
      let () =
        Dream_navette.run @@ Dream.logger
        @@ Dream.router [ Dream.get "/" (fun _ -> Dream.html "Good morning!") ]
    ]}

    {1 Differences with Dream's server}

    - Without TLS, clients can also use HTTP/2 if they know beforehand that the
      server accepts it. [Dream.run] only accepts HTTP/2 over TLS.
    - The server has limits on how long clients can take, on the size of the
      headers and on the number of connections: see [config] below.
    - [Dream.receive_fragment] gives whole messages, and the fragments that
      [Dream.send ~end_of_message:`Continues] sends are joined. A message can
      take 16 MiB at most: see [websocket] below.
    - The WebSocket answers the pings of the client itself, and the application
      does not see them. *)

(** {1 Running an application} *)

val run :
  ?interface:string ->
  ?port:int ->
  ?socket_path:string ->
  ?stop:unit Lwt.t ->
  ?error_handler:Dream.error_handler ->
  ?tls:bool ->
  ?certificate_file:string ->
  ?key_file:string ->
  ?builtins:bool ->
  ?max_body_size:int ->
  ?greeting:bool ->
  ?ignore_sigpipe:bool ->
  ?config:Httpd.Server.config ->
  ?websocket:Navette_ws.config ->
  ?drain_timeout:float ->
  Dream.handler ->
  unit
(** Runs the application, by default at {:http://localhost:8080}, until the
    program receives [SIGTERM] or [SIGINT]. It calls [Lwt_main.run].

    The arguments are those of [Dream.run], with the same defaults, without
    [~adjust_terminal], which does nothing in Dream any more, and with three
    more:

    - [config] has the limits of the server and its protocols. It is
      {!Httpd.Server.default_config} by default.
    - [websocket] has the limits of the WebSockets, and can send pings. It is
      {!Navette_ws.default_config} by default.
    - [drain_timeout] is how long, in seconds, to wait at the end for the
      requests in progress. The server takes no new request meanwhile. Those
      that remain after that are cut. Without it, {!run} does not wait, as
      [Dream.run]. *)

val serve :
  ?interface:string ->
  ?port:int ->
  ?socket_path:string ->
  ?stop:unit Lwt.t ->
  ?error_handler:Dream.error_handler ->
  ?tls:bool ->
  ?certificate_file:string ->
  ?key_file:string ->
  ?builtins:bool ->
  ?max_body_size:int ->
  ?ignore_sigpipe:bool ->
  ?config:Httpd.Server.config ->
  ?websocket:Navette_ws.config ->
  ?drain_timeout:float ->
  Dream.handler ->
  unit Lwt.t
(** Like {!run}, but does not call [Lwt_main.run], and logs no greeting. The
    promise resolves once the server has stopped. Without [drain_timeout], the
    connections that are open then stay open, as with [Dream.serve]. *)
