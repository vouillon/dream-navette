# dream-navette

Runs [Dream](https://github.com/camlworks/dream) applications on the HTTP server
of [navette](https://github.com/ocaml-sdks/navette). Only the call to `Dream.run`
changes:

```ocaml
let () =
  Dream_navette.run @@ Dream.logger
  @@ Dream.router [ Dream.get "/" (fun _ -> Dream.html "Good morning!") ]
```

Routing, sessions, templates, WebSockets and the rest of Dream work as before.
`Dream_navette.serve` replaces `Dream.serve` in the same way.

## What it brings

- Limits on how long a client can take, on the size of its headers, and on the
  number of connections. The `config` argument sets them.
- `drain_timeout`, to let the requests in progress finish before the program
  stops.
- HTTP/2 without TLS, for the proxies that use it.
- When a client leaves, the next `Dream.write` of a streamed response raises
  `End_of_file`, so that the application can stop and clean up. With `Dream.run`,
  the write never finishes.

HTTPS goes through OpenSSL, as with `Dream.run`.

## What differs from Dream's server

- `Dream.receive_fragment` gives whole messages, and the fragments that
  `Dream.send` sends are joined. A message can take 16 MiB at most, or what the
  `websocket` argument says.
- The server answers the pings of a WebSocket itself: the application does not
  see them.

The package uses modules that Dream does not document, and so works with
Dream 2.0 only. A new version of Dream needs a new version of this package.

## Installation

navette is not on opam yet. Until then:

    for p in kit wire httpc httpd lwt lwt-ssl ws; do
      opam pin add -n navette-$p git+https://github.com/ocaml-sdks/navette.git
    done
    opam pin add dream-navette git+https://github.com/vouillon/dream-navette.git

and in your `dune` file:

    (libraries dream dream-navette)

## License

MIT. Parts of the code come from Dream, by Anton Bachin.
