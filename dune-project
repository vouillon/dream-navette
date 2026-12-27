(lang dune 3.18)

(name dream-navette)

(generate_opam_files true)

(source
 (github vouillon/dream-navette))

(license MIT)

(authors "Jérôme Vouillon" "Anton Bachin")

(maintainers "Jérôme Vouillon <jerome.vouillon@gmail.com>")

(package
 (name dream-navette)
 (synopsis "Runs Dream applications on navette's HTTP server")
 (description
  "Dream_navette.run and Dream_navette.serve replace Dream.run and Dream.serve: the rest of the application does not change. Requests go through navette's server, over HTTP/1.1, HTTP/2 and WebSockets, with OpenSSL for HTTPS.")
 (depends
  (ocaml
   (>= 4.14))
  (dream
   (and
    (>= 2.0.0)
    (< 2.1.0)))
  (dream-pure
   (and
    (>= 2.0.0)
    (< 2.1.0)))
  (navette-kit
   (>= 0.1.0))
  (navette-httpd
   (>= 0.1.0))
  (navette-lwt-ssl
   (>= 0.1.0))
  (navette-ws
   (>= 0.1.0))
  (bigstringaf
   (>= 0.9.0))
  (lwt
   (>= 5.7.0))
  x509
  (navette-httpc :with-test)
  (navette-lwt :with-test)
  (ocamlformat
   (and
    :with-dev-setup
    (= 0.30.0)))))
