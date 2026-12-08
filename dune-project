(lang dune 3.23)

(using directory-targets 0.1)

(name library-manager)

(version 0.0.0-dev)

(generate_opam_files true)

(source
 (github username/reponame))

(authors "Author Name <author@example.com>")

(maintainers "Maintainer Name <maintainer@example.com>")

(license LICENSE)

(documentation https://url/to/documentation)

(package
 (name library-manager)
 (synopsis "A self-hosted ebook library server")
 (description
  "A lightweight, self-hosted ebook library server shipped as a single static binary.")
 (depends
  (ocaml
   (>= 5.2))
  (dream
   (>= 1.0.0~alpha8))
  (caqti
   (>= 3.0))
  caqti-lwt
  caqti-driver-sqlite3
  (cmdliner
   (>= 1.3))
  yojson
  ppx_yojson_conv
  zipc
  xmlm
  cohttp-lwt-unix
  tls-lwt
  ca-certs
  safepass
  digestif
  magic-mime
  (crunch :build)
  (alcotest :with-test)
  (alcotest-lwt :with-test))
 (tags
  (ebooks library epub self-hosted)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
