(lang dune 2.2)

(name cyclist)

(authors
  "Nikos Gorogiannis <nikos.gorogiannis+www@gmail.com>"
  "Reuben Rowe <reuben.rowe@rhul.ac.uk>"
  "Gadi Tellez Espinosa"
  "Adham Jabarin"
  "Matan Shaked")

(maintainers
  "Nikos Gorogiannis <nikos.gorogiannis+www@gmail.com>"
  "Reuben Rowe <reuben.rowe@rhul.ac.uk>")

(license BSD-3-Clause)

(source (github cyclist-org/cyclist))

(homepage http://www.cyclist-prover.org/)

(package
 (name cyclist)
 (synopsis "Cyclist is a framework for building cyclic theorem provers")
 (depends
  (ocaml (>= 5.3))
  (stdlib-shims :build)
  (dune-configurator (and :build (>= 3.0)))
  (mparser-re (>= 1.3))
  (cmdliner (>= 2.0))
  dune-build-info
  (hashcons (>= 1.0.1))
  (hashset (>= 1.0.0))
  (ocamlgraph (>= 1.8.7))
  (odoc :with-doc)
  ; Must match the version pinned in .ocamlformat.
  (ocamlformat (and (= 0.28.1) :with-dev-setup))
  ppx_compare
  ppx_hash
  (ppx_expect :with-test)
  ))

(generate_opam_files true)