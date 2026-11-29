(lang dune 3.19)
(name reactiveData)

(generate_opam_files true)

(maintainers "Ocsigen team <dev@ocsigen.org>")
(authors "Hugo Heuzard <hugo.heuzard@gmail.com>")
(license "LGPL-3.0-or-later WITH OCaml-LGPL-linking-exception")
(source (github ocsigen/reactiveData))

(package
 (name reactiveData)
 (synopsis
  "Functional reactive programming with incremental changes in data structures")
 (description
  "ReactiveData is an OCaml library for functional reactive programming (FRP), based on React. It represents the changes of a list or a map as patches rather than as successive whole values, and the structures computed from it are updated with the same patches.")
 (maintenance_intent "(latest)")
 (depends
  (ocaml (>= 4.08))
  (react (>= 1.2.1)))
 (tags ("reactive" "declarative" "signal" "event" "frp")))
