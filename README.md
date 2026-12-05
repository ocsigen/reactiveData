# ReactiveData

*Functional reactive programming with incremental changes in data structures*

ReactiveData is an OCaml library for functional reactive programming (FRP),
based on [React](https://erratique.ch/software/react). It represents the
changes of a list or a map as patches (insert this element, remove that one)
rather than as successive whole values, and the structures computed from it
are updated with the same patches. It is the basis of the reactive HTML nodes
of Js_of_ocaml and Eliom.

## Installation

```
opam install reactiveData
```

## Documentation

The documentation is on
[ocsigen.org](https://ocsigen.org/reactiveData/latest/) and on
[ocaml.org](https://ocaml.org/p/reactiveData/latest/doc/index.html).

## License

LGPL-3.0-or-later with the OCaml LGPL linking exception, see
[LICENSE](LICENSE).
