# Contributing

With OCaml 5.2 or later, opam brings the rest:

```sh
opam install . --deps-only --with-test
dune build @default @runtest
```

- [doc/design.md](doc/design.md) says how it works, what must stay true, and which tests there are.
- [CLAUDE.md](CLAUDE.md) has the rules for a change. They are for people too.
- The best report of a mistake is a component of a few lines, what it shows, and what it should.
- What endangers somebody's site is not for an issue: [this way](https://github.com/fennec-ml/fur/security/advisories/new) only the maintainers read it.
