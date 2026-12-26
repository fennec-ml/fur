# fur

Components in OCaml that render on the server and live on in the browser. [doc/design.md](doc/design.md) says how it works and what must stay true; read it before
changing the core or the ppx. [doc/release.md](doc/release.md) says how a version is published.

```sh
dune build @default @runtest             # everything, about a minute the first time; green before every commit
dune build @lib/runtest                  # the tests in the code, a second
dune build @test/browser/runtest         # in a real Chrome
dune build @doc                          # the documentation, in _build/default/_doc/_html, where a reference to nothing is an error
dune exec --release --workspace release.workspace bench/speed.exe      # what a page costs
```

Compare a benchmark only with another run on the same machine, a moment before or after.

- `lib/core` is compiled for both sides. What differs between them is in `lib/platform`, and nowhere else.
- Every byte of `lib/core`, `lib/client` and `lib/platform/browser` is loaded by somebody's phone. No `Printf`, `Hashtbl`, `Fun` or `Domain` there: each brings
  others, and a page grows by half. After a change look at `gzip -9c _build/default/examples/counter/browser.bc.js | wc -c` of a release build.
- What a feature costs is paid by whoever uses it. The path of `to_html` allocates a buffer for the page and nothing for each element.
- The browser never gets what is for the server. Where the ppx cannot tell, the build stops with a sentence that says what to write.
- Two pages that are rendered at the same time share nothing but signals that a program has made for all.
- The test of a function stands right below it, in the same file: `let%test`, `let%test_unit`, `let%prop`, and `let%fixture` for what only tests need. Whoever
  installs fur gets nothing of that, and no hunt. `test/` is only for what a module cannot show by itself: the ppx on a whole file, the programs, a real browser, many
  cores, the documentation.
- Every public module has an `.mli`. `test/doc` has the compiler read every example in them, in the README and in `doc`. One concept per file.
- `lib/mlx/parser` is not ours: see its README before touching it.
