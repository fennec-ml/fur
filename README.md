<img src="https://raw.githubusercontent.com/fennec-ml/fur/main/.github/scene.png" alt="fur. Still on the server, alive in the browser. A fennec with its tail raised high stands among the flowers of a desert after rain.">

**What you see of a fox is its fur.** fur is what people see of your app: components in OCaml, with the markup you know from React. The server renders them in microseconds, and the
browser brings the very same ones to life.

- **One language, one source.** Pages, their data and what a click does are OCaml, on both sides. A field that you rename on the server is a type error in the button.
- **Fast to see.** The server sends finished HTML, a feed of 200 posts in 70 µs on one core. The browser keeps every element of it and only starts to listen.
- **Small to load.** A first page takes 25 KB of JavaScript, compressed. A page that is only to be read takes none, and an island on it brings life to just that part.
- **Checked markup.** `<a herf="/">` does not compile, and neither does a link to a page that does not exist.
- **Nothing to set up.** No npm, no bundler, no configuration: dune builds all of it.

## Start

Fur needs OCaml 5.2 or later.

```
opam install fur
```

Tell dune once what an `.mlx` file is, in `dune-project`:

```dune-project
(lang dune 3.17)

(dialect
 (name mlx)
 (implementation
  (extension mlx)
  (merlin_reader fur)
  (preprocess
   (run fur mlx %{input-file}))))
```

A component is a function that gives markup, `counter.mlx`:

```ocaml
let make ~start () =
  let count = signal start in
  <p>
    <button onClick={count -= 1}>−</button>
    <output>{!count}</output>
    <button onClick={count += 1}>+</button>
  </p>
```

A page has it in it, `index.mlx`, and `browser.mlx` takes it over:

```ocaml
let () =
  print_string
    (document
       <html lang="en">
         <head><title>Counter</title></head>
         <body>
           <main id="page"><Counter start=3 /></main>
           <script src="browser.bc.js"></script>
         </body>
       </html>)
```

```ocaml
let () = Fur_csr.start_page ~into:"page" (fun () -> <Counter start=3 />)
```

And the `dune` file:

```dune
(library
 (name counter)
 (modules counter)
 (libraries fur)
 (flags (:standard -open Fur))
 (preprocess (pps fur.ppx)))

(executable
 (name index)
 (modules index)
 (libraries counter fur)
 (flags (:standard -open Fur))
 (preprocess (pps fur.ppx)))

(executable
 (name browser)
 (modules browser)
 (modes js)
 (libraries counter fur fur.client)
 (flags (:standard -open Fur))
 (preprocess (pps fur.ppx)))

(rule
 (with-stdout-to index.html (run ./index.exe)))
```

`dune build`, then open `_build/default/index.html`. The 3 is there before any JavaScript has run.

## How it works

What stands above the markup runs once, when a component appears. The markup runs again whenever a signal that it reads has changed, and only what is different changes on the page:

```ocaml
let search ~among () =
  let words = signal "" in
  <section>
    <input placeholder="Who?" value={!words} onInput={words := target_value ()} />
    <ul>
      {each (List.filter (fun fox -> Hunting.finds !words fox) among) (fun fox -> <li key={fox}>{fox}</li>)}
    </ul>
  </section>
```

There are no hooks with rules to learn, no lists of dependencies, and no `useMemo`. `!words` reads a signal, `words := …` sets it.

## What takes one line here

**Pages are files.** `foxes/name_.mlx` is `/foxes/:name`. Links are checked, and following one loads no page:

```ocaml
let fox () = <p>This is {param_or "name" "nobody"}. <a href={p "/foxes/%s" "Ada"}>Visit Ada</a></p>
```

**Data beside what shows it.** The server fetches it while it renders, and the browser finds it in the page:

```ocaml
let weather () =
  let now = Data.string "/api/weather" ~fallback:"…" () in
  <p onClick={Data.refetch now}>{Data.value now}</p>
```

**The head, from where it is known.** The deepest component wins, and the browser keeps it up to date:

```ocaml
let article ~title ~text () =
  Head.title title;
  Head.description (String.sub text 0 80);
  <article><h1>{title}</h1>{text}</article>
```

**Styles that stay at home.** They are for the elements of their file, and the same component goes out as a mail with its styles where mail programs want them:

```text
[%%style {css| .card { padding: 1rem } .card:hover { border-color: var(--night) } |css}]
```

**Shortcuts, timers, the clipboard, drag and drop, local storage**, each a function that ends with its component:

```ocaml
let clock () =
  let time = signal (now ()) in
  every 1. (fun () -> time := now ());
  on_key (fun key -> if key = "c" then Browser.copy (Time.clock !time) ignore);
  <time datetime={Time.iso !time}>{Time.clock !time}</time>
```

## Behind any server

A server gives a path, and gets a page. With [paw](https://github.com/fennec-ml/paw) that is a whole site:

```text
let () = Paw.serve [ Paw.endpoint () |> Paw.app (Fur_ssr.handler ~mounts:[ Pages.Routes.mount ]) ]
```

Any number of pages are rendered at the same time, on all cores, and none ever sees anything of another. The same function writes a static site, as [the example](examples/site) does.

## How fast

On one core of an Apple M5, from components to HTML:

| | HTML | time |
|---|--:|--:|
| A feed of 200 posts | 24 KB | 70 µs |
| A table of 1000 rows | 117 KB | 570 µs |
| A long article | 178 KB | 35 µs |

`dune exec --release --workspace release.workspace bench/speed.exe` measures yours. The command that reads `.mlx` starts in milliseconds, so an edit is on the page before you have looked up.

## Read on

- [Examples](examples): the counter from above, and a site made of files with its test.
- [The documentation](https://ocaml.org/p/fur/latest/doc): [markup](https://ocaml.org/p/fur/latest/doc/markup.html), [an app](https://ocaml.org/p/fur/latest/doc/app.html), and every function.
- [How it works](doc/design.md) and [how to change it](CONTRIBUTING.md).

## The family

A fennec is the fox of the desert, where OCaml lives. [Fennec](https://github.com/Anonyfox/fennec) is the web framework, and its parts stand on their own feet:
[**hunt**](https://github.com/fennec-ml/hunt) finds the bugs, [**burrow**](https://github.com/fennec-ml/burrow) keeps the data safe,
[**paw**](https://github.com/fennec-ml/paw) touches the network, **fur** is what everybody sees.

## License

MIT. The parser in [lib/mlx/parser](lib/mlx/parser) is OCaml's own with the elements of [mlx](https://github.com/ocaml-mlx/mlx), under
[OCaml's license](lib/mlx/parser/LICENSE).

Made by [Fox](https://anonyfox.com).
