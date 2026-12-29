# How fur works

## One component, two sides

`lib/core` is the library `fur`: signals, markup, the reconciler, the router, the head, data. It is compiled for both sides and knows neither of them. What they
do differently is `lib/platform`, a virtual library of dune: `native` is for servers, `browser` for pages, and the linker picks one. So no code asks at run time where it is, no
code of a browser gets into a server, and a page without its platform does not link.

| folder | what |
|---|---|
| `lib/core` | the library, for both sides |
| `lib/platform` | what differs: the event that is handled, timers, storage, and what belongs to one core or one render |
| `lib/server` | a path to a page, and components as mails |
| `lib/client` | what a page boots: the document as the reconciler wants it, links, the head, the data |
| `lib/mlx` | the syntax: `surface.ml` makes JSX's text and braces into what the parser below it wants, and every place in an error is that of the source |
| `lib/ppx` | elements to calls, the shape of a component, live props, and the browser's copy of a file |
| `lib/html` | the table of HTML's and SVG's elements, with their attributes, from which the ppx checks and `fur.html` is made |
| `lib/tools` | routes, styles, islands and copies, for the rules of a build |
| `bin` | the command `fur`, and the reader that Merlin asks |

## A component

`make ~props ()` is the setup, and gives the function that makes the markup. The ppx writes that function around the last expression, so nobody has to. A signal that the
markup reads knows this component from then on, and one that changes puts it into a queue. The queue is emptied once: in a browser after the handler of the event, on a server at once.

A parent that renders again gives its children new props. They lie in a signal of the child, so its markup and its handlers read the current ones while the setup, with
everything it has begun, stays.

## From one markup to the next

The reconciler in `reconcile.ml` compares what was with what is, element by element. Children with keys are found by them wherever they went, and only those that are out of order are
moved: the longest run that is in order already stays (the longest increasing subsequence). It knows the page only through `BACKEND`, so its tests run on a page of records.

To take over a page of the server it walks through what is there, listens, and changes nothing. Where an element is not what it should be it makes the right one in its place.
A component may have several nodes or none, `<>…</>`: with none it keeps its place with an empty text.

## To HTML

`to_html` writes into one buffer that belongs to the core and is kept for the next page. Texts are copied in runs, from one letter that has to be escaped to the next.
There is no virtual page on the server that is thrown away, and nothing is concatenated.

A page that asks for data is rendered again when it is there, until nothing new is asked for. The one that asks for none is rendered once.

## Who sees what

Everything of one render (its address, its data, its head, its message) is in a context of its own, which belongs to the fiber, or without Eio to the core. What its components have begun
ends with it, so a signal that lives as long as the server keeps nobody.

A fetcher beside a component is the server's. In the browser's copy the ppx leaves it out with all that only it uses, by names and their scope. Where it cannot tell whose something is, the
build stops: an error is better than a key in a bundle. The browser asks for such a value by the page's own address, so whoever guards the page guards its data.

## Small

A page links what it uses, and js_of_ocaml takes out the rest. What cannot be taken out is what runs when a module is loaded: `Printexc`, which `Fun` and `Hashtbl` need, brings all of
`Printf`, 13 KB of 38. So none of these is in the parts for a page, nor js_of_ocaml's library for the DOM. `fur_js.ml` has the few functions that take their place, on js_of_ocaml's runtime.

## The tests

- In the code: every rule of the core, the syntax, the ppx and the tools, among them properties for the reconciler and the paths. A second for all of them.
- `test/ppx`: components as somebody writes them, through the whole of the ppx.
- `test/browser` and `examples/site`: apps in a real Chrome.
- `test/server`: thousands of pages at the same time, on fibers and on four cores.
- `test/program`: the command, and Merlin's reader where Merlin is.
- `test/doc`: every example of the documentation, read by the compiler.
- `test/installed.sh`: the README in an empty folder, with the package as opam installs it.
