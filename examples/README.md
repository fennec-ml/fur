# Examples

- [counter](counter): a component, a page with it in it, and the browser that takes it over. `dune build examples/counter`, then open `_build/default/examples/counter/index.html`.
- [site](site): pages as files, a layout, styles, links that are checked, and a program that writes all of it into a folder:
  `dune exec examples/site/site.exe public`. Its test looks at that in a real browser.
