(* The document around a page. *)

open Markup

type ctx = { head : string; lang : string; data : string; body : string; styles : string; script : string }

(* What the components have said while [body] was rendered, so it is called after that and in the same context. A page that boots
   nothing by itself boots the islands on it, if it has any, and what it can show is known: it has the styles of that alone. *)
let around ?(head = "") ?(styles = "") ?(script = "") body =
  let styles = if script = "" then Sheets.of_page styles body else styles in
  let script = if script = "" && Island.used () then Island.script else script in
  { head = Head.to_ssr () ^ head; lang = Option.value (Head.resolved_lang ()) ~default:""; body; styles; script;
    data = (if script = "" then "" else Data.to_script ()) }

let head c = raw c.head
let lang ?(default = "en") c = if c.lang = "" then default else c.lang

let%test "Head.lang: the page's language reaches <html lang> (Doc.lang), last one wins, never a <head> tag" =
  let contains h n =
    let nh = String.length h and nn = String.length n in
    let rec go i = i + nn <= nh && (String.sub h i nn = n || go (i + 1)) in
    go 0
  in
  let declared, head, ctx_lang =
    Data.with_context (fun () ->
        Head.lang "en";
        Head.title "Over ons";
        Head.lang "nl";
        let ctx = around "" in
        (Head.resolved_lang (), Head.to_ssr (), lang ctx))
  in
  let undeclared = Data.with_context (fun () -> Head.resolved_lang ()) in
  declared = Some "nl" && ctx_lang = "nl" && (not (contains head "lang")) && contains head "Over ons"
  && undeclared = None
  && Data.with_context (fun () -> lang ~default:"de" (around "")) = "de"

let styles c = raw c.styles
let outlet c = raw c.body

let scripts c =
  if c.script = "" then raw "" else raw (String.concat "" [ "<script>"; c.data; "</script><script src=\""; c.script; "\" defer></script>" ])

let%test "a page boots its bundle; one that is still boots nothing, or the islands that are on it" =
  let island = Island.plain "x.mlx" (fun () () -> Markup.text "") in
  let scripts ?script view =
    Data.with_context @@ fun () ->
    let body = Markup.to_html (view ()) in
    Data.put_seed "k" "v";
    Markup.to_html (scripts (around ?script body))
  in
  let boots script = {|<script>window.__FUR_DATA__={"k":"v"}</script><script src="|} ^ script ^ {|" defer></script>|} in
  scripts (fun () -> Markup.text "") = ""
  && scripts (Island.render island) = boots "/_apps/fur_islands/main.js"
  && scripts ~script:"/_apps/den/main.js" (Island.render island) = boots "/_apps/den/main.js"
