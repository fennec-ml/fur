(* Partial hydration for server-rendered pages. A page of a STATIC app (its document
   loads no app bundle) is plain HTML; only the islands on it hydrate — each on its own, from its own
   props. An island is a component that declares itself ([let island = Island.v __FILE__ codec view]);
   a page embeds it as [<Oracle.island deck=(d) />] (the ppx lowers that to [Island.render]). The server emits a <fur-island> marker carrying the
   name + the props JSON (as the props' own {!Json.t} writes it) around
   the SSR'd view, and notes that this render used an island; the islands bundle (generated from
   every island in web/components) hydrates each marker in place. A page with no island ships no JS. *)

open Markup
module Platform = Fur_platform

type 'p t = { name : string; json : 'p Json.t; view : 'p -> vnode }
type packed = Packed : 'p t -> packed

(* [make] is the component's own [make (p : props) ()] (setup → render thunk); the island
   instantiates it exactly as JSX does — [comp ~cid (fun () -> make p ())] — so it is a real
   component instance with its own reactive scope, on the server and in the browser alike *)
let v file json make =
  (* the module name from __FILE__ — by hand, not via [Filename] (its init, and the Random it keeps,
     would be paid by every client bundle) *)
  let base = match String.rindex_opt file '/' with Some i -> String.sub file (i + 1) (String.length file - i - 1) | None -> file in
  let name = match String.index_opt base '.' with Some i -> String.sub base 0 i | None -> base in
  { name; json; view = (fun p -> comp ~cid:("island:" ^ name) (fun () -> make p ())) }
let plain file make = v file Json.unit (fun () () -> make ())
let name t = t.name
let pack t = Packed t
let script = "/_apps/fur_islands/main.js"  (* beside the bundles of the apps *)

(* per render: did any island render? (fiber-local on the server, like the Head registry) *)
let used () = match Platform.slot_get "islands" with Some o -> (Obj.obj o : bool) | None -> false

let view t = t.view
let decode t text = t.json.read text

let%fixture text_json () = { Json.write = Printf.sprintf "%S"; read = (fun s -> try Ok (Scanf.sscanf s "%S" Fun.id) with _ -> Error "no text") }

let%test "Island: the props round-trip through the codec (what the browser decodes)" =
  let island_ = v "web/components/greeter.mlx" (text_json ()) (fun _ () () -> Markup.text "") in
  decode island_ ("\"bo\"") = Ok "bo" && name island_ = "greeter"

let render t p =
  Platform.slot_set "islands" (Obj.repr true);
  h "fur-island"
    [ attr "data-island" t.name; attr "data-props" (t.json.write p); attr "style" "display:contents" ]
    [ t.view p ]

(* islands: the server half — the marker, its props, the per-render flag, the document slot *)
let%test "Island.render: the SSR'd view inside a marker carrying the name + the props JSON" =
  let island_ = v "web/components/greeter.mlx" (text_json ()) (fun who () () -> Markup.h "b" [] [ Markup.text ("hi " ^ who) ]) in
  let html = Data.with_context (fun () -> Markup.to_html (render island_ "ana")) in
  Hunt_unit.contains html {|<fur-island data-island="greeter" data-props="&quot;ana&quot;"|}
  && Hunt_unit.contains html "<b>hi ana</b></fur-island>"

let%test "Island.used is per render: set by a render, fresh in the next context" =
  let island_ = plain "x.mlx" (fun () () -> Markup.text "") in
  let used_after_render = Data.with_context (fun () -> ignore (Markup.to_html (render island_ ())); used ()) in
  let fresh = Data.with_context (fun () -> used ()) in
  used_after_render && not fresh
