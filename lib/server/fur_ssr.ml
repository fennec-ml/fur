(* Server render driver. Dispatches a request to a mounted app (longest base wins,
   strips the base), runs its data fetches between render passes, then assembles the
   app's chosen document. Generic over the generated [mount list].

   Per-request isolation: the Data context (seed + source), the Head tag registry, AND the active Router
   are ALL per-request — [handler] wraps each render in [Fur.Data.with_context] and
   activate a per-request CLONE of the app router (its own path signal), so concurrent renders across
   fibers AND domains never share or leak title/meta, data seeds, or the active route. *)

(* [target] is the request path, maybe with [?query] (a server hands the renderer both): mounts match the
   path alone; the router gets the whole target, so [Fur.query] works during SSR *)
let dispatch mounts target = Fur.Mount.of_path mounts (match String.index_opt target '?' with Some i -> String.sub target 0 i | None -> target)

(* The render — no Eio I/O (the [?source] fetcher is in-process). This is the shape
   a server consumes directly (path -> page option): [None] when no mount claims the path (fall
   through to the server's own 404), else the page, which is rendered when it is asked for: 200 for a
   matched one, 404 when the path fell to the app's not_found page (rest__.mlx). It STILL wraps in [Fur.Data.with_context]:
   a pure render does not yield, but it DOES run in parallel across domains on the real server, so the
   per-request globals it touches (Data seed + Head registry) must be fiber-local or two concurrent
   renders would race on — and leak — them. (Router active/current is set fresh below each call.)

   [?source] turns on server-side data: an in-process (path -> string option) fetcher
   run between render passes (synchronously — the source is in-process). Each pass renders,
   collects the data keys the tree asked for, fetches + seeds them, and re-renders until the
   tree stops asking (or 16 passes): the pass that asks for nothing new IS the page, so a page
   with no data renders exactly once. The seed is embedded for fast-render on the client.

   A request may want one value of the page and not the page ({!Fur.Data.asked}): the browser asks so for the data
   of a component again. The page is rendered all the same, for it may say no: that value is all that is answered.

   [?styles] is inlined into the document <style> (the extracted, scoped [%%style] of the
   app's components). Asset URLs (js/css <link>/<script>) stay the document template's
   concern. *)
let handler ?(styles = "") ?(head_extra = "") ?source ~(mounts : Fur.Mount.t list) (request : string) =
  let address, wanted = Fur.Data.asked request in
  (* [instead_of]: a page that raises [Missing] (its record isn't there, or isn't there for this caller) is answered by
     the app's own not-found page, rendered in its place — a real 404, never a 500. It is a render of its own: what the
     first one had fetched is not for whoever gets this one. Only what Fur itself had put into the seeds comes along, as
     the message that a session gives out once. *)
  let rec page ?instead_of (m : Fur.Mount.t) =
    (* per-request isolation: each render gets its own fiber-local seed table + Head registry + a clone
       of the app router (its own path signal), so parallel renders across domains never share or leak
       any of them — title/meta, data seeds, OR the active route *)
    Fur.Data.with_context @@ fun () ->
    let router = Fur.Router.clone_for_render m.router in
    Fur.Router.activate router;
    Fur.Router.set_path router address;
    Option.iter
      (fun seeds ->
        Fur_platform.Table.iter (fun key text -> if String.starts_with ~prefix:"__fur_" key then Fur.Data.put_seed key text) seeds;
        Fur.Router.render_missing router)
      instead_of;
    let render_root = m.root () in
    match (Fur.Data.rendered ?source (fun () -> Fur.to_html (render_root ())), wanted) with
    | exception Fur.Missing when instead_of = None -> page ~instead_of:(Fur_platform.seed_table ()) m
    | _, Some key -> Fur.Data.answer key
    | body, None ->
      let ctx = Fur.Doc.around ~head:head_extra ~styles ~script:(Fur.Mount.script m) body in
      (* an unmatched path renders the app's not_found page (rest__.mlx) — return it with a 404 status so
         crawlers and clients see a real not-found, not a soft-404 (200). A matched page is 200. *)
      let status = if Fur.Router.rendered_not_found router then 404 else 200 in
      `Html (status, Fur.document (m.document ctx))
  in
  dispatch mounts address |> Option.map (fun m () -> page m)

let%fixture app pages =
  let router = List.fold_left (fun router (path, page) -> Fur.Router.page path page router) (Fur.Router.make ~not_found:(fun () () -> Fur.text "no such den") ()) pages in
  { Fur.Mount.base = ""; root = (fun () () -> Fur.h "main" [] [ Fur.outlet () ]); router; document = (fun ctx -> Fur.raw ctx.body); app = "book"; static = false }

let%fixture answer ?source app path = match (Option.get (handler ?source ~mounts:[ app ] path)) () with `Html page -> page | _ -> failwith "no page"

let%test_unit "a page without its record is the page for what is not there, with a 404, and the next one is found again" =
  let den () () = match Fur.param "id" with Some "thorns" -> Fur.text "Den of Thorns" | _ -> raise Fur.Missing in
  let app = app [ ("/", fun () () -> Fur.text "the book"); ("/dens/:id", den) ] in
  let is path expected = Hunt_unit.check path (answer app path = expected) in
  is "/dens/thorns" (200, "<!doctype html><main>Den of Thorns</main>");
  is "/dens/cellar" (404, "<!doctype html><main>no such den</main>");
  is "/nowhere" (404, "<!doctype html><main>no such den</main>");
  is "/" (200, "<!doctype html><main>the book</main>")

let%test_unit "a page is rendered once, and once more for each round of data that it asks for" =
  let setups = ref 0 in
  let counted label = Fur.comp ~cid:"counted" (fun () -> incr setups; fun () -> Fur.text label) in
  let fox () () = Fur.frag [ counted "fox: "; Fur.text (Fur.Data.value (Fur.Data.string "fox-name" ~fallback:"…" ())) ] in
  let app = app [ ("/", fun () () -> counted "the book"); ("/fox", fox) ] in
  let is path expected times =
    setups := 0;
    let page = answer ~source:(function "fox-name" -> Some "Vixen" | _ -> None) app path in
    Hunt_unit.check path (page = (200, "<!doctype html><main>" ^ expected ^ "</main>"));
    Hunt_unit.check_eq (path ^ ", so many times") ~expected:times ~got:!setups
  in
  is "/" "the book" 1;
  is "/fox" "fox: Vixen" 2
