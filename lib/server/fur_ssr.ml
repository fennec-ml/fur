(* Finds the app of a path, renders until nothing new is asked for, and puts its document around. *)

(* [target] is the request path, maybe with [?query] (a server hands the renderer both): mounts match the
   path alone; the router gets the whole target, so [Fur.query] works during SSR *)
let dispatch mounts target = Fur.Mount.of_path mounts (match String.index_opt target '?' with Some i -> String.sub target 0 i | None -> target)

(* Each render has a context of its own, since others run at the same time on other cores and fibers. After 16 rounds a page is as it is: something in it asks for
   another address each time. *)
let handler ?(styles = "") ?(head_extra = "") ?source ?(drawing = fun _ draw -> draw ()) ~(mounts : Fur.Mount.t list) (request : string) =
  let address, wanted = Fur.Data.asked request in
  (* A page that raises [Missing] is answered by the app's own page for that, in a render of its own: what the first had fetched is not for whoever gets this one. Only
     what Fur itself had put into the seed comes along, as the message that a session gives out once. *)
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
    match (Fur.Data.rendered ?source (fun () -> drawing m (fun () -> Fur.to_html (render_root ()))), wanted) with
    | exception Fur.Missing when instead_of = None -> page ~instead_of:(Fur_platform.seed_table ()) m
    | _, Some key -> Fur.Data.answer key
    | body, None ->
      let ctx = Fur.Doc.around ~head:head_extra ~styles ~script:(Fur.Mount.script m) body in
      (* an unmatched path renders the app's not_found page (not_found.mlx) — return it with a 404 status so
         crawlers and clients see a real not-found, not a soft-404 (200). A matched page is 200. *)
      let status = if Fur.Router.rendered_not_found router then 404 else 200 in
      `Html (status, Fur.document (m.document ctx))
  in
  dispatch mounts address |> Option.map (fun m () -> page m)

let%fixture app pages =
  let router = List.fold_left (fun router (path, page) -> Fur.Router.page path page router) (Fur.Router.make ~not_found:(fun () () -> Fur.text "no such den") ()) pages in
  { Fur.Mount.base = ""; root = (fun () () -> Fur.h "main" [] [ Fur.outlet () ]); router; document = (fun ctx -> Fur.raw ctx.body); app = "book"; static = false }

let%fixture answer ?source ?drawing app path = match (Option.get (handler ?source ?drawing ~mounts:[ app ] path)) () with `Html page -> page | _ -> failwith "no page"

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

let%test "what is around a drawing is not around what is fetched for it" =
  let draws = ref false and said = ref [] in
  let drawing _ draw = draws := true; Fun.protect ~finally:(fun () -> draws := false) draw in
  let say who = said := (who, !draws) :: !said in
  let fox () () = say "component"; Fur.text (Fur.Data.value (Fur.Data.string "fox-name" ~fallback:"…" ())) in
  let source _ = say "source"; Some "Vixen" in
  let page = answer ~source ~drawing (app [ ("/fox", fox) ]) "/fox" in
  page = (200, "<!doctype html><main>Vixen</main>") && List.rev !said = [ ("component", true); ("source", false); ("component", true) ]
