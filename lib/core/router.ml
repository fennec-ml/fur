(* An app has a base, and routes below it, so it works wherever it is mounted. [current] is the path below the base: the server sets it for a render, the browser when
   somebody follows a link, and the outlet reads it. *)

open Reactive
open Markup
module Platform = Fur_platform

(* a page is just a component (unit -> render). Its route params come from the
   ambient `param` accessor, so pages and components have the SAME shape. *)
type page = unit -> (unit -> vnode)

(* without a page the server answers there in a way of its own *)
type route = { pattern : Matcher.t; name : string; page : page option; apart : bool; within : (string * page) list; asked : string option }
type t = { base : string; fixed : string list;
           mutable latest : route list;  (* the last one first, for an app may have hundreds *)
           mutable routes : route list;  (* the same, as they were declared, once somebody has asked *) not_found : page option;
           current : string signal; mutable cur_params : Matcher.params;
           search : (string * string) list signal;  (* the current URL's query, decoded *)
           (* set by [outlet] on every render: true when the current path matched no route (so the
              not_found fallback — or an empty outlet — rendered). The SSR driver reads it after
              rendering to return a 404 status for an unmatched page. *)
           mutable last_not_found : bool }

(* One page may have another address in each language. Its pattern has one all the same: what stands in the address bar becomes that before anything here sees it, and
   every link that is made here goes the other way. *)
type spelling = { read : string -> string; write : string -> string }
let spelling = ref { read = (fun path -> path); write = (fun path -> path) }

let make ?(base = "") ?(fixed = []) ?not_found () =
  { base; fixed; latest = []; routes = []; not_found; current = signal "/"; cur_params = []; search = signal [];
    last_not_found = false }

(* The app of this render, so that a page need not name it. A server gives each render a copy of the router with its own path. The [Obj] is safe: only this module has
   the slot. *)
let activate (t : t) = Platform.slot_set "router" (Obj.repr t)

let current () : t =
  match Platform.slot_get "router" with
  | Some o -> (Obj.obj o : t)
  | None -> failwith "Router: no active app (call activate)"

(* Pages are rendered side by side, and two of them may do this at once: then both find the same. *)
let routes t =
  if t.routes = [] && t.latest <> [] then t.routes <- List.rev t.latest;
  t.routes

(* a per-request copy of the app router for a SERVER render: same routes, but its OWN path signal +
   params, so two concurrent requests to the same app never share (and corrupt) the current path. *)
let clone_for_render (t : t) : t =
  { t with routes = routes t; current = signal "/"; cur_params = []; search = signal []; last_not_found = false }

(* whether no route had the path: then the server answers with a 404 *)
let rendered_not_found (t : t) : bool = t.last_not_found

(* the path whose page raised {!Missing} rides in the render's seed: the SSR retry renders the
   not_found page in its place, and so does the browser's first render of the SAME path (the SSR 404
   and the hydrated page agree); navigating anywhere else renders as usual *)
let missing_key = "__fur_missing"
let render_missing (t : t) = Data.put_seed missing_key (peek t.current)
let is_missing rel = Data.seed missing_key = Some rel
(* A page says that what it should show does not exist. The outlet forgets it with the next render, so it has to be said in each. *)
let mark_not_found () = (current ()).last_not_found <- true

let add route t =
  let latest = route :: t.latest in
  t.latest <- latest;
  t.routes <- [];
  t

let page ?name ?(apart = false) ?(within = []) ?asked pattern p t =
  add { pattern = Matcher.of_string pattern; name = Option.value name ~default:pattern; page = Some p; apart; within; asked } t

let with_page ?(within = []) pattern p t =
  let t = clone_for_render t in
  let first = { pattern = Matcher.of_string pattern; name = pattern; page = Some p; apart = false; within; asked = None } and others = routes t in
  t.latest <- t.latest @ [ first ];
  t.routes <- first :: others;
  t

let not_found t = t.not_found

let elsewhere pattern t =
  add { pattern = Matcher.of_string pattern; name = pattern; page = None; apart = false; within = []; asked = None } t

(* the first route that takes a relative path, and what stands in its holes *)
let first t rel =
  let names = Path.split rel in
  List.find_map (fun r -> Option.map (fun params -> (r, params)) (Matcher.read r.pattern names)) (routes t)

let route t rel = Option.bind (first t rel) (fun (r, params) -> Option.map (fun page -> (r, page, params)) r.page)

let relativize base abs =
  if base = "" || base = "/" || not (Path.covers base abs) then abs
  else match String.sub abs (String.length base) (String.length abs - String.length base) with "" -> "/" | rel -> rel

let%test_unit "relativize strips base" =
  Hunt_unit.check_eq "relativize strips base"
    ~expected:"/products" ~got:(relativize "/shop" "/shop/products")

let%test_unit "relativize base->root" =
  Hunt_unit.check_eq "relativize base->root"
    ~expected:"/" ~got:(relativize "/shop" "/shop")

let%test "relativize: a base ends where a name does" =
  relativize "/admin" "/administrator" = "/administrator"

let%test_unit "root base passthrough" =
  Hunt_unit.check_eq "root base passthrough"
    ~expected:"/x" ~got:(relativize "" "/x")

let absolutize base rel =
  if base = "" || base = "/" then rel else if rel = "/" then base else base ^ rel

let%test_unit "absolutize prefixes" =
  Hunt_unit.check_eq "absolutize prefixes"
    ~expected:"/shop/products" ~got:(absolutize "/shop" "/products")

let%test_unit "absolutize root->base" =
  Hunt_unit.check_eq "absolutize root->base"
    ~expected:"/shop" ~got:(absolutize "/shop" "/")

(* The part of a path that a layout is for: /p/sand of /p/sand/settings, if it is the layout of /p/:pack. *)
let part_of rel layout =
  let rec first n = function name :: rest when n > 0 -> name :: first (n - 1) rest | _ -> [] in
  String.concat "/" (first (List.length (Path.split layout)) (Path.split rel))

(* does one of this app's routes match [href] (an absolute path, query/hash ignored)? A miss is not
   this app's page — a server form, a handler, another app on the host, a real 404 — so the client
   router leaves it to a full page load instead of rendering its own not-found for it *)
let handles (t : t) (href : string) : bool =
  let cut = match String.index_opt href '?', String.index_opt href '#' with
    | Some i, Some j -> String.sub href 0 (min i j)
    | Some i, None | None, Some i -> String.sub href 0 i
    | None, None -> href
  in
  (* with two slashes at its beginning it names another host *)
  let of_this_host = String.starts_with ~prefix:"/" cut && not (String.starts_with ~prefix:"//" cut) in
  let path = !spelling.read (Path.plain cut) in
  let query =
    let behind = String.length cut in
    if behind < String.length href && href.[behind] = '?' then
      let query = String.sub href (behind + 1) (String.length href - behind - 1) in
      Url.parse (match String.index_opt query '#' with Some i -> String.sub query 0 i | None -> query)
    else []
  in
  let here = peek t.current and there = relativize t.base path in
  let is_let_in from into =
    let apart = function Some (r, _) -> r.apart | None -> false in
    let has_asked layout = match from with Some (r, _) -> List.mem_assoc layout r.within && part_of here layout = part_of there layout | None -> false in
    not (apart from || apart into) && match into with Some ({ asked = Some layout; _ }, _) -> has_asked layout | _ -> true
  in
  let stays_fixed () =
    let said name at query = match Option.bind (first t at) (fun (_, params) -> List.assoc_opt name params) with Some _ as said -> said | None -> List.assoc_opt name query in
    List.for_all (fun name -> said name here (peek t.search) = said name there query) t.fixed
  in
  of_this_host && Path.covers t.base path && Option.is_some (route t there) && (here = there || is_let_in (first t here) (first t there)) && stays_fixed ()

let%test "what is fixed for a page is changed by loading another one, wherever in the address it stands" =
  let blank () () = Markup.text "" in
  let site = make ~base:"/s" ~fixed:[ "lang" ] () |> page "/map" blank |> page "/:lang" blank |> page "/:lang/about" blank in
  let from here = set site.current here; handles site in
  from "/de" "/s/de/about?x=1#top" && (not (from "/de" "/s/en/about")) && (not (from "/map" "/s/map?lang=de")) && from "/map" "/s/map?x=lang" && not (from "/map" "/s/de")

let%test "an app handles only its own routes: a server page on the same host is a full load" =
  let dummy _ = fun () -> Markup.text "" in
  let root = make () |> page "/p/:pack" dummy |> page "/p/:pack/b/:board" dummy
             |> page "/docs/*" dummy in
  let shop = make ~base:"/shop" () |> page "/" dummy |> page "/products/:id" dummy in
  handles root "/p/sand" && handles root "/p/sand/b/7?card=3#top" && handles root "/docs/a/b"
  && (not (handles root "/p/sand/settings")) && (not (handles root "/logout"))
  && handles shop "/shop" && handles shop "/shop/products/7"
  && (not (handles shop "/shop/cart"))
  && handles shop "/shop/" && (not (handles root "//p/sand")) && not (handles root "https://p/sand")
  (* only paths under the app's base: "/new" is not the tool's "/:pack" *)
  && (let tool = make ~base:"/p" () |> page "/:pack" dummy in
      handles tool "/p/sand" && (not (handles tool "/new")) && not (handles tool "/px/sand"))

let%test "a page that stands apart is loaded, and so is the next one; its own query is not" =
  let blank () () = Markup.text "" in
  let shop = make ~base:"/shop" () |> page "/" blank |> page "/about" blank |> page ~apart:true "/orders/:id" blank in
  let from here = set shop.current (relativize "/shop" here); handles shop in
  (not (from "/shop" "/shop/orders/7")) && from "/shop" "/shop/about"
  && (not (from "/shop/orders/7" "/shop/about")) && (not (from "/shop/orders/7" "/shop/orders/8")) && from "/shop/orders/7" "/shop/orders/7?tab=mail"

let%test "the server is asked at the door of a layout, and not again behind it" =
  let blank () () = Markup.text "" in
  let pack = ("/p/:pack", blank) and settings = ("/p/:pack/settings", blank) in
  let tool = make () |> page "/" blank |> page ~within:[ pack ] ~asked:"/p/:pack" "/p/:pack" blank |> page ~within:[ pack ] ~asked:"/p/:pack" "/p/:pack/members" blank
             |> page ~within:[ pack; settings ] ~asked:"/p/:pack/settings" "/p/:pack/settings" blank |> page "/*" blank in
  let from here = set tool.current here; handles tool in
  (not (from "/" "/p/sand")) && from "/p/sand" "/p/sand/members" && (not (from "/p/sand" "/p/dune")) && from "/p/sand" "/"
  && (not (from "/p/sand/members" "/p/sand/settings")) && from "/p/sand/settings" "/p/sand/members" && not (from "/p/sand/else" "/p/sand")

let%test "an address that the server answers by itself is no page of the app, though a pattern behind it would take it" =
  let shop = make ~base:"/shop" () |> elsewhere "/products/new" |> page "/products/:id" (fun () () -> Markup.text "") in
  (not (handles shop "/shop/products/new")) && handles shop "/shop/products/7"

(* a query string → decoded pairs, like a form (see Url.parse) *)
let parse_query = Url.parse

(* search params: decoded like a form (%XX, '+'), a bare key is "", a malformed escape stays literal *)
let%test "Router.parse_query decodes like a form" =
  parse_query "slow=1&q=two+words&x=a%20b%2Fc&flag&bad=%zz&tail=%4" =
    [ ("slow", "1"); ("q", "two words"); ("x", "a b/c"); ("flag", ""); ("bad", "%zz"); ("tail", "%4") ]
  && parse_query "" = []

let base t = t.base                          (* the app's mount prefix *)
let current_path t = get t.current          (* reactive: relative path *)
(* [abs] is a request TARGET: the path, maybe with [?query] (and a [#fragment], which never reaches a
   server and is ignored). Routes match the path alone; the query feeds [query]/[query_params]. The path of
   a request is plain, and here that of the browser becomes it: both sides render the same page of it. *)
let set_path t abs =
  let abs = match String.index_opt abs '#' with Some i -> String.sub abs 0 i | None -> abs in
  let path, q =
    match String.index_opt abs '?' with
    | None -> (abs, "")
    | Some i -> (String.sub abs 0 i, String.sub abs (i + 1) (String.length abs - i - 1))
  in
  set t.current (relativize t.base (!spelling.read (Path.plain path)));
  set t.search (parse_query q)

(* per-request Router isolation: the SSR driver activates a per-request CLONE of the app router (its own
   path signal), so two concurrent requests to one app never share the current path (a wrong-route
   hazard). A later render must start fresh, not inherit the prior render's path. *)
let%test "Router active app + path are per-context — a fresh render does not inherit the prior route" =
  let r = make ~base:"" () in
  let _ =
    Data.with_context (fun () ->
        activate (clone_for_render r);
        set_path (current ()) "/was-here")
  in
  let fresh =
    Data.with_context (fun () ->
        activate (clone_for_render r);
        current_path (current ()))
  in
  fresh = "/"

let query_params t = get t.search           (* reactive: the current query, decoded *)
let set_params t params = t.cur_params <- params

(* reverse routing: build the RELATIVE path for a named route + params *)
let build t name args =
  match List.find_opt (fun r -> r.name = name) (routes t) with
  | None -> failwith ("router: unknown route " ^ name)
  | Some r -> Matcher.fill r.pattern args

let%test_unit "reverse build" =
  let dummy _ = fun () -> Markup.text "" in
  let t = make ~base:"/shop" ()
          |> page ~name:"product" "/products/:id" dummy
          |> page ~name:"home" "/" dummy in
  Hunt_unit.check_eq "reverse build"
    ~expected:"/products/7" ~got:(build t "product" [("id","7")])

(* absolute (base-prefixed) href for a named route *)
let href t name args = !spelling.write (absolutize t.base (build t name args))

let%test_unit "href base-prefixed" =
  let dummy _ = fun () -> Markup.text "" in
  let t = make ~base:"/shop" ()
          |> page ~name:"product" "/products/:id" dummy
          |> page ~name:"home" "/" dummy in
  Hunt_unit.check_eq "href base-prefixed"
    ~expected:"/shop/products/7" ~got:(href t "product" [("id","7")])

let at base pattern args = !spelling.write (absolutize base Matcher.(fill (of_string pattern) args))

(* the address of the page that is shown, as its links say it *)
let pathname t = !spelling.write (absolutize t.base (get t.current))

(* What Printf makes of a format, with each hole through [hole]: of its result nobody can tell any more whether a slash is
   one of the format or belongs to a name that was put in. *)
let rec print ~hole b (made : (unit, string) CamlinternalFormat.acc) =
  let add before s = print ~hole b before; Buffer.add_string b s in
  match made with
  | End_of_acc -> ()
  | Acc_string_literal (before, s) -> add before s
  | Acc_char_literal (before, c) -> add before (String.make 1 c)
  | Acc_data_string (before, s) -> add before (hole s)
  | Acc_data_char (before, c) -> add before (hole (String.make 1 c))
  | Acc_delay (before, f) -> add before (hole (f ()))
  | Acc_formatting_lit (before, lit) -> add before (CamlinternalFormat.string_of_formatting_lit lit)
  | Acc_formatting_gen (before, _) | Acc_flush before -> add before ""
  | Acc_invalid_arg (_, why) -> invalid_arg why

(* The type of the format is the type of what goes into the path. While developing, a path that no route has raises. *)
let path t (CamlinternalFormatBasics.Format (fmt, _) : ('a, unit, string) format) : 'a =
  let link made =
    let written hole =
      let b = Buffer.create 64 in
      print ~hole b made;
      let s = Buffer.contents b in
      let path = match Seq.find (fun (_, c) -> c = '?' || c = '#') (String.to_seqi s) with Some (i, _) -> i | None -> String.length s in
      (Path.plain (String.sub s 0 path), String.sub s path (String.length s - path))
    in
    let path, query = written Path.encode in
    let spread path = List.find_map (fun r -> Matcher.spread r.pattern path) (routes t) in
    let path =
      match spread path with
      | Some path -> path
      | None when t.latest = [] -> path
      (* the value is one that no path can have, as ""; that is no mistake of the link, and no reason for the page to fail *)
      | None when Option.is_some (spread (fst (written (fun v -> if Path.is_name v then Path.encode v else "_")))) -> path
      | None -> failwith ("router: no route has the path " ^ path ^ " (Router.ext is for links out of the app)")
    in
    !spelling.write (absolutize t.base path) ^ query
  in
  CamlinternalFormat.make_printf link End_of_acc fmt

let%test_unit "typed path" =
  let dummy _ = fun () -> Markup.text "" in
  let t = make ~base:"/shop" ()
          |> page ~name:"product" "/products/:id" dummy
          |> page ~name:"home" "/" dummy in
  activate t;
  Hunt_unit.check_eq "typed path"
    ~expected:"/shop/products/7" ~got:(path t "/products/%d" 7)

let%test "an address that is written in another way is the same page, and its links are written so too" =
  let blank () () = Markup.text "" in
  let swap a b path = String.concat "/" (List.map (fun name -> if name = a then b else name) (String.split_on_char '/' path)) in
  Leaving.with_ref spelling { read = swap "dachse" "badgers"; write = swap "badgers" "dachse" } @@ fun () ->
  let t = make ~base:"/zoo" () |> page ~name:"one" "/badgers/:id" blank in
  set_path t "/zoo/dachse/7?x=badgers";
  peek t.current = "/badgers/7" && pathname t = "/zoo/dachse/7" && handles t "/zoo/dachse/8#top" && path t "/badgers/%d?of=badgers" 9 = "/zoo/dachse/9?of=badgers"
  && href t "one" [ ("id", "3") ] = "/zoo/dachse/3" && at "/zoo" "/badgers/:id" [ ("id", "4") ] = "/zoo/dachse/4"

let ext fmt = Printf.sprintf fmt

let%test_unit "ext raw" =
  Hunt_unit.check_eq "ext raw"
    ~expected:"/admin/3" ~got:(ext "/admin/%d" 3)

(* All at once, so the components of the new page are there when what they asked for at their mount runs. *)
let sync_path abs = flush_sync (fun () -> set_path (current ()) abs); flush_mounts ()
(* in the browser, a path this app has no page for (a server form, another app, a real 404) is a full
   page load — the same rule a clicked link follows *)
let navigate abs =
  if !is_browser && not (handles (current ()) abs) then Platform.location_assign abs
  else (Platform.push_state abs; sync_path abs)

(* the same page, by another address. What cannot be reached by going back is no page of its own *)
let readdress abs = Platform.replace_state abs; sync_path abs

let rec behind layout = function [] -> None | (name, _) :: rest -> if name = layout then Some rest else behind layout rest

(* What is shown in the outlet of a layout, [""] for the outermost one: the next layout of the page, and in the last one the page. Each is known by its part of
   the path, so a layout stays as it is while that does, and a page is another one with each path.

   The outlets hear of a new path in any order. One whose layout is about to go shows nothing, or the next page would begin in there and then once more in its own. *)
let outlet ?(within = "") t : vnode =
  comp ~cid:"__router_outlet" (fun () ->
    let mine = part_of (peek t.current) within in
    fun () ->
    let rel = get t.current in
    match (if is_missing rel then None else route t rel) with
    | Some (r, page, params) -> (
      t.last_not_found <- false; t.cur_params <- params;
      match if within = "" then Some r.within else if part_of rel within = mine then behind within r.within else None with
      | Some ((layout, frame) :: _) -> comp ~cid:(String.concat " " [ "layout"; layout; part_of rel layout ]) frame
      | Some [] -> comp ~cid:rel page
      | None -> text "")
    | None when within <> "" -> text ""
    (* the unmatched path binds as the tail, like a matched catch-all's: no leading slash *)
    | None -> t.last_not_found <- true; t.cur_params <- Option.get (Matcher.match_one ~pattern:"/*" rel);
      (match t.not_found with
       | Some pg -> comp ~cid:("__nf:" ^ rel) pg
       | None -> text ""))

let%fixture packs ?(counted = ignore) () =
  let named name = fun () -> counted name; fun () -> text (name ^ " ") in
  let frame name within = fun () -> counted name; fun () -> h name [] [ outlet ~within (current ()) ] in
  let pack = ("/p/:pack", frame "pack" "/p/:pack") and settings = ("/p/:pack/settings", frame "settings" "/p/:pack/settings") in
  make ~base:"/app" ~not_found:(named "lost") ()
  |> page "/" (named "start") |> page ~within:[ pack ] "/p/:pack" (named "boards") |> page ~within:[ pack ] "/p/:pack/members" (named "members")
  |> page ~within:[ pack; settings ] "/p/:pack/settings" (named "general") |> page ~within:[ pack; settings ] "/p/:pack/settings/plan" (named "plan")

let%test "a page that a server has drawn stands in the app for one render, whose links are those of the app" =
  let app = packs () |> elsewhere "/p/:pack/plan" in
  let one = with_page ~within:[ ("/p/:pack", fun () () -> h "pack" [] [ outlet ~within:"/p/:pack" (current ()) ]) ] "/p/:pack/plan" (fun () () -> text "drawn") app in
  let shown t = activate t; set_path t "/app/p/sand/plan"; Markup.to_html (outlet t) in
  shown one = "<pack>drawn</pack>" && path one "/p/%s/members" "sand" = "/app/p/sand/members" && (match path one "/nope" with _ -> false | exception Failure _ -> true)
  && shown app = "lost " && path (make ~base:"/app" ()) "/p/%s" "a b" = "/app/p/a%20b"

let%test "each layout stands around those that are deeper, and all of them around the page" =
  let t = packs () in
  activate t;
  let shown path = set_path t ("/app" ^ path); Markup.to_html (outlet t) in
  shown "/" = "start " && shown "/p/sand" = "<pack>boards </pack>" && shown "/p/sand/settings/plan" = "<pack><settings>plan </settings></pack>"
  && shown "/p/sand/nope" = "lost " && rendered_not_found t

let%test "a layout stays from one of its pages to the next, and nothing begins twice; for another pack it is another one" =
  let begun = ref [] in
  let t = packs ~counted:(fun name -> begun := name :: !begun) () in
  activate t;
  set_path t "/app/p/sand";
  let module Dom = Reconcile.Make (Reconcile.Fake) in
  let root = Reconcile.Fake.create_element "" in
  ignore (Dom.mount_root root (fun () -> h "main" [] [ outlet t ]));
  let goes path = begun := []; set_path t ("/app" ^ path); List.rev !begun in
  List.rev !begun = [ "pack"; "boards" ]
  && goes "/p/sand/members" = [ "members" ] && goes "/p/sand/settings" = [ "settings"; "general" ] && goes "/p/sand/settings/plan" = [ "plan" ]
  && goes "/p/sand" = [ "boards" ] && goes "/p/dune" = [ "pack"; "boards" ] && goes "/p/dune/settings" = [ "settings"; "general" ]
  && goes "/p/rock/settings" = [ "pack"; "settings"; "general" ] && goes "/nope" = [ "lost" ] && goes "/" = [ "start" ]

(* ambient param access for the active app's current route (page reads `param "id"`
   instead of receiving + destructuring a params assoc) *)
let param name = Matcher.param (current ()).cur_params name
let param_or name d = match param name with Some v -> v | None -> d

(* the tail a catch-all page reads as [rest] is the SAME shape whether the page is a matched nested
   catch-all (/docs/* → "a/b") or the root not-found fallback: no leading slash, so a template's
   "/{rest}" renders "/a/b", never "//a/b" *)
let%test "Router: the not-found tail and a matched catch-all tail share one shape (no leading slash)" =
  let tail_at path =
    Data.with_context (fun () ->
        let r =
          make ~base:"" ~not_found:(fun () () -> Markup.text (param_or "*" "?")) ()
          |> page "/docs/*" (fun () () -> Markup.text (param_or "*" "?"))
        in
        let r = clone_for_render r in
        activate r;
        set_path r path;
        ignore (Markup.to_html (outlet r));
        (param_or "*" "?", rendered_not_found r))
  in
  tail_at "/docs/a/b" = ("a/b", false) && tail_at "/nope/x" = ("nope/x", true)
