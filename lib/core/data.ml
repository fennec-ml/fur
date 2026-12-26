(* What a page loads, on both sides.

   A resource is a SIGNAL of state — never awaited mid-render. The component reads
   it reactively (with a fallback while loading), and the async result's only job is
   to [set] the signal. That single idea dissolves the Eio<->Promise mismatch: each
   platform resolves into a [set], nothing blocks the render.

   The same keyed table serves SSR-embed and client-seed (Meteor fast-render):
   - SERVER: the driver fills [seed] (= the request's data context) by actually
     running fetches in Eio fibers, then serializes it into the page.
   - CLIENT: [seed] is loaded from window.__FUR_DATA__. A resource whose key is
     present resolves SYNCHRONOUSLY (no fetch, no loading flash, hydration matches),
     and the entry is consumed so later/dynamic fetches hit the network for real.

   The [source] hook is the only platform split (the SOURCE functor, as a ref): on
   the server it forks an Eio fiber; on the client it does a real fetch. *)

open Reactive
module Platform = Fur_platform

(* a resource is Loading until its json arrives, then Ready. There is deliberately no Failed
   state YET: the platform source callback only delivers success, so a failed fetch keeps the
   resource Loading and readers keep serving [fallback] — degrade, never crash. Surfacing fetch
   errors means widening the public [set_source] contract; do that as a feature, not here. *)
type 'a state = Loading | Ready of 'a
type 'a t = { st : 'a state signal; key : string; decode : string -> 'a; fallback : 'a }

(* key -> raw payload string. Client: seeded from __FUR_DATA__, consumed once.
   Server: the per-request data context the driver fills + serializes. *)
(* IMPORTANT: per-request state — [seed] AND [source] below are the request's data
   context + fetch strategy; both must be fiber-local on the concurrent server (two
   requests fetching different data would otherwise share one table). *)
(* The per-request seed table + fetch source live in the platform: FIBER-LOCAL on the concurrent
   native server (so simultaneous SSR requests never share a table), a single global on the browser
   / outside an Eio run. [with_context] establishes a fresh per-request context (the SSR driver
   wraps each concurrent render in it). This keeps the resource/value/refetch API identical. *)
let seed_table () = Platform.seed_table ()

(* what was asked for in this context before anybody rendered: by the function that makes the view *)
let early : (string * (string -> unit)) list Per_render.key = Per_render.key ()

let with_context f =
  Platform.with_data_context (fun () ->
      if !is_browser then f ()
      else begin
        let scope : (unit -> unit) list ref = ref [] in
        Platform.slot_set render_scope_slot (Obj.repr scope);
        Platform.set_data_source (fun key tell -> Per_render.set early ((key, tell) :: Option.value (Per_render.get early) ~default:[]));
        Fun.protect f ~finally:(fun () ->
            (* newest first, as an unmount runs them; one failing cleanup never skips the rest *)
            List.iter (fun g -> try g () with _ -> ()) !scope;
            scope := [])
      end)

let%test "Per_render: each render has its own value — one request never sees another's" =
  let k : int ref Per_render.key = Per_render.key () in
  let a = with_context (fun () -> let r = Per_render.get_or k (fun () -> ref 0) in incr r; incr r; !(Per_render.get_or k (fun () -> ref 100))) in
  let b = with_context (fun () -> Per_render.get k) in
  a = 2 && b = None

(* the per-request leak: a server render's [watch]/[memo] used to file its disposer in the process-wide
   root scope, where nothing ever ran it — so a long-lived signal it read kept one more subscriber, and
   the process one more closure, per request, forever *)
let%test "a server render's cleanups run when its context ends: a long-lived signal keeps no subscriber from it" =
  let global = Reactive.signal 1 in
  let cleaned = ref 0 in
  let render () =
    with_context (fun () ->
        let doubled = Reactive.memo (fun () -> Reactive.get global * 2) in
        let (_stop : unit -> unit) = Reactive.watch (fun () -> ignore (Reactive.get doubled)) in
        Reactive.on_cleanup (fun () -> incr cleaned);
        Markup.to_html (Markup.h "b" [] [ Markup.Text (string_of_int (Reactive.peek doubled)) ]))
  in
  let pages = List.init 50 (fun _ -> render ()) in
  List.for_all (( = ) "<b>2</b>") pages && !cleaned = 50 && Atomic.get global.Reactive.subs = []

let%test "a render's cleanups run even when it raises, and one failing cleanup never skips the rest" =
  let ran = ref [] in
  (try
     with_context (fun () ->
         Reactive.on_cleanup (fun () -> ran := "first" :: !ran);
         Reactive.on_cleanup (fun () -> failwith "boom");
         Reactive.on_cleanup (fun () -> ran := "last" :: !ran);
         failwith "render failed")
   with Failure _ -> ());
  List.rev !ran = [ "last"; "first" ]

let put_seed k v = Hashtbl.replace (seed_table ()) k v

let%test "a render's context is its own: nothing it seeds or sets outlives it, and a nested one restores the outer" =
  let k : string Per_render.key = Per_render.key () in
  with_context (fun () ->
      Per_render.set k "outer";
      put_seed "page" "1";
      let inner = with_context (fun () -> Per_render.set k "inner"; put_seed "page" "2"; Per_render.get k) in
      inner = Some "inner" && Per_render.get k = Some "outer" && Hashtbl.find_opt (seed_table ()) "page" = Some "1")
  && with_context (fun () -> Per_render.get k = None)

let take_seed k =
  let s = seed_table () in
  match Hashtbl.find_opt s k with
  | None -> None
  | Some v -> if !is_browser then Hashtbl.remove s k; Some v  (* client consumes; server keeps for pass 2 + embed *)
let clear_seed () = Hashtbl.clear (seed_table ())

(* platform SOURCE: deliver a key's raw payload to a continuation. Default no-op
   (overridden by the server driver / the client fetch binding via [set_source]). *)
let set_source f = Platform.set_data_source f

let resource ~key ?(client_only = false) ~fallback ~decode () =
  let initial, fetch_now =
    match take_seed key with
    | Some json -> (Ready (decode json), false)              (* seed/ctx hit: synchronous *)
    | None -> (Loading, not (client_only && not !is_browser)) (* server skips browser-only data *)
  in
  let st = signal initial in
  if fetch_now then (Platform.data_source ()) key (fun json -> set st (Ready (decode json)));
  { st; key; decode; fallback }

(* common case: string payload (no decoder). [Data.string "/api/x" ~fallback:"…" ()] *)
let string key ?(fallback = "") ?(client_only = false) () =
  resource ~key ~client_only ~fallback ~decode:Fun.id ()

(* A typed value. What cannot be read is as if it had never come: the fallback stays, and the page does not fail on foreign garbage. *)
let model (json : 'a Json.t) key ?(client_only = false) ~fallback () =
  resource ~key ~client_only ~fallback ~decode:(fun text -> Result.value (json.read text) ~default:fallback) ()

(* ---- the data of a component, whose fetcher stands beside it ----
   The server runs the fetcher between two passes of a render, and what it gives goes into the page. To have it anew the browser asks
   the page that is open, by the page's own address, and says in the query which value it wants. So whoever guards the page guards its
   data, and the fetcher knows the visitor and the props of that page. The fetchers belong to the render: nobody else gets at them, and
   they are gone with it. *)
module Server_only = struct
  (* there is no JSON of it, so it cannot get into a page; and the ppx leaves it out of the browser's copy *)
  type 'a t = Fetch of (unit -> 'a)

  let fn (f : unit -> 'a) : 'a t = Fetch f
  let run (Fetch f : 'a t) : 'a = f ()
end

type fetcher = { is_json : bool; run : unit -> string }

let fetchers : (string, fetcher) Hashtbl.t Per_render.key = Per_render.key ()

(* As with every resource the key is the address: here of the page that is open, with this in its query. *)
let parameter = "fur-data="
let local_key name = "?" ^ parameter ^ Url.encode name

let asked target =
  match String.split_on_char '?' target with
  | [] | [ _ ] -> (target, None)
  | path :: query -> (
    match List.partition (String.starts_with ~prefix:parameter) (String.split_on_char '&' (String.concat "?" query)) with
    | [], _ -> (target, None)
    | first :: _, others ->
      let from = String.length parameter in
      ( (if others = [] then path else path ^ "?" ^ String.concat "&" others),
        Some (local_key (Url.decode (String.sub first from (String.length first - from)))) ))

let%test "a page that is asked for one of its values: which one, and the address it has without that" =
  asked "/foxes?page=2&fur-data=a%20card&sort=age" = ("/foxes?page=2&sort=age", Some (local_key "a card"))
  && asked "/foxes?fur-data=who" = ("/foxes", Some (local_key "who"))
  && asked "/?fur-data=%7E%77ho&fur-data=whose" = ("/", Some (local_key "~who"))
  && asked "/foxes?q=what?&x=fur-data=who" = ("/foxes?q=what?&x=fur-data=who", None)
  && asked "/foxes" = ("/foxes", None)

let fetch key =
  let given { is_json; run } =
    if not (Hashtbl.mem (seed_table ()) key) then put_seed key (run ());
    let text = Hashtbl.find (seed_table ()) key in
    if is_json then `Json text else `Text text
  in
  Option.bind (Per_render.get fetchers) (fun all -> Option.map given (Hashtbl.find_opt all key))

(* What was asked for in one pass is fetched before the next one, and the pass that asks for nothing new is the page. *)
let rendered ?(source = fun _ -> None) ?(same = false) render =
  let asked_for = ref (if same then Option.value (Per_render.get early) ~default:[] else []) and tried = Hashtbl.create 8 in
  let before = Platform.data_source () in
  set_source (fun key tell ->
      if (not (Hashtbl.mem tried key)) && (same || not (List.mem_assoc key !asked_for)) then
        asked_for := (key, if same then tell else ignore) :: !asked_for);
  let give (key, tell) =
    if not (Hashtbl.mem tried key) then begin
      Hashtbl.replace tried key ();
      if fetch key = None then Option.iter (put_seed key) (source key)
    end;
    Option.iter tell (Hashtbl.find_opt (seed_table ()) key)
  in
  let rec passes n =
    let html = render () in
    match List.rev !asked_for with
    | [] -> html
    | _ when n > 16 -> html
    | batch -> asked_for := []; List.iter give batch; passes (n + 1)
  in
  Fun.protect ~finally:(fun () -> set_source before) (fun () -> passes 0)

let answer key =
  match fetch key with
  | Some (`Json json) -> `Json (200, json)
  | Some (`Text text) -> `Text (200, text)
  | None -> `Text (404, "fur: no component that the server renders on this page has a Data.local of this name")

let declare name fetcher =
  match (Sys.backend_type, Platform.slot_get render_scope_slot) with
  | Other _, _ ->
      (* the ppx leaves the fetcher out of web/'s copy for the browser; here it did not, and everybody can read it *)
      failwith
        ("fur: the server's fetcher of " ^ name ^ " is in the browser's bundle, with everything it uses. Write it in a \
          component of web/, whose copy for the browser is made without it")
  | _, None -> () (* outside of a render there is no page that could have it *)
  | _, Some _ -> Hashtbl.replace (Per_render.get_or fetchers (fun () -> Hashtbl.create 8)) (local_key name) fetcher

let local_client name ~(fallback : string) : string t = string (local_key name) ~fallback ()
let model_local_client json name ~(fallback : 'a) : 'a t = model json (local_key name) ~fallback ()

let local name ~fallback (fetcher : string Server_only.t) =
  declare name { is_json = false; run = (fun () -> Server_only.run fetcher) };
  local_client name ~fallback

let model_local (json : _ Json.t) name ~fallback (fetcher : 'a Server_only.t) =
  declare name { is_json = true; run = (fun () -> json.write (Server_only.run fetcher)) };
  model_local_client json name ~fallback

(* reactive readers (each subscribes via get) *)
let value r = match get r.st with Ready v -> v | _ -> r.fallback  (* fallback until ready *)

let%test_unit "seeded resource is ready value" =
  clear_seed ();
  put_seed "k" "v";
  let hit = string "k" ~fallback:"f" () in
  Hunt_unit.check_eq "seeded resource is ready value"
    ~expected:"v" ~got:(value hit)

let%test_unit "miss shows fallback" =
  clear_seed ();
  set_source (fun _ _ -> ());
  let miss = string "absent" ~fallback:"f" () in
  Hunt_unit.check_eq "miss shows fallback"
    ~expected:"f" ~got:(value miss)

let loading r = match get r.st with Loading -> true | _ -> false

let%test_unit "seeded not loading" =
  clear_seed ();
  put_seed "k" "v";
  let hit = string "k" ~fallback:"f" () in
  Hunt_unit.check "seeded not loading" (not (loading hit))

let%test_unit "miss is loading" =
  clear_seed ();
  set_source (fun _ _ -> ());
  let miss = string "absent" ~fallback:"f" () in
  Hunt_unit.check "miss is loading" (loading miss)

(* an explicit, dynamic refetch always hits the network (bypasses the seed) *)
let refetch r = set r.st Loading; (Platform.data_source ()) r.key (fun json -> set r.st (Ready (r.decode json)))

(* [s] as a JavaScript string into [b], the clean runs copied whole (as [escape_into] does): the documents of a
   live list are most of a page *)
let js_string_into b s =
  let n = String.length s in
  let flush from i = if i > from then Buffer.add_substring b s from (i - from) in
  let rec go from i =
    if i = n then flush from i
    else
      match String.unsafe_get s i with
      | '"' -> flush from i; Buffer.add_string b "\\\""; go (i + 1) (i + 1)
      | '\\' -> flush from i; Buffer.add_string b "\\\\"; go (i + 1) (i + 1)
      | '\n' -> flush from i; Buffer.add_string b "\\n"; go (i + 1) (i + 1)
      | '\r' -> flush from i; Buffer.add_string b "\\r"; go (i + 1) (i + 1)
      | '<' -> flush from i; Buffer.add_string b "\\u003c"; go (i + 1) (i + 1)  (* never let a value close the <script> *)
      | _ -> go from (i + 1)
  in
  Buffer.add_char b '"'; go 0 0; Buffer.add_char b '"'

(* serialize the data context to a <script>-safe JS assignment *)
let to_script () =
  let seeds = seed_table () in
  let quoted text = String.length text * 3 / 2 in  (* JSON is full of quotes *)
  let b = Buffer.create (Hashtbl.fold (fun key json size -> size + quoted key + quoted json + 8) seeds 32) in
  Buffer.add_string b "window.__FUR_DATA__={";
  let rest = ref false in
  Hashtbl.iter (fun key json ->
      if !rest then Buffer.add_char b ',';
      rest := true;
      js_string_into b key; Buffer.add_char b ':'; js_string_into b json) seeds;
  Buffer.add_char b '}';
  Buffer.contents b

(* a typed value, with the JSON of a page by hand: Fur has no library for it *)
type%fixture card = { who : string; count : int }

let%fixture card_json =
  { Json.write = (fun c -> Printf.sprintf {|{"who":%S,"count":%d}|} c.who c.count);
    read =
      (fun text ->
        match Scanf.sscanf text {|{"who":%S,"count":%d}|} (fun who count -> { who; count }) with
        | c when c.count >= 0 -> Ok c
        | _ -> Error "a count below 0"
        | exception _ -> Error "no card") }

let%fixture no_card = { who = "?"; count = 0 }

let%test "a typed value comes back as it was written" =
  with_context @@ fun () ->
  put_seed "/api/demo" (card_json.write { who = "Ada"; count = 7 });
  let r = model card_json "/api/demo" ~fallback:no_card () in
  value r = { who = "Ada"; count = 7 } && not (loading r)

let%test "what cannot be read is as if it had never come" =
  List.for_all
    (fun text ->
      with_context @@ fun () ->
      put_seed "/api/demo" text;
      value (model card_json "/api/demo" ~fallback:no_card ()) = no_card)
    [ {|{"who":"Ada","count":-1}|}; "<html>"; "" ]

let%test_unit "what a component has come by belongs to its render, and nobody else gets at it" =
  let render who =
    let text = local "who" ~fallback:"…" (Server_only.fn (fun () -> who)) in
    let card = model_local card_json "a card" ~fallback:no_card (Server_only.fn (fun () -> { who; count = 7 })) in
    (text, card)
  in
  let key name = Option.get (snd (asked ("/?fur-data=" ^ Url.encode name))) in
  with_context (fun () ->
      let text, card = render "Ada" in
      Hunt_unit.check "the fallback at first" (value text = "…" && value card = no_card);
      with_context (fun () ->
          ignore (render "Bob");
          Hunt_unit.check "each has their own" (fetch (key "who") = Some (`Text "Bob")));
      Hunt_unit.check "also afterwards" (fetch (key "who") = Some (`Text "Ada"));
      Hunt_unit.check "one that nobody has" (fetch (key "whose") = None);
      Hunt_unit.check "a model is JSON" (match fetch (key "a card") with Some (`Json _) -> true | _ -> false);
      let text, card = render "Eve" in
      Hunt_unit.check "it is fetched once for a page" (value text = "Ada" && value card = { who = "Ada"; count = 7 }));
  ignore (render "Mallory");
  Hunt_unit.check "nothing is left, and nothing is kept outside of a render" (fetch (key "who") = None)

let%test_unit "to_script assigns global" =
  clear_seed (); put_seed "u" "ok";
  let s = to_script () in
  Hunt_unit.check "to_script assigns global"
    (Hunt_unit.contains s "window.__FUR_DATA__={")

let%test_unit "to_script contains pair" =
  clear_seed (); put_seed "u" "ok";
  let s = to_script () in
  Hunt_unit.check "to_script contains pair"
    (Hunt_unit.contains s "\"u\":\"ok\"")

let%test "to_script: a value cannot end the <script>, nor its own string" =
  clear_seed (); put_seed "u" "</script>\n\"é\\\r";
  to_script () = {|window.__FUR_DATA__={"u":"\u003c/script>\n\"é\\\r"}|}
