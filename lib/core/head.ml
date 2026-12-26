(* The <head> of a page, from the components on it.

   Any component registers a contribution in its SETUP via [Head.use (fun () -> [...])].
   The closure is a reactive effect, so reading a signal inside it makes that head
   entry DYNAMIC. Contributions register in depth-first tree order (a parent's setup
   runs before its children's), and [resolve] keeps the LAST occurrence per key — so
   a deeper/later component overrides a shallower one ("deepest wins").

   Rehydration safety: this is isomorphic code (identical on server + client). SSR
   emits each resolved tag with data-fh="<content-key>"; the client reconciles
   document.head keyed by that same key. Same inputs -> same resolve -> the client's
   first pass is a no-op. Defaults therefore belong in the app tree (e.g. App's
   setup), NOT baked server-only into the template, or the two sides would disagree. *)

open Reactive
open Markup
module Platform = Fur_platform

type tag =
  | Title of string
  | Meta of (string * string) list   (* attribute pairs, e.g. ["name","description"; "content",c] *)
  | Link of (string * string) list
  | Script of (string * string) list * string  (* attrs * inline body ("" if external) *)
  | Json_ld of string                (* the JSON for <script type="application/ld+json">, script-safe *)
  | Lang of string                   (* the document's language: <html lang>, not a <head> tag *)

(* typed tag builders — for dynamic batches via [use] (read like markup, stay data) *)
module Tag = struct
  let title s = Title s
  (* THE generic meta builder — give [~name] (a name-meta: description / robots / viewport / theme-color)
     or [~property] (a property-meta: Open Graph's og:*, article:*, …). There is deliberately no
     per-vocabulary sugar (no [og]/[twitter]/…) — you write the property string, and one builder covers
     every meta vocabulary without opening that pandora's box. *)
  let meta ?name ?property content =
    let key =
      match property with
      | Some p -> [ ("property", p) ]
      | None -> ( match name with Some n -> [ ("name", n) ] | None -> [] )
    in
    Meta (key @ [ ("content", content) ])
  let link ~rel ?(attrs = []) href = Link (("rel", rel) :: ("href", href) :: attrs)
  let script ?(attrs = []) ?(body = "") () = Script (attrs, body)
  (* every '<' as \u003c: the same value to a JSON parser (a '<' can only sit inside a
     string), and the body can never close its <script> early or open a comment *)
  let json_ld j =
    Json_ld (if String.contains j '<' then String.concat "\\u003c" (String.split_on_char '<' j) else j)
  let lang code = Lang code
end

let%test "structured data never ends its <script>, and says the same" =
  Tag.json_ld {|{"name":"Say \"hi\" </script><b>","n":3}|} = Json_ld {|{"name":"Say \"hi\" \u003c/script>\u003cb>","n":3}|}

(* the registry: ordered (source-id, tags) (a later source overrides an earlier) + the slot-id
   allocator. PER-REQUEST: fiber-local on the concurrent native server (via the Platform's render
   context — the SAME one Data uses, so one binding isolates both), a single global on the browser
   (one document). Lazily created on first use; the Obj cast is sound + contained here (only Head
   ever stores/reads this slot, always as a [ctx]). This is what stops one request's <title> from
   leaking into another's on the parallel server. *)
type ctx = { sources : (int * tag list) list signal; counter : int ref }

let ctx () : ctx =
  match Platform.slot_get "head" with
  | Some o -> (Obj.obj o : ctx)
  | None ->
    let c = { sources = signal []; counter = ref 0 } in
    Platform.slot_set "head" (Obj.repr c);
    c

(* the reactive registry for THIS request (server) / document (browser) — the client head reconciler
   subscribes to it. On the browser it is the one stable global signal; on the server, per-request. *)
let sources () : (int * tag list) list signal = (ctx ()).sources

(* Register a reactive contribution. Call ONCE per instance, in setup (it allocates
   a stable slot id). The effect recomputes [f] whenever a signal it read changes. *)
let use (f : unit -> tag list) : unit =
  let { sources; counter } = ctx () in
  let id = !counter in
  incr counter;
  let eff =
    mk_reaction (fun () ->
        let tags = f () in
        let cur = peek sources in
        set sources
          (if List.mem_assoc id cur
           then List.map (fun (i, t) -> if i = id then (i, tags) else (i, t)) cur
           else cur @ [ (id, tags) ]))
  in
  run_effect eff;
  (* on unmount: stop reacting AND drop this slot so its tags disappear *)
  on_cleanup (fun () ->
    dispose eff;
    set sources (List.filter (fun (i, _) -> i <> id) (peek sources)))

(* one-liner registrants for the common (static) case — Head.title "x" instead of
   Head.use (fun () -> [Head.Tag.title "x"]). Use [use] for dynamic/multi-tag. *)
let one t = use (fun () -> [ t ])
let title s = one (Tag.title s)
let description s = one (Tag.meta ~name:"description" s)
let meta ?name ?property v = one (Tag.meta ?name ?property v)
let link ~rel ?attrs href = one (Tag.link ~rel ?attrs href)
let json_ld j = one (Tag.json_ld j)
let lang code = one (Tag.lang code)

(* a content fingerprint for keys: rendered into the SSR head (data-fh) and recomputed in the
   browser, so it must agree native ↔ jsoo — [Hashtbl.seeded_hash] on a string is specified to (the
   stdlib's portable hash; jsoo's runtime mirrors it), and two seeds give 60 bits. (Digest/MD5 here
   cost every client bundle the md5 runtime, and [Hashtbl] itself would bring [Printf].) *)
external hash : int -> int -> int -> string -> int = "caml_hash" [@@noalloc]

let fingerprint s =
  let digits seed =
    let h = hash 10 100 seed s in
    String.init 8 (fun i -> "0123456789abcdef".[(h lsr (28 - (4 * i))) land 15])
  in
  digits 1 ^ digits 2

let%test "it is Hashtbl.seeded_hash" = fingerprint "a fox" = Printf.sprintf "%08x%08x" (Hashtbl.seeded_hash 1 "a fox") (Hashtbl.seeded_hash 2 "a fox")

(* the content-key that identifies a tag for dedupe + DOM reconciliation *)
let tag_key = function
  | Title _ -> "title"
  | Meta a -> "meta:" ^ (match List.assoc_opt "name" a with
      | Some n -> n
      | None -> (match List.assoc_opt "property" a with
          | Some p -> p | None -> fingerprint (String.concat "|" (List.map (fun (k,v) -> k ^ "=" ^ v) a))))
  | Link a ->
    (* rel + href name a link; hreflang/media/sizes tell apart the links that share both — the English
       alternate and [x-default] pointing at one URL, a stylesheet per media, an icon per size *)
    let get k = Option.value ~default:"" (List.assoc_opt k a) in
    let variant = String.concat "" (List.filter_map (fun k -> Option.map (fun v -> ":" ^ k ^ "=" ^ v) (List.assoc_opt k a)) [ "hreflang"; "media"; "sizes" ]) in
    "link:" ^ get "rel" ^ ":" ^ get "href" ^ variant
  | Script (a, b) -> "script:" ^ (match List.assoc_opt "src" a with Some s -> s | None -> fingerprint b)
  | Json_ld j -> "jsonld:" ^ fingerprint j
  | Lang _ -> "lang"

let%test_unit "tag_key title" =
  Hunt_unit.check_eq "tag_key title"
    ~expected:"title" ~got:(tag_key (Tag.title "z"))

(* pinned: these exact keys are what the SSR head carries and the browser recomputes (the jsoo side
   was checked against node once; a change here is a change to every rendered page's data-fh) *)
let%test "head fingerprints are pinned (a change re-keys every rendered head)" =
  tag_key (Tag.json_ld {|{"@type":"Thing"}|}) = "jsonld:" ^ fingerprint {|{"@type":"Thing"}|}
  && String.length (fingerprint "x") = 16
  && fingerprint "<script>a</script>" <> fingerprint "<script>b</script>"

let%test_unit "tag_key meta" =
  Hunt_unit.check_eq "tag_key meta"
    ~expected:"meta:description" ~got:(tag_key (Tag.meta ~name:"description" "z"))

(* flatten all contributions in order, then keep the LAST tag per key *)
let resolve srcs =
  let all = List.concat_map snd srcs in
  let rec dedupe seen acc = function
    | [] -> acc
    | t :: rest ->
      let k = tag_key t in
      if List.mem k seen then dedupe seen acc rest else dedupe (k :: seen) (t :: acc) rest
  in
  dedupe [] [] (List.rev all)  (* reversed: last occurrence wins, result restored to order *)

let%test_unit "title last wins" =
  let r = resolve [ (0, [Tag.title "A"; Tag.meta ~name:"description" "old"]);
                          (1, [Tag.title "B"; Tag.meta ~name:"description" "new"; Tag.meta ~property:"og:x" "y"]) ] in
  Hunt_unit.check "title last wins"
    (List.exists (function Title "B" -> true | _ -> false) r)

let%test_unit "stale title dropped" =
  let r = resolve [ (0, [Tag.title "A"]); (1, [Tag.title "B"]) ] in
  Hunt_unit.check "stale title dropped"
    (not (List.exists (function Title "A" -> true | _ -> false) r))

let%test_unit "meta deduped by name (last)" =
  let r = resolve [ (0, [Tag.meta ~name:"description" "old"]);
                          (1, [Tag.meta ~name:"description" "new"]) ] in
  Hunt_unit.check "meta deduped by name (last)"
    (List.exists (function Meta a -> List.assoc_opt "content" a = Some "new" | _ -> false) r)

let%test_unit "non-conflicting kept" =
  let r = resolve [ (0, [Tag.title "A"]);
                          (1, [Tag.meta ~property:"og:x" "y"]) ] in
  Hunt_unit.check "non-conflicting kept"
    (List.exists (function Meta a -> List.assoc_opt "property" a = Some "og:x" | _ -> false) r)

let%test "alternates sharing a URL stay distinct by hreflang; a link re-registered still dedupes" =
  let alt l = Tag.link ~rel:"alternate" ~attrs:[ ("hreflang", l) ] "https://x.example/en/about" in
  let r = resolve [ (0, [ alt "en"; alt "x-default"; alt "de" ]); (1, [ alt "en" ]) ] in
  List.length r = 3
  && tag_key (Tag.link ~rel:"canonical" "/a") = "link:canonical:/a"

let attrs_str a = String.concat "" (List.map (fun (k, v) -> String.concat "" [ " "; k; "=\""; escape v; "\"" ]) a)

(* the language the page declared (the last [lang] wins, like [title]), if any *)
let resolved_lang () = List.find_map (function Lang l -> Some l | _ -> None) (resolve (peek (ctx ()).sources))

(* server render: a string of resolved head tags, each marked with its key (the language is not a
   head tag — the document puts it on <html> via [Doc.lang]) *)
let to_ssr () =
  resolve (peek (ctx ()).sources)
  |> List.filter (function Lang _ -> false | _ -> true)
  |> List.map (fun t ->
      let element ?(attrs = "") ?body name =
        let closed = match body with None -> ">" | Some body -> String.concat "" [ ">"; body; "</"; name; ">" ] in
        String.concat "" [ "<"; name; " data-fh=\""; tag_key t; "\""; attrs; closed ]
      in
      match t with
      | Title s -> element "title" ~body:(escape s)
      | Meta a -> element "meta" ~attrs:(attrs_str a)
      | Link a -> element "link" ~attrs:(attrs_str a)
      | Script (a, body) -> element "script" ~attrs:(attrs_str a) ~body
      | Json_ld body -> element "script" ~attrs:" type=\"application/ld+json\"" ~body
      | Lang _ -> "")
  |> String.concat ""

(* per-request Head isolation: each render context (a [Data.with_context] binding — fiber-local
   on the concurrent server, the reset fallback outside Eio) gets its OWN Head registry, so one render's
   <title>/meta can never leak into the next. Unit-level proof of the server fix; the http suite proves
   it end-to-end (a no-title /hello after a titled /). *)
let%test "Head registry is per-context — tags do not leak across renders" =
  let sub h n =
    let nh = String.length h and nn = String.length n in
    let rec go i = i + nn <= nh && (String.sub h i nn = n || go (i + 1)) in
    nn = 0 || go 0
  in
  let h1 = Data.with_context (fun () -> title "Page A"; to_ssr ()) in
  let h2 = Data.with_context (fun () -> title "Page B"; to_ssr ()) in
  let h3 = Data.with_context (fun () -> to_ssr ()) in
  sub h1 "Page A"
  && (not (sub h1 "Page B"))
  && sub h2 "Page B"
  && (not (sub h2 "Page A"))  (* B's render must not see A's title *)
  && (not (sub h3 "Page A"))
  && (not (sub h3 "Page B"))  (* a no-title render is empty — the exact /hello leak, guarded *)
