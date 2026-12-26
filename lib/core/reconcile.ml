(* The create / hydrate / keyed-diff algorithm, parameterized over a
   DOM BACKEND. The browser instantiates it with js_of_ocaml; tests instantiate it
   with an in-memory fake — so the subtlest code (keyed reconciliation, hydration
   adoption + recovery) is unit-testable in milliseconds, and the algorithm itself is
   platform-agnostic. *)

open Reactive
open Markup
open Props

module type BACKEND = sig
  type node
  val create_text : string -> node
  val create_element : string -> node
  (* an element in the SVG namespace ([<svg>] and everything drawn inside it): a DOM element made by the
     plain [create_element] would be an unknown HTML element that draws nothing *)
  val create_svg_element : string -> node
  (* do [node]'s children belong to the SVG namespace? (an SVG element other than [<foreignObject>],
     whose children are HTML again) — where a re-render that starts at an existing node learns it *)
  val svg_parent : node -> bool
  val get_text : node -> string
  val set_text : node -> string -> unit
  val get_attr : node -> string -> string option
  val set_attr : node -> string -> string -> unit
  val remove_attr : node -> string -> unit
  val set_prop : node -> string -> string -> unit   (* value/checked as live property *)
  val get_prop : node -> string -> string
  val append : node -> node -> unit                 (* parent child *)
  (* insert [child] before [ref] under [parent]; [ref = None] appends. The DOM insertBefore — the
     minimal-move primitive keyed reconciliation needs to reorder without re-appending every node. *)
  val insert_before : node -> node -> node option -> unit
  val remove : node -> node -> unit                 (* parent child *)
  val replace : node -> node -> node -> unit        (* parent new old *)
  val parent : node -> node option
  val listen : node -> string -> (unit -> unit) ref -> unit  (* attach a handler over the ref *)
  val child : node -> int -> node option            (* nth child (hydration) *)
  val first_child : node -> node option
  (* hydration validation: the kind of an adopted SSR node, so hydrate can detect SSR/CSR drift
     instead of blindly adopting the wrong node. [node_tag] is the element's tag name LOWERCASED
     ([Some "div"]), or [None] for a non-element (text/comment); [is_text] is true for a text node. *)
  val node_tag : node -> string option
  val is_text : node -> bool
end

(* Longest-increasing-subsequence mask for keyed reconciliation (the Vue3/Inferno trick). Given
   [old_idx], where [old_idx.(i)] is the previous position of the i-th new child (or [-1] for a
   freshly-created child that has no previous position), return a boolean array marking the indices
   that form a longest increasing run of the kept items' old positions. Those nodes are already in
   the correct relative order and can stay put; every other node is moved into place. O(n log n).
   [-1] entries are never part of the sequence (new nodes always need inserting). *)
let lis_mask (old_idx : int array) : bool array =
  let n = Array.length old_idx in
  let mask = Array.make n false in
  (* [tails.(len)] = index (into old_idx) of the smallest tail of an increasing subseq of length
     len+1; [prev] = predecessor links to reconstruct the chain. *)
  let tails = Array.make n 0 in
  let prev = Array.make n (-1) in
  let len = ref 0 in
  for i = 0 to n - 1 do
    if old_idx.(i) >= 0 then begin
      (* binary search for the first tail whose value >= old_idx.(i) (strictly-increasing LIS) *)
      let lo = ref 0 and hi = ref !len in
      while !lo < !hi do
        let mid = (!lo + !hi) / 2 in
        if old_idx.(tails.(mid)) < old_idx.(i) then lo := mid + 1 else hi := mid
      done;
      let pos = !lo in
      if pos > 0 then prev.(i) <- tails.(pos - 1);
      tails.(pos) <- i;
      if pos = !len then incr len
    end
  done;
  (* walk back from the last tail of the longest chain *)
  if !len > 0 then begin
    let k = ref tails.(!len - 1) in
    while !k >= 0 do mask.(!k) <- true; k := prev.(!k) done
  end;
  mask

module Make (B : BACKEND) = struct
  type melem = { tag : string; key : string option; node : B.node;
                 mutable attrs : attr list; mutable children : mounted list;
                 handlers : (string, (unit -> unit) ref) Hashtbl.t }
  and mcomp = { mcid : string; mckey : string option; mutable msub : mounted;
                meff : reaction; cleanups : (unit -> unit) list ref;
                mfeed : (Obj.t -> unit) option   (* the props cell's setter, if [make] has props *) }
  and mounted = MText of B.node | MElem of melem | MComp of mcomp

  let rec mnode = function MText n -> n | MElem e -> e.node | MComp mc -> mnode mc.msub
  let ensure_handler handlers node ev f =
    match Hashtbl.find_opt handlers ev with
    | Some r -> r := f
    | None -> let r = ref f in Hashtbl.replace handlers ev r; B.listen node ev r
  let put_attr node handlers = function
    | Attr ("value", v) -> B.set_prop node "value" v
    | Attr ("checked", v) -> B.set_prop node "checked" v
    | Attr (k, v) -> B.set_attr node k v
    | Handler (ev, f) -> ensure_handler handlers node ev f
  let key_of_m = function MElem e -> e.key | MComp mc -> mc.mckey | _ -> None
  let key_of_v = function Elem { key; _ } -> key | Comp (_, { ckey; _ }) -> ckey | _ -> None
  let has_key v = key_of_v v <> None

  (* the namespace new elements are created in: inside an [<svg>] everything is SVG until a
     [<foreignObject>]. Creation is synchronous and depth-first (a component's first render included),
     so a dynamic flag carries it down; wherever creation starts from an EXISTING node — a component
     re-rendering, a replaced child, hydration recovery — the flag is re-read from that DOM parent. *)
  let in_svg = ref false
  let under parent f =
    let saved = !in_svg in
    in_svg := B.svg_parent parent;
    Fun.protect ~finally:(fun () -> in_svg := saved) f

  let rec create = function
    | Text s -> MText (B.create_text s)
    | Comp (_, c) -> mount_comp c
    | Fragment _ -> MText (B.create_text "")
    (* [Raw] is the SERVER-only escape hatch (to_html emits it verbatim). The client backend has no
       markup-injection op by design (XSS posture), so a Raw created client-side degrades to an INERT
       text node showing the markup source — visible and debuggable, never executed. *)
    | Raw (_, s) -> MText (B.create_text s)
    | Elem { tag; key; attrs; children; _ } ->
      let svg = !in_svg || tag = "svg" in
      let node = if svg then B.create_svg_element tag else B.create_element tag in
      let handlers = Hashtbl.create 4 in
      List.iter (put_attr node handlers) attrs;
      let saved = !in_svg in
      in_svg := svg && tag <> "foreignObject";
      let children =
        Fun.protect ~finally:(fun () -> in_svg := saved) (fun () ->
            List.map (fun ch -> let m = create ch in B.append node (mnode m); m) (flatten children))
      in
      MElem { tag; key; node; attrs; children; handlers }

  and instantiate ~first (c : comp) =
    let cleanups = ref [] in
    let current_cleanups = (rt ()).current_cleanups in
    let saved = !current_cleanups in
    current_cleanups := cleanups;
    (* the slot {!props} fills with this instance's props-cell setter (a [make] without props leaves
       it empty); same cid ⇒ same [make] ⇒ same props type, which is what makes the setter sound *)
    let slot = ref None in
    let saved_slot = !feed_slot in
    feed_slot := Some slot;
    let render = Fun.protect ~finally:(fun () -> feed_slot := saved_slot) c.setup in
    let sub = ref (`R (render, None)) in
    (* the enclosing mcomp, once built — the re-render effect must write the fresh mounted BACK into
       it (not only into [sub]): [mnode]/[unmount]/keyed moves all read [mcomp.msub], and a re-render
       whose root changes shape REPLACES the node, so a stale [msub] would point at detached DOM *)
    let mc_ref = ref None in
    let eff =
      mk_reaction (fun () -> match !sub with `R (render, m) ->
          let v = render () in
          let update nm =
            sub := `R (render, Some nm);
            match !mc_ref with Some mc -> mc.msub <- nm | None -> ()
          in
          (match m with
           | None -> update (first v)
           | Some old -> (match B.parent (mnode old) with
               | Some p -> update (under p (fun () -> reconcile ~parent:p old v))
               | None -> ())))
    in
    run_effect eff;
    current_cleanups := saved;
    let m = (match !sub with `R (_, Some m) -> m | _ -> failwith "comp produced nothing") in
    let mc = { mcid = c.cid; mckey = c.ckey; msub = m; meff = eff; cleanups; mfeed = !slot } in
    mc_ref := Some mc;
    MComp mc
  and mount_comp c = instantiate ~first:create c

  (* the adopted SSR node [dom] doesn't match what this vnode expects (SSR/CSR drift): build the
     node fresh and swap it in over the wrong one, so a [<div>] vnode never silently adopts a
     [<span>] and patches the wrong node. *)
  and hydrate_recover dom vnode =
    let m = match B.parent dom with Some p -> under p (fun () -> create vnode) | None -> create vnode in
    (match B.parent dom with Some p -> B.replace p (mnode m) dom | None -> ());
    m

  and hydrate dom = function
    | Text _ as v ->
      (* the adoptee must be a text node; a drifted element here would be patched as text *)
      if B.is_text dom then MText dom else hydrate_recover dom v
    | Comp (_, c) -> instantiate ~first:(fun v -> hydrate dom v) c
    | Fragment _ -> MText dom
    (* Raw was SSR-emitted verbatim — adopt whatever node it produced as-is (opaque, never patched) *)
    | Raw _ -> MText dom
    | (Elem { tag; key; attrs; children; _ }) as v ->
      (* tag must match; otherwise adopt-in-place would corrupt the tree on the first patch *)
      if B.node_tag dom <> Some (String.lowercase_ascii tag) then hydrate_recover dom v
      else begin
        let handlers = Hashtbl.create 4 in
        List.iter (function Handler (ev, f) -> ensure_handler handlers dom ev f | Attr _ -> ()) attrs;
        let children = List.mapi (fun i ch ->
          match B.child dom i with
          | Some d -> hydrate d ch
          | None -> let m = under dom (fun () -> create ch) in B.append dom (mnode m); m) (flatten children) in
        MElem { tag; key; node = dom; attrs; children; handlers }
      end

  and unmount = function
    | MComp mc -> List.iter (fun f -> f ()) !(mc.cleanups); dispose mc.meff; unmount mc.msub
    | MElem e -> List.iter unmount e.children
    | MText _ -> ()

  and patch_attrs e new_attrs =
    List.iter (function
      | Attr ("value", v) -> if B.get_prop e.node "value" <> v then B.set_prop e.node "value" v
      | Attr ("checked", v) -> B.set_prop e.node "checked" v
      | Attr (k, v) -> if B.get_attr e.node k <> Some v then B.set_attr e.node k v
      | Handler (ev, f) -> ensure_handler e.handlers e.node ev f) new_attrs;
    List.iter (function
      | Attr (k, _) when not (List.exists (function Attr (k2, _) -> k2 = k | _ -> false) new_attrs) ->
        (* [checked]/[value] are live DOM PROPERTIES, not plain attributes: removeAttribute never clears
           them, so a controlled checkbox toggled off (or an input cleared) via re-render would keep its old
           state. Set the property empty instead — [x.checked = ("" <> "")] = false, [x.value = ""]. *)
        if k = "checked" || k = "value" then B.set_prop e.node k "" else B.remove_attr e.node k
      | _ -> ()) e.attrs

  and reconcile ~parent m vnode : mounted =
    match m, vnode with
    | MText t, Text s -> (if B.get_text t <> s then B.set_text t s); m
    | MElem e, Elem { tag; attrs; children; _ } when e.tag = tag ->
      patch_attrs e attrs; e.attrs <- attrs;
      e.children <- reconcile_children ~parent:e.node e.children (flatten children); m
    | MComp mc, Comp (_, c) when mc.mcid = c.cid && mc.mckey = c.ckey ->
      (* kept: no second setup — but the parent re-described it, so feed it the new props *)
      (match mc.mfeed with
       | Some deliver ->
         let saved = !feeding in
         feeding := Some deliver;
         Fun.protect ~finally:(fun () -> feeding := saved) (fun () -> let (_ : unit -> vnode) = c.setup () in ())
       | None -> ());
      m
    | _ -> unmount m; let m' = under parent (fun () -> create vnode) in B.replace parent (mnode m') (mnode m); m'

  and reconcile_children ~parent olds news =
    under parent (fun () -> if List.exists has_key news then keyed ~parent olds news else positional ~parent olds news)
  and positional ~parent olds news = match olds, news with
    | o :: os, n :: ns -> let m = reconcile ~parent o n in m :: positional ~parent os ns
    | [], n :: ns -> let m = create n in B.append parent (mnode m); m :: positional ~parent [] ns
    | o :: os, [] -> unmount o; B.remove parent (mnode o); positional ~parent os []
    | [], [] -> []
  and keyed ~parent olds news =
    (* every child gets an identity: its own key, or — for an unkeyed sibling of keyed ones (a static
       sidebar beside a keyed panel) — its ordinal among the UNKEYED children, so it matches its old self
       positionally (React's implicit index key). A user key can't collide: the implicit one starts with
       a NUL. Without this an unkeyed child was re-created on every parent render and its old copy never
       removed — the DOM grew a duplicate per render. *)
    let identities key_of l =
      let u = ref 0 in
      List.map (fun x -> match key_of x with Some k -> k | None -> let i = !u in incr u; "\000" ^ string_of_int i) l
    in
    (* index olds by identity -> (mounted, old position) *)
    let map = Hashtbl.create 16 in
    List.iteri (fun i (k, m) -> Hashtbl.replace map k (m, i)) (List.combine (identities key_of_m olds) olds);
    let used = Hashtbl.create 16 in
    let ids = Array.of_list (identities key_of_v news) in
    let news = Array.of_list news in
    let n = Array.length news in
    let result = Array.make n (MText (B.create_text "")) in
    let old_idx = Array.make n (-1) in     (* previous position of each new child, -1 if fresh *)
    Array.iteri (fun i vn ->
        let k = ids.(i) in
        match Hashtbl.find_opt map k with
        | Some (m, oi) when not (Hashtbl.mem used k) ->
          Hashtbl.replace used k ();
          result.(i) <- reconcile ~parent m vn;
          old_idx.(i) <- oi
        | _ -> result.(i) <- create vn (* fresh: old_idx stays -1 *)) news;
    (* remove the olds that no longer appear *)
    List.iter2 (fun k m -> if not (Hashtbl.mem used k) then begin unmount m; B.remove parent (mnode m) end)
      (identities key_of_m olds) olds;
    (* place into final order with MINIMAL moves: nodes whose old positions already form an
       increasing run (the LIS) are in correct relative order and stay put; everything else —
       fresh nodes and out-of-order kept nodes — is inserted before its right neighbour. Right to
       left so the reference node [result.(i+1)] is already in its final position. *)
    let stay = lis_mask old_idx in
    for i = n - 1 downto 0 do
      if not (i >= 0 && old_idx.(i) >= 0 && stay.(i)) then begin
        let ref_node = if i + 1 < n then Some (mnode result.(i + 1)) else None in
        B.insert_before parent (mnode result.(i)) ref_node
      end
    done;
    Array.to_list result

  (* hydrate or render under [container]: first run adopts the SSR root, later runs diff.
     Returns a disposer that stops the root render effect (so it never re-runs on a later
     signal write) AND unmounts the whole tree — running every component's cleanups + the
     nested effect disposals. Idempotent. [mount_root] is this with the handle dropped, so
     its public type is unchanged; an embedder that owns a sub-tree's lifetime calls
     [mount_root_disposable] and disposes on teardown. *)
  let mount_root_disposable container (render : unit -> vnode) =
    let mounted = ref None in
    let eff = mk_reaction (fun () ->
        let vnode = render () in
        match !mounted with
        | None -> (match B.first_child container with
            | Some first -> mounted := Some (hydrate first vnode)
            | None -> let m = create vnode in B.append container (mnode m); mounted := Some m)
        | Some m -> mounted := Some (reconcile ~parent:container m vnode)) in
    run_effect eff;
    fun () ->
      dispose eff;
      (match !mounted with Some m -> unmount m | None -> ());
      mounted := None
  let mount_root container render = ignore (mount_root_disposable container render : unit -> unit)
end

module%fixture Fake = struct
  (* [tag = None] models a text node, [Some t] an element — so the fake backend can answer the
     hydration-validation queries ([node_tag]/[is_text]) the way the real DOM does. *)
  type node = { mutable text : string; mutable attrs : (string * string) list;
                mutable kids : node list; mutable par : node option; tag : string option; svg : bool;
                mutable moves : int }
  let mk () = { text = ""; attrs = []; kids = []; par = None; tag = None; svg = false; moves = 0 }
  let create_text s = let n = mk () in n.text <- s; n
  let create_element t = { (mk ()) with tag = Some t }
  let create_svg_element t = { (mk ()) with tag = Some t; svg = true }
  let svg_parent n = n.svg && n.tag <> Some "foreignObject"
  let get_text n = n.text
  let set_text n s = n.text <- s
  let get_attr n k = List.assoc_opt k n.attrs
  let set_attr n k v = n.attrs <- (k, v) :: List.remove_assoc k n.attrs
  let remove_attr n k = n.attrs <- List.remove_assoc k n.attrs
  let set_prop n k v = set_attr n k v
  let get_prop n k = Option.value ~default:"" (get_attr n k)
  let detach c = match c.par with Some p -> p.kids <- List.filter (fun x -> x != c) p.kids; c.par <- None | None -> ()
  (* test instrumentation: count true MOVES (repositioning a node already under [p]) separately
     from fresh inserts, so a test can assert keyed reconciliation moves only displaced rows.
     [already_under p c] uses physical node equality — NOT [c.par == Some p], which would compare
     freshly-boxed options and never match. *)
  let already_under p c = match c.par with Some par -> par == p | None -> false
  let append p c = (if already_under p c then p.moves <- p.moves + 1); detach c; p.kids <- p.kids @ [ c ]; c.par <- Some p
  let insert_before p c r =
    if already_under p c then p.moves <- p.moves + 1;
    detach c;
    (match r with
     | None -> p.kids <- p.kids @ [ c ]
     | Some r ->
       p.kids <- List.concat_map (fun x -> if x == r then [ c; r ] else [ x ]) p.kids);
    c.par <- Some p
  let remove _ c = detach c
  let replace p nw od = detach nw;
    p.kids <- List.concat_map (fun x -> if x == od then [ nw ] else [ x ]) p.kids;
    nw.par <- Some p; od.par <- None
  let parent n = n.par
  let listen _ _ _ = ()
  let child n i = List.nth_opt n.kids i
  let first_child n = match n.kids with x :: _ -> Some x | [] -> None
  let node_tag n = Option.map String.lowercase_ascii n.tag
  let is_text n = n.tag = None
end

module%fixture D = Make (Fake)

let%fixture texts ul = String.concat "," (List.map (fun li -> match li.Fake.kids with t :: _ -> t.Fake.text | [] -> "") ul.Fake.kids)

let%test_unit "keyed initial" =
  let model = signal [ 1; 2; 3 ] in
  let render () = h "ul" [] (each (get model) (fun i -> h ~key:(string_of_int i) "li" [] [ text (string_of_int i) ])) in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  let ul () = List.hd root.Fake.kids in
  Hunt_unit.check_eq "keyed initial" ~expected:"1,2,3" ~got:(texts (ul ()))

let%test "svg: everything inside <svg> is created in the SVG namespace, HTML again inside <foreignObject>" =
  let root = Fake.create_element "" in
  let render () =
    h "div" []
      [ h "svg" [ attr "viewBox" "0 0 10 10" ]
          [ h "g" [] [ h "rect" [ attr "width" "4" ] [] ];
            h "foreignObject" [] [ h "p" [] [ text "label" ] ] ];
        h "p" [] [ text "after" ] ]
  in
  let _ = D.mount_root root render in
  let div = List.hd root.Fake.kids in
  match div.Fake.kids with
  | [ svg; after ] -> (
    match svg.Fake.kids with
    | [ g; fo ] ->
      svg.Fake.svg && g.Fake.svg && (List.hd g.Fake.kids).Fake.svg && fo.Fake.svg
      && (not (List.hd fo.Fake.kids).Fake.svg) && (not div.Fake.svg) && not after.Fake.svg
    | _ -> false)
  | _ -> false

let%test "svg: a bar added by a re-render — inside a component — is still SVG" =
  let bars = signal [ 1 ] in
  let bar_comp n = comp ~cid:"bar" ~key:(string_of_int n) (fun () () -> h "rect" [ attr "height" (string_of_int n) ] []) in
  let chart = comp ~cid:"chart" (fun () () -> h "svg" [] (List.map bar_comp (get bars))) in
  let root = Fake.create_element "" in
  let _ = D.mount_root root (fun () -> h "div" [] [ chart ]) in
  flush_sync (fun () -> set bars [ 1; 2; 3 ]);
  let svg = List.hd (List.hd root.Fake.kids).Fake.kids in
  List.length svg.Fake.kids = 3 && List.for_all (fun (r : Fake.node) -> r.Fake.svg && r.Fake.tag = Some "rect") svg.Fake.kids

let%test_unit "keyed reorder" =
  let model = signal [ 1; 2; 3 ] in
  let render () = h "ul" [] (each (get model) (fun i -> h ~key:(string_of_int i) "li" [] [ text (string_of_int i) ])) in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  set model [ 3; 1; 2 ];
  Hunt_unit.check_eq "keyed reorder" ~expected:"3,1,2" ~got:(texts (List.hd root.Fake.kids))

let%test_unit "keyed remove" =
  let model = signal [ 1; 2; 3 ] in
  let render () = h "ul" [] (each (get model) (fun i -> h ~key:(string_of_int i) "li" [] [ text (string_of_int i) ])) in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  set model [ 3; 1; 2 ]; set model [ 3; 2 ];
  Hunt_unit.check_eq "keyed remove" ~expected:"3,2" ~got:(texts (List.hd root.Fake.kids))

let%test_unit "keyed add" =
  let model = signal [ 1; 2; 3 ] in
  let render () = h "ul" [] (each (get model) (fun i -> h ~key:(string_of_int i) "li" [] [ text (string_of_int i) ])) in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  set model [ 3; 1; 2 ]; set model [ 3; 2 ]; set model [ 3; 2; 4 ];
  Hunt_unit.check_eq "keyed add" ~expected:"3,2,4" ~got:(texts (List.hd root.Fake.kids))

let%test "no orphans after diff" =
  let model = signal [ 1; 2; 3 ] in
  let render () = h "ul" [] (each (get model) (fun i -> h ~key:(string_of_int i) "li" [] [ text (string_of_int i) ])) in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  set model [ 3; 1; 2 ]; set model [ 3; 2 ]; set model [ 3; 2; 4 ];
  List.length (List.hd root.Fake.kids).Fake.kids = 3

(* an UNKEYED sibling of a keyed child (a sidebar beside a keyed room panel) keeps its one mounted
   self across parent re-renders — it used to be re-created each render with the old copy left in
   the DOM, growing a duplicate per render — and its setup runs once *)
let%test "an unkeyed sibling of a keyed child is patched in place, never duplicated" =
  let room = signal "a" and tick = signal 0 in
  let setups = ref 0 in
  let side = comp ~cid:"side" (fun () -> incr setups; fun () -> h "nav" [] [ text "side" ]) in
  let render () =
    ignore (get tick);
    let r = get room in
    h "div" [] [ side; h "p" [] [ text "static" ]; h ~key:r "section" [] [ text r ] ]
  in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  set tick 1; set tick 2; set room "b"; set tick 3;
  let div = List.hd root.Fake.kids in
  List.length div.Fake.kids = 3 && !setups = 1
  && List.map (fun k -> k.Fake.tag) div.Fake.kids = [ Some "nav"; Some "p"; Some "section" ]
  && texts div = "side,static,b"

(* the STALE-msub regression: a component's re-render can REPLACE its root node (a Text -> Elem
   shape change goes through reconcile's swap arm); the enclosing mcomp.msub must track that, because
   the PARENT later locates the comp by [mnode] (= msub). Pre-fix, msub kept the ORIGINAL node, so
   replacing the comp after a shape-swap targeted detached DOM and corrupted the parent's children. *)
let%test "a comp whose root changed shape is still replaceable by its parent (msub tracks re-renders)" =
  let flip = signal false in
  let show = signal true in
  let inner = comp ~cid:"shape" (fun () -> fun () -> if get flip then h "span" [] [ text "b" ] else text "a") in
  let render () = h "div" [] [ (if get show then inner else text "z") ] in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  set flip true (* the comp's own effect swaps its root Text -> Elem (span) *);
  set show false (* the parent replaces the comp — must target the CURRENT node, not the stale one *);
  let div = List.hd root.Fake.kids in
  match div.Fake.kids with [ only ] -> only.Fake.tag = None && only.Fake.text = "z" | _ -> false

(* a keyed list renderer + a model signal, with a helper that re-renders and reports how many
   already-attached nodes were repositioned. Pre-fix [keyed] re-appended EVERY child on any update
   (N moves to shuffle one row); now only displaced nodes move. *)
let%fixture keyed_move_count initial next =
  let model = signal initial in
  let render () = h "ul" [] (each (get model) (fun i -> h ~key:(string_of_int i) "li" [] [ text (string_of_int i) ])) in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  let list = List.hd root.Fake.kids in
  let before = list.Fake.moves in
  set model next;                         (* native: synchronous reconcile *)
  (list.Fake.moves - before, texts list)

(* rotate one element to the front of 3: only that element moves (the other two are the LIS). *)
let%test "keyed reorder [1;2;3]->[3;1;2] performs exactly 1 move" =
  let (moves, order) = keyed_move_count [ 1; 2; 3 ] [ 3; 1; 2 ] in
  moves = 1 && order = "3,1,2"

(* move one element out of a run of 5: displacement is 1, not 5. *)
let%test "keyed reorder [1;2;3;4;5]->[1;2;5;3;4] performs exactly 1 move" =
  let (moves, order) = keyed_move_count [ 1; 2; 3; 4; 5 ] [ 1; 2; 5; 3; 4 ] in
  moves = 1 && order = "1,2,5,3,4"

(* re-rendering the SAME order must move nothing (no append-storm on a no-op update). *)
let%test "keyed same order performs 0 moves" =
  let (moves, order) = keyed_move_count [ 1; 2; 3; 4 ] [ 1; 2; 3; 4 ] in
  moves = 0 && order = "1,2,3,4"

(* a full reversal of 4 has an LIS of length 1, so the minimal move count is n-1 = 3 — and the
   result is still correct. (This is the worst case; it must not exceed n-1.) *)
let%test "keyed reversal [1;2;3;4]->[4;3;2;1] performs n-1 moves, correctly" =
  let (moves, order) = keyed_move_count [ 1; 2; 3; 4 ] [ 4; 3; 2; 1 ] in
  moves = 3 && order = "4,3,2,1"

(* a swap of the two ends keeps the middle in place: [1;2;3;4;5]->[5;2;3;4;1]. The LIS is the
   middle run 2,3,4, so only the two ends move (2 moves), not 5. *)
let%test "keyed end-swap moves only the two ends" =
  let (moves, order) = keyed_move_count [ 1; 2; 3; 4; 5 ] [ 5; 2; 3; 4; 1 ] in
  moves = 2 && order = "5,2,3,4,1"

(* a FRESH node inserted in the middle is placed correctly (insert_before with a ref node), and
   the surrounding kept nodes don't move — the original code only ever appended, so mid-insert is
   the path most prone to mis-positioning. *)
let%test "keyed mid-insert positions the new node without moving the kept ones" =
  let (moves, order) = keyed_move_count [ 1; 2; 3 ] [ 1; 9; 2; 3 ] in
  moves = 0 && order = "1,9,2,3"

(* combined: prepend a new node AND rotate — [1;2;3]->[3;0;1;2]: 0 is fresh, 3 moves to front,
   1 and 2 stay (the LIS). Order correct, only the rotated node counts as a move. *)
let%test "keyed insert + reorder together" =
  let (moves, order) = keyed_move_count [ 1; 2; 3 ] [ 3; 0; 1; 2 ] in
  moves = 1 && order = "3,0,1,2"

let%test_unit "text patched in place" =
  let t_ = signal "a" in
  let render2 () = h "p" [ attr "data-x" (get t_) ] [ text (get t_) ] in
  let r2 = Fake.create_element "" in
  let _ = D.mount_root r2 render2 in
  set t_ "b";
  let ptext () = match (List.hd r2.Fake.kids).Fake.kids with x :: _ -> x.Fake.text | [] -> "" in
  Hunt_unit.check_eq "text patched in place" ~expected:"b" ~got:(ptext ())

let%test_unit "attr patched in place" =
  let t_ = signal "a" in
  let render2 () = h "p" [ attr "data-x" (get t_) ] [ text (get t_) ] in
  let r2 = Fake.create_element "" in
  let _ = D.mount_root r2 render2 in
  set t_ "b";
  Hunt_unit.check_eq "attr patched in place"
    ~expected:"b" ~got:(Option.value ~default:"" (List.assoc_opt "data-x" (List.hd r2.Fake.kids).Fake.attrs))

(* on_mount OWNER SCOPE (the leak regression): a [watch] started inside on_mount — the documented
   place to subscribe — must register its disposer on the OWNING component, so it is torn down on
   that component's unmount, not leaked for the page's life. We mount a comp whose on_mount watches
   a shared signal, flush mounts, then unmount the root: the signal's subscriber count must return to
   baseline. Pre-fix, flush_mounts ran the callback under the root cleanups, so the watch's disposer
   landed on the root and the subscription survived the comp's unmount. *)
let%test "on_mount watch is scoped to its component and disposes on unmount" =
  let saved_browser = !is_browser in
  is_browser := true;
  let s = signal 0 in
  let base = List.length (Atomic.get s.subs) in
  let comp_v = comp ~cid:"mounter" (fun () ->
      on_mount (fun () -> ignore (watch (fun () -> ignore (get s)) : unit -> unit));
      fun () -> text "x") in
  let root = Fake.create_element "" in
  let dispose_root = D.mount_root_disposable root (fun () -> comp_v) in
  flush_mounts ();
  let after_mount = List.length (Atomic.get s.subs) in
  dispose_root ();
  let after_unmount = List.length (Atomic.get s.subs) in
  is_browser := saved_browser;
  after_mount = base + 1 && after_unmount = base

(* …and no accumulation across many mount/unmount cycles (the unbounded-over-row-churn shape): each
   cycle's watch must come and go, so the subscriber count is flat, not climbing by one per cycle. *)
let%test "on_mount watch does not accumulate across N mount/unmount cycles" =
  let saved_browser = !is_browser in
  is_browser := true;
  let s = signal 0 in
  let base = List.length (Atomic.get s.subs) in
  let cycle () =
    let comp_v = comp ~cid:"mounter" (fun () ->
        on_mount (fun () -> ignore (watch (fun () -> ignore (get s)) : unit -> unit));
        fun () -> text "x") in
    let root = Fake.create_element "" in
    let dispose_root = D.mount_root_disposable root (fun () -> comp_v) in
    flush_mounts ();
    dispose_root ()
  in
  for _ = 1 to 50 do cycle () done;
  is_browser := saved_browser;
  List.length (Atomic.get s.subs) = base

(* a component that mounts through a RE-RENDER after boot (signed in → the room view replaces the join
   form) gets its on_mount in that same flush — pre-fix it sat in the queue until the next navigation,
   so a mount-time heartbeat/subscription/focus silently never happened. *)
let%test "after boot, a component mounted by a re-render runs its on_mount in that flush" =
  let saved_browser = !is_browser in
  is_browser := true;
  let shown = signal false and ran = ref 0 in
  let child = comp ~cid:"late" (fun () -> on_mount (fun () -> incr ran); fun () -> text "in") in
  let root = Fake.create_element "" in
  let dispose_root = D.mount_root_disposable root (fun () -> if get shown then child else text "out") in
  flush_mounts ();                                (* the boot *)
  let before = !ran in
  flush_sync (fun () -> set shown true);          (* a later re-render mounts the child *)
  let after = !ran in
  dispose_root ();
  is_browser := saved_browser;
  before = 0 && after = 1

(* K writes in ONE batch (= one handler turn) re-render a subscribing component exactly ONCE,
   not K times. We count renders via the reconcile render thunk over the Fake backend. *)
let%test "K writes in one batch render the subscriber once" =
  let n = signal 0 in
  let renders = ref 0 in
  let render () = incr renders; h "p" [] [ text (string_of_int (get n)) ] in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  let after_mount = !renders in
  flush_sync (fun () -> for i = 1 to 20 do set n i done);
  let one_batch = !renders - after_mount in
  one_batch = 1 && (match (List.hd root.Fake.kids).Fake.kids with t :: _ -> t.Fake.text = "20" | [] -> false)

(* diamond de-dup: two signals both feed one component; setting BOTH in a batch re-renders the
   component ONCE (the shared reaction is marked once, not once per path). *)
let%test "diamond: two signals into one component, both set in a batch, render once" =
  let a = signal 0 and b = signal 0 in
  let renders = ref 0 in
  let render () = incr renders; h "p" [] [ text (string_of_int (get a + get b)) ] in
  let root = Fake.create_element "" in
  let _ = D.mount_root root render in
  let after_mount = !renders in
  flush_sync (fun () -> set a 1; set b 1);
  !renders - after_mount = 1
  && (match (List.hd root.Fake.kids).Fake.kids with t :: _ -> t.Fake.text = "2" | [] -> false)

(* helper: a Fake DOM element with the given tag, parented under a fresh container, as if SSR
   emitted it — the adoptee hydrate will be handed *)
let%fixture drifted_container child = let c = Fake.create_element "root" in Fake.append c child; c

(* a <div> vnode hydrating against an SSR <span> must NOT adopt the span and then patch the wrong
   node — it creates the div fresh and swaps it in. Pre-fix, hydrate adopted childNodes[i] with no
   tag check, so the live node would be a <span> wearing div attributes. *)
let%test "hydrate recovers from element tag drift (div vnode vs span dom)" =
  let container = drifted_container (Fake.create_element "span") in
  let _ = D.mount_root container (fun () -> h "div" [ attr "id" "x" ] [ text "hi" ]) in
  (match container.Fake.kids with
   | [ only ] -> only.Fake.tag = Some "div" && List.assoc_opt "id" only.Fake.attrs = Some "x"
   | _ -> false)

(* a text vnode hydrating against an SSR element must recover to a real text node (not adopt the
   element and call set_text on it). *)
let%test "hydrate recovers from text-vs-element drift" =
  let container = drifted_container (Fake.create_element "p") in
  let _ = D.mount_root container (fun () -> text "plain") in
  (match container.Fake.kids with
   | [ only ] -> Fake.is_text only && only.Fake.text = "plain"
   | _ -> false)

(* an element vnode hydrating against an SSR text node likewise recovers to a real element. *)
let%test "hydrate recovers from element-vs-text drift" =
  let container = drifted_container (Fake.create_text "stray") in
  let _ = D.mount_root container (fun () -> h "section" [] [ text "ok" ]) in
  (match container.Fake.kids with
   | [ only ] -> only.Fake.tag = Some "section"
   | _ -> false)

(* a correct outer shell with a DRIFTED nested child: the parent is adopted in place, only the
   wrong child is recovered locally — drift recovery is surgical, not a whole-subtree teardown. *)
let%test "hydrate recovers a drifted nested child while keeping the matching parent" =
  let inner_wrong = Fake.create_element "b" in
  let outer = Fake.create_element "ul" in
  Fake.append outer inner_wrong;
  let container = drifted_container outer in
  let adopted_outer = List.hd container.Fake.kids in
  let _ = D.mount_root container (fun () -> h "ul" [] [ h "li" [] [ text "1" ] ]) in
  let outer' = List.hd container.Fake.kids in
  (* same parent node object adopted (identity preserved), but its child is now an <li>, not <b> *)
  outer' == adopted_outer && outer'.Fake.tag = Some "ul"
  && (match outer'.Fake.kids with [ li ] -> li.Fake.tag = Some "li" | _ -> false)

(* a MATCHING shell still adopts in place (no needless re-create): the same node object is reused,
   its text patched — the drift guard must not regress the happy path. *)
let%test "hydrate still adopts a matching node in place" =
  let p = Fake.create_element "p" in
  Fake.append p (Fake.create_text "old");
  let container = drifted_container p in
  let adopted = List.hd container.Fake.kids in
  let _ = D.mount_root container (fun () -> h "p" [] [ text "old" ]) in
  let p' = List.hd container.Fake.kids in
  p' == adopted && p'.Fake.tag = Some "p"
