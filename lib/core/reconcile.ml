(* From one markup to the next, on a page that is known only through [BACKEND]. A browser has the real one, and the tests one of records. *)

open Reactive
open Markup
open Props
module Table = Fur_platform.Table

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
  (* insert [child] before [ref] under [parent]; [ref = None] appends. The DOM insertBefore — the
     minimal-move primitive keyed reconciliation needs to reorder without re-appending every node. *)
  val insert_before : node -> node -> node option -> unit
  val remove : node -> node -> unit                 (* parent child *)
  val parent : node -> node option
  val listen : node -> string -> (unit -> unit) ref -> unit  (* attach a handler over the ref *)
  val first_child : node -> node option
  val next : node -> node option                    (* the sibling behind it *)
  (* hydration validation: the kind of an adopted SSR node, so hydrate can detect SSR/CSR drift
     instead of blindly adopting the wrong node. [node_tag] is the element's tag name LOWERCASED
     ([Some "div"]), or [None] for a non-element (text/comment); [is_text] is true for a text node. *)
  val node_tag : node -> string option
  val is_text : node -> bool
end

(* [old_idx.(i)] is where the i-th child was, or -1 for a new one. True for those that are in order already, as many as possible: they stay, and only the others
   have to be moved. O(n log n). *)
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
                 mutable handlers : (string * (unit -> unit) ref) list }
  and mcomp = { mcid : string; mckey : string option; mutable msub : mounted;
                meff : reaction; cleanups : (unit -> unit) list ref;
                mfeed : (Obj.t -> unit) option   (* the props cell's setter, if [make] has props *) }
  (* What a component gives without an element around it is a list, and never an empty one: with nothing to show it has an empty text, which keeps its place. *)
  and mfrag = { mutable items : mounted list }
  and mounted = MText of B.node | MElem of melem | MComp of mcomp | MFrag of mfrag

  let rec first = function MText n -> n | MElem e -> e.node | MComp mc -> first mc.msub | MFrag f -> first (List.hd f.items)
  let rec last = function MFrag f -> last (List.nth f.items (List.length f.items - 1)) | MComp mc -> last mc.msub | m -> first m
  let rec put parent before = function MFrag f -> List.iter (put parent before) f.items | MComp mc -> put parent before mc.msub | m -> B.insert_before parent (first m) before
  let rec take_out parent = function MFrag f -> List.iter (take_out parent) f.items | MComp mc -> take_out parent mc.msub | m -> B.remove parent (first m)
  let items_of l = match flatten l with [] -> [ Text "" ] | items -> items
  (* an element listens once for each event, and calls what the last render gave *)
  let handled node handlers ev f =
    match List.assoc_opt ev handlers with
    | Some r -> r := f; handlers
    | None -> let r = ref f in B.listen node ev r; (ev, r) :: handlers
  let put_attr node handlers = function
    | Attr (("value" | "checked") as k, v) -> B.set_prop node k v; handlers
    | Attr (k, v) -> B.set_attr node k v; handlers
    | Handler (ev, f) -> handled node handlers ev f
  let key_of_m = function MElem e -> e.key | MComp mc -> mc.mckey | _ -> None
  let key_of_v = function Elem { key; _ } -> key | Comp (_, { ckey; _ }) -> ckey | _ -> None
  let has_key v = key_of_v v <> None

  (* Inside an <svg> elements are SVG's, until a <foreignObject>. Elements are made from the outside to the inside, so this says where we are; whoever begins at a node
     that is there already asks that node. *)
  let in_svg = ref false
  let under parent f =
    Leaving.with_ref in_svg (B.svg_parent parent) f

  let rec create = function
    | Text s -> MText (B.create_text s)
    | Comp (_, c) -> mount_comp c
    | Fragment (_, l) -> MFrag { items = List.map create (items_of l) }
    (* [Raw] is the SERVER-only escape hatch (to_html emits it verbatim). The client backend has no
       markup-injection op by design (XSS posture), so a Raw created client-side degrades to an INERT
       text node showing the markup source — visible and debuggable, never executed. *)
    | Raw (_, s) -> MText (B.create_text s)
    | Elem { tag; key; attrs; children; _ } ->
      let svg = !in_svg || tag = "svg" in
      let node = if svg then B.create_svg_element tag else B.create_element tag in
      let handlers = List.fold_left (put_attr node) [] attrs in
      let children =
        Leaving.with_ref in_svg (svg && tag <> "foreignObject") (fun () ->
            List.map (fun ch -> let m = create ch in put node None m; m) (flatten children))
      in
      MElem { tag; key; node; attrs; children; handlers }

  and instantiate begin_with (c : comp) =
    let cleanups = ref [] in
    let current_cleanups = (rt ()).current_cleanups in
    let saved = !current_cleanups in
    current_cleanups := cleanups;
    (* the slot {!props} fills with this instance's props-cell setter (a [make] without props leaves
       it empty); same cid ⇒ same [make] ⇒ same props type, which is what makes the setter sound *)
    let slot = ref None in
    let render = Leaving.with_ref feed_slot (Some slot) c.setup in
    let sub = ref (`R (render, None)) in
    (* the enclosing mcomp, once built — the re-render effect must write the fresh mounted BACK into
       it (not only into [sub]): [first]/[unmount]/keyed moves all read [mcomp.msub], and a re-render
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
           | None -> update (begin_with v)
           | Some old -> (match B.parent (first old) with
               | Some p -> update (under p (fun () -> reconcile ~parent:p old v))
               | None -> ())))
    in
    run_effect eff;
    current_cleanups := saved;
    let m = (match !sub with `R (_, Some m) -> m | _ -> failwith "comp produced nothing") in
    let mc = { mcid = c.cid; mckey = c.ckey; msub = m; meff = eff; cleanups; mfeed = !slot } in
    mc_ref := Some mc;
    MComp mc
  and mount_comp c = instantiate create c

  (* Takes over what the server has rendered from [at] on, and makes what is not there. A node of another kind than expected is replaced, so nothing is ever patched
     that is not what it seems. [more]: right behind it comes what may be text too. On a page two texts beside each other are one node. *)
  and hydrate ~parent ~more at vnode =
    let made () = let m = under parent (fun () -> create vnode) in put parent at m; m in
    match at, vnode with
    | _, Comp (_, c) -> instantiate (hydrate ~parent ~more at) c
    | _, Fragment (_, l) -> MFrag { items = hydrate_all ~parent ~more at (items_of l) }
    (* Raw was SSR-emitted verbatim — adopt whatever node it produced as-is (opaque, never patched) *)
    | Some dom, Raw _ -> MText dom
    | Some dom, Text s when B.is_text dom && not (more && s = "") ->
      if more then begin
        let all = B.get_text dom and n = String.length s in
        if String.length all > n && String.starts_with ~prefix:s all then begin
          B.set_text dom s;
          B.insert_before parent (B.create_text (String.sub all n (String.length all - n))) (B.next dom)
        end
      end;
      MText dom
    | Some dom, Elem { tag; key; attrs; children; _ } when B.node_tag dom = Some (String.lowercase_ascii tag) ->
      let handlers = List.fold_left (fun handlers -> function Handler (ev, f) -> handled dom handlers ev f | Attr _ -> handlers) [] attrs in
      MElem { tag; key; node = dom; attrs; children = hydrate_all ~parent:dom ~more:false (B.first_child dom) (flatten children); handlers }
    (* the server says nothing of an empty text *)
    | None, _ | _, Text "" -> made ()
    | Some dom, _ -> let m = made () in B.remove parent dom; m

  and hydrate_all ~parent ~more at = function
    | [] -> []
    | v :: rest ->
      let m = hydrate ~parent ~more:(match rest with [] -> more | Elem _ :: _ -> false | _ -> true) at v in
      m :: hydrate_all ~parent ~more (B.next (last m)) rest

  and unmount = function
    | MComp mc -> List.iter (fun f -> f ()) !(mc.cleanups); dispose mc.meff; unmount mc.msub
    | MElem e -> List.iter unmount e.children
    | MFrag f -> List.iter unmount f.items
    | MText _ -> ()

  and patch_attrs e new_attrs =
    List.iter (function
      | Attr ("value", v) -> if B.get_prop e.node "value" <> v then B.set_prop e.node "value" v
      | Attr ("checked", v) -> B.set_prop e.node "checked" v
      | Attr (k, v) -> if B.get_attr e.node k <> Some v then B.set_attr e.node k v
      | Handler (ev, f) -> e.handlers <- handled e.node e.handlers ev f) new_attrs;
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
      e.children <- reconcile_children ~parent:e.node ~behind:None e.children (flatten children); m
    | MFrag f, Fragment (_, l) -> f.items <- reconcile_children ~parent ~behind:(B.next (last m)) f.items (items_of l); m
    | MComp mc, Comp (_, c) when mc.mcid = c.cid && mc.mckey = c.ckey ->
      (* kept: no second setup — but the parent re-described it, so feed it the new props *)
      (match mc.mfeed with
       | Some deliver -> Leaving.with_ref feeding (Some deliver) (fun () -> let (_ : unit -> vnode) = c.setup () in ())
       | None -> ());
      m
    | _ -> unmount m; let m' = under parent (fun () -> create vnode) in put parent (Some (first m)) m'; take_out parent m; m'

  (* [behind] is the node that comes after all of them, if they are not the last ones there *)
  and reconcile_children ~parent ~behind olds news =
    under parent (fun () -> if List.exists has_key news then keyed ~parent ~behind olds news else positional ~parent ~behind olds news)
  and positional ~parent ~behind olds news = match olds, news with
    | o :: os, n :: ns -> let m = reconcile ~parent o n in m :: positional ~parent ~behind os ns
    | [], n :: ns -> let m = create n in put parent behind m; m :: positional ~parent ~behind [] ns
    | o :: os, [] -> unmount o; take_out parent o; positional ~parent ~behind os []
    | [], [] -> []
  and keyed ~parent ~behind olds news =
    (* A child without a key beside some with keys is known by its number among those without. A key of somebody's never begins with a NUL. *)
    let identities key_of l =
      let u = ref 0 in
      List.map (fun x -> match key_of x with Some k -> k | None -> let i = !u in incr u; "\000" ^ string_of_int i) l
    in
    (* index olds by identity -> (mounted, old position) *)
    let map = Table.create () in
    List.iteri (fun i (k, m) -> Table.set map k (m, i)) (List.combine (identities key_of_m olds) olds);
    let used = Table.create () in
    let is_used k = Option.is_some (Table.find used k) in
    let ids = Array.of_list (identities key_of_v news) in
    let news = Array.of_list news in
    let n = Array.length news in
    let result = Array.make n (MText (B.create_text "")) in
    let old_idx = Array.make n (-1) in     (* previous position of each new child, -1 if fresh *)
    Array.iteri (fun i vn ->
        let k = ids.(i) in
        match Table.find map k with
        | Some (m, oi) when not (is_used k) ->
          Table.set used k ();
          result.(i) <- reconcile ~parent m vn;
          old_idx.(i) <- oi
        | _ -> result.(i) <- create vn (* fresh: old_idx stays -1 *)) news;
    (* remove the olds that no longer appear *)
    List.iter2 (fun k m -> if not (is_used k) then begin unmount m; take_out parent m end)
      (identities key_of_m olds) olds;
    (* From right to left, so what each is put before is in its place already. *)
    let stay = lis_mask old_idx in
    for i = n - 1 downto 0 do
      if not (i >= 0 && old_idx.(i) >= 0 && stay.(i)) then begin
        put parent (if i + 1 < n then Some (first result.(i + 1)) else behind) result.(i)
      end
    done;
    Array.to_list result

  (* Takes over what is in [container], or fills it. What it gives ends the render and unmounts everything, once. *)
  let mount_root_disposable container (render : unit -> vnode) =
    let mounted = ref None in
    let eff = mk_reaction (fun () ->
        let vnode = render () in
        match !mounted with
        | None -> mounted := Some (hydrate ~parent:container ~more:false (B.first_child container) vnode)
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
  (* how often a node was moved that was there already, and how often one was put in. [==] on the parent itself: two [Some] of it are never the same *)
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
  let parent n = n.par
  let listen _ _ _ = ()
  let next n =
    let rec behind = function x :: (y :: _ as rest) -> if x == n then Some y else behind rest | _ -> None in
    Option.bind n.par (fun p -> behind p.kids)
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

(* A component whose markup becomes another kind of node has another place on the page, and its parent has to know when it replaces the component later. *)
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

(* what stands on a page, with [|] between its nodes *)
let%fixture rec shown n =
  match n.Fake.tag with None -> n.Fake.text | Some tag -> "<" ^ tag ^ ">" ^ String.concat "|" (List.map shown n.Fake.kids)

let%fixture parts_of items = comp ~cid:"parts" (fun () () -> frag (List.map (function "" -> text "" | s when s.[0] = '-' -> text (String.sub s 1 (String.length s - 1)) | s -> h s [] []) (get items)))

let%test "a component may have several nodes or none, and they stay between what is before and behind it" =
  let items = signal [ "a"; "b" ] in
  let root = Fake.create_element "" in
  let _ = D.mount_root root (fun () -> h "p" [] [ h "i" [] []; parts_of items; h "u" [] [] ]) in
  let after new_ones = set items new_ones; shown root in
  let first = shown root in
  let more = after [ "a"; "b"; "-x"; "s" ] in
  let none = after [] in
  let again = after [ "b" ] in
  [ first; more; none; again ] = [ "<><p><i>|<a>|<b>|<u>"; "<><p><i>|<a>|<b>|x|<s>|<u>"; "<><p><i>||<u>"; "<><p><i>|<b>|<u>" ]

let%test "with keys a component moves with all of its nodes, and goes with all of them" =
  let order = signal [ "1"; "2"; "3" ] in
  let pair k = comp ~cid:"pair" ~key:k (fun () () -> frag [ h "dt" [] [ text k ]; h "dd" [] [] ]) in
  let root = Fake.create_element "" in
  let _ = D.mount_root root (fun () -> h "dl" [] (List.map pair (get order))) in
  let after new_order = set order new_order; shown root in
  let turned = after [ "3"; "1"; "2" ] in
  let fewer = after [ "2" ] in
  [ turned; fewer ] = [ "<><dl><dt>3|<dd>|<dt>1|<dd>|<dt>2|<dd>"; "<><dl><dt>2|<dd>" ]

let%test "what the server has rendered of such a component is taken over, node by node" =
  let hydrated rendered view =
    let root = Fake.create_element "" and p = Fake.create_element "p" in
    Fake.append root p;
    List.iter (Fake.append p) rendered;
    let _ = D.mount_root root (fun () -> h "p" [] view) in
    let here = p.Fake.kids in
    (shown root, List.for_all (fun n -> List.memq n here) (List.filter (fun n -> n.Fake.tag <> None) rendered))
  in
  let el = Fake.create_element and tx = Fake.create_text in
  hydrated [ el "a"; el "b"; el "u" ] [ parts_of (signal [ "a"; "b" ]); h "u" [] [] ] = ("<><p><a>|<b>|<u>", true)
  && hydrated [ el "u" ] [ parts_of (signal []); h "u" [] [] ] = ("<><p>|<u>", true)
  && hydrated [ el "u" ] [ text ""; h "u" [] [] ] = ("<><p>|<u>", true)
  && hydrated [ tx "Hello Ada!"; el "u" ] [ text "Hello "; parts_of (signal [ "-Ada" ]); text "!"; h "u" [] [] ] = ("<><p>Hello |Ada|!|<u>", true)

(* a keyed list renderer + a model signal, with a helper that re-renders and reports how many
   already-attached nodes were repositioned. *)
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

(* what a component begins when it is mounted ends with it *)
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
