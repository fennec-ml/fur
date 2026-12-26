(* The styles of a build are read, scoped and without variables already ([fur styles]), so nothing is left to do here but to look up what an
   element gets. *)

type t = (string * string, string) Hashtbl.t (* (scope, selector-key) -> declarations *)

let of_rules rules =
  let h : t = Hashtbl.create 64 in
  List.iter
    (fun (scope, key, decls) ->
      (* same key seen twice (two rules) → concatenate, last wins in the style attr (the cascade) *)
      let prev = match Hashtbl.find_opt h (scope, key) with Some p -> p ^ ";" | None -> "" in
      Hashtbl.replace h (scope, key) (prev ^ decls))
    rules;
  h

let installed : t option ref = ref None
let install rules = installed := Some (of_rules rules)

(* the per-element hook handed to [Fur.to_html_styled]: an element is styled by the stylesheet when its
   [data-fur] scope + a class/tag has a rule. Tag first then classes, so class specificity wins. *)
let style_of (t : t) ~tag ~attrs =
  match List.assoc_opt "data-fur" attrs with
  | None -> None (* unscoped: nothing in a scoped stylesheet can target it *)
  | Some scope ->
    let classes =
      match List.assoc_opt "class" attrs with
      | Some c -> String.split_on_char ' ' c |> List.filter (fun s -> s <> "")
      | None -> []
    in
    ( match List.filter_map (fun key -> Hashtbl.find_opt t (scope, key)) (tag :: List.map (( ^ ) ".") classes) with
    | [] -> None
    | ds -> Some (String.concat ";" ds) )

(* its own render context, like a page: an email is rendered inside the long-lived server, and what its
   components register to clean up must run once it is serialized, not pile up for the process's life *)
let to_email ?stylesheet v =
  Fur.Data.with_context @@ fun () ->
  Fur.Data.rendered ~same:true @@ fun () ->
  match (match stylesheet with Some _ as s -> s | None -> !installed) with
  | None -> Fur.to_html v (* no stylesheet installed → plain HTML, no inlining *)
  | Some t -> Fur.to_html_styled ~style:(style_of t) v

let to_text v = Fur.Data.with_context @@ fun () -> Fur.Data.rendered ~same:true @@ fun () -> Fur.to_text v

let%test "an element gets the rules of its scope: of its tag, then of each class, and its own style is the last word" =
  let stylesheet = of_rules [ ("x", "p", "margin: 0"); ("x", ".note", "color: red"); ("x", ".note", "color: blue"); ("y", "p", "color: green") ] in
  let p attrs = to_email ~stylesheet (Fur.h "p" attrs [ Fur.text "hi" ]) in
  p [ Fur.attr "data-fur" "x"; Fur.class_ "note big" ] = {|<p style="margin: 0;color: red;color: blue" data-fur="x" class="note big">hi</p>|}
  && p [ Fur.attr "data-fur" "x"; Fur.attr "style" "margin: 1px" ] = {|<p data-fur="x" style="margin: 0;margin: 1px">hi</p>|}
  && p [ Fur.class_ "note" ] = {|<p class="note">hi</p>|}

let%test "an e-mail has the data that its components ask for" =
  let name = Fur.comp ~cid:"name" (fun () -> let name = Fur.Data.local "name" ~fallback:"…" (Fur.Data.Server_only.fn (fun () -> "Vixen")) in fun () -> Fur.text (Fur.Data.value name)) in
  to_email ~stylesheet:(of_rules []) (Fur.h "b" [] [ name ]) = "<b>Vixen</b>"
