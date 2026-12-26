(* Links within an app are followed without loading a page. *)

open Fur_js

(* in its one form, as the server has read it *)
let pathname () = Fur.Url.plain (to_text (get (get window "location") "pathname"))
let address () = pathname () ^ to_text (get (get window "location") "search")

let follow router click =
  let held key = to_bool (get click key) in
  let target = get click "target" in
  let href =
    if List.exists held [ "metaKey"; "ctrlKey"; "shiftKey"; "altKey" ] || Option.is_none (there (get target "closest")) then None
    else Option.bind (there (call target "closest" [| text "a" |])) (fun link -> attribute link "href")
  in
  match href with
  (* whatever is not of this app, a form's page or another app of the same host, the browser loads *)
  | Some href when Fur.Router.handles router href ->
    ignore (call click "preventDefault" [||]);
    Fur.Router.navigate href
  | _ -> ()

let install router =
  Fur.Router.set_path router (address ());
  let (_stop : unit -> unit) = listen window "popstate" (fun _ -> Fur.sync_path (address ())) in
  let (_stop : unit -> unit) = listen document "click" (follow router) in
  ()
