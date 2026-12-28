open Fur_js

let warn name why = ignore (call (get window "console") "warn" [| text ("[fur islands] " ^ name ^ ": " ^ why ^ ", so it stays as the server has rendered it") |])

let hydrate (islands : Fur.Island.packed list) element =
  let given name = Option.value (attribute element name) ~default:"" in
  let name = given "data-island" in
  match List.find_opt (fun (Fur.Island.Packed island) -> Fur.Island.name island = name) islands with
  | None -> warn name "no such island in this bundle"
  | Some (Fur.Island.Packed island) -> (
    match Fur.Island.decode island (given "data-props") with
    | Ok props -> Fur_dom.hydrate element (fun () -> Fur.Island.view island props)
    | Error why -> warn name ("its props cannot be read (" ^ why ^ ")"))

let start (islands : Fur.Island.packed list) =
  Fur_client_data.install ();
  let router = Fur.Router.make () in
  Fur.Router.activate router;
  Fur.Router.set_path router (Fur_client_router.address ());
  (* one that is within another belongs to that one *)
  let outermost = call document "querySelectorAll" [| text "fur-island:not(fur-island fur-island)" |] in
  for i = 0 to int_of_float (to_number (get outermost "length")) - 1 do
    hydrate islands (call outermost "item" [| number (float_of_int i) |])
  done;
  Fur.Data.clear_seed ();
  Fur.flush_mounts ();
  set window "__fur_hydrated" (bool true)
