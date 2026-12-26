open Fur_js

let install_data = Fur_client_data.install

let element id =
  match there (call document "getElementById" [| text id |]) with
  | Some element -> element
  | None -> failwith ("the page has no element with the id " ^ id)

(* [router] knows the address by now, so the first render is the one of the server. *)
let boot ~into view =
  Fur_dom.hydrate (element into) view;
  Fur.Data.clear_seed ();
  Fur_head.start ();
  Fur.flush_mounts ();
  set window "__fur_hydrated" (bool true)

let start (mounts : Fur.Mount.t list) =
  install_data ();
  Option.iter
    (fun (m : Fur.Mount.t) ->
      Fur.Router.activate m.router;
      Fur_client_router.install m.router;
      boot ~into:"app" (m.root ()))
    (Fur.Mount.of_path mounts (Fur_client_router.pathname ()))

(* It has no routes, but its components may ask for the address. *)
let start_page ?base ~into view =
  install_data ();
  let router = Fur.Router.make ?base () in
  Fur.Router.activate router;
  Fur.Router.set_path router (Fur_client_router.address ());
  boot ~into view
