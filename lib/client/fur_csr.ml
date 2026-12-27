open Fur_js

let install_data = Fur_client_data.install

let element id =
  match there (call document "getElementById" [| text id |]) with
  | Some element -> element
  | None -> failwith ("the page has no element with the id " ^ id)

(* what ends the page that was started last *)
let running = ref []
let until_the_next stop = running := stop :: !running

let end_the_last ~into =
  if !running <> [] then begin
    List.iter (fun stop -> stop ()) !running;
    running := [];
    set (element into) "textContent" (text "")
  end

(* [router] knows the address by now, so the first render is the one of the server. *)
let boot ~into view =
  until_the_next (Fur_dom.hydrate_until (element into) view);
  Fur.Data.clear_seed ();
  until_the_next (Fur_head.start ());
  Fur.flush_mounts ();
  set window "__fur_hydrated" (bool true)

let start (mounts : Fur.Mount.t list) =
  end_the_last ~into:"app";
  install_data ();
  Option.iter
    (fun (m : Fur.Mount.t) ->
      Fur.Router.activate m.router;
      until_the_next (Fur_client_router.install m.router);
      boot ~into:"app" (m.root ()))
    (Fur.Mount.of_path mounts (Fur_client_router.pathname ()))

(* It has no routes, but its components may ask for the address. *)
let start_page ?base ~into view =
  end_the_last ~into;
  install_data ();
  let router = Fur.Router.make ?base () in
  Fur.Router.activate router;
  Fur.Router.set_path router (Fur_client_router.address ());
  boot ~into view
