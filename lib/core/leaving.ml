(* [Fun.protect] takes [Printexc] into the page of a browser, and with it all of [Printf]: a third of a small page. *)

let always finally f =
  match f () with
  | v -> finally (); v
  | exception why -> finally (); raise why

let with_ref r v f =
  let before = !r in
  r := v;
  always (fun () -> r := before) f

let%test "what was there is back, however it ends" =
  let r = ref 1 in
  let inside = with_ref r 2 (fun () -> !r) in
  inside = 2 && !r = 1 && (match with_ref r 3 (fun () -> failwith "no") with () -> false | exception Failure why -> why = "no" && !r = 1)
