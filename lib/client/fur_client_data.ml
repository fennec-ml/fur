(* Where a page of the browser has its data from: from itself, as the server has rendered it, and later from the server. *)

open Fur_js

(* A key is an address. That of a component's own data is a query alone ("?fur-data=…"), and the page that is open has it: so it is asked
   by its own address, with this behind its own query. *)
let address key =
  if not (String.starts_with ~prefix:"?" key) then key
  else
    let here = get window "location" in
    let query = to_text (get here "search") in
    to_text (get here "pathname") ^ if String.length query < 2 then key else query ^ "&" ^ String.sub key 1 (String.length key - 1)

let fetch key tell =
  let request = Jsoo_runtime.Js.new_obj (get window "XMLHttpRequest") [||] in
  let on name args = call request name args in
  (* a page is no value: somebody was sent to the login, say *)
  let is_page () = String.starts_with ~prefix:"text/html" (to_text (on "getResponseHeader" [| text "content-type" |])) in
  ignore (on "open" [| text "GET"; text (address key) |]);
  let (_stop : unit -> unit) =
    listen request "load" (fun _ ->
        if to_number (get request "status") = 200. && not (String.starts_with ~prefix:"?" key && is_page ()) then
          tell (to_text (get request "responseText")))
  in
  ignore (on "send" [||])

let install () =
  Fur.is_browser := true;
  Option.iter
    (fun seeds ->
      Array.iter
        (fun key -> Fur.Data.put_seed (to_text key) (to_text (Jsoo_runtime.Js.get seeds key)))
        (Jsoo_runtime.Js.to_array (call (get window "Object") "keys" [| seeds |])))
    (there (get window "__FUR_DATA__"));
  Fur.Data.set_source fetch
