(* The document as Fur's reconciler wants it. *)

open Fur_js

module Document = struct
  type node = Fur_js.t

  let on node name args = ignore (call node name args)
  let create_text s = call document "createTextNode" [| text s |]
  let create_element tag = call document "createElement" [| text tag |]
  let svg = "http://www.w3.org/2000/svg"
  let create_svg_element tag = call document "createElementNS" [| text svg; text tag |]
  let svg_parent node = to_text (get node "namespaceURI") = svg && to_text (get node "localName") <> "foreignObject"
  let get_text node = to_text (get node "data")
  let set_text node s = set node "data" (text s)
  let get_attr = attribute
  let set_attr = set_attribute
  let remove_attr = remove_attribute
  let get_prop node name = to_text (get node name)
  let set_prop node name v = set node name (if name = "checked" then bool (v <> "") else text v)
  let append node child = on node "appendChild" [| child |]
  let insert_before node child = function Some after -> on node "insertBefore" [| child; after |] | None -> append node child
  let remove node child = on node "removeChild" [| child |]
  let replace node by child = on node "replaceChild" [| by; child |]
  let parent node = there (get node "parentNode")
  let child node i = there (call (get node "childNodes") "item" [| number (float_of_int i) |])
  let first_child node = there (get node "firstChild")
  let node_tag node = match there (get node "tagName") with Some tag -> Some (String.lowercase_ascii (to_text tag)) | None -> None
  let is_text node = to_number (get node "nodeType") = 3.

  (* An image that the server has rendered may have come, or failed, before anybody listened, and it does not say so twice. One that
     is made here is not in the page yet, so it cannot have. *)
  let has_missed node event =
    (event = "load" || event = "error")
    && to_bool (get node "isConnected")
    && node_tag node = Some "img"
    && to_bool (get node "complete")
    && get_attr node "src" <> None
    && to_number (get node "naturalWidth") > 0. = (event = "load")

  let listen node event f =
    let seen = ref false in
    let (_stop : unit -> unit) = listen node event (fun e -> seen := true; handling e (fun () -> !f ())) in
    if has_missed node event then
      let (_stop : unit -> unit) = Fur_platform.set_timeout 0. (fun () -> if not !seen then (seen := true; !f ())) in
      ()
end

module Page = Fur.Reconcile (Document)

let hydrate container view = ignore (Page.mount_root_disposable container view : unit -> unit)
let hydrate_until = Page.mount_root_disposable
