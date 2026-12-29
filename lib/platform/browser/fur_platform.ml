open Fur_js
module Js = Jsoo_runtime.Js

let of_event name = match !event with Some e -> there (get e name) | None -> None
let of_target name = Option.bind (of_event "target") (fun target -> there (get target name))
let asked convert otherwise = function Some v -> convert v | None -> otherwise
let event_value () = asked to_text "" (of_target "value")
let event_checked () = asked to_bool false (of_target "checked")
let event_key () = asked to_text "" (of_event "key")
let event_number name = asked to_number 0. (of_target name)
let event_prevent_default () = Option.iter (fun e -> ignore (call e "preventDefault" [||])) !event

let event_drag_set carried =
  Option.iter
    (fun transfer ->
      set transfer "effectAllowed" (text "move");
      ignore (call transfer "setData" [| text "text/plain"; text carried |]))
    (of_event "dataTransfer")

let event_drag_get () = asked (fun transfer -> to_text (call transfer "getData" [| text "text/plain" |])) "" (of_event "dataTransfer")

let event_in_field () =
  (match asked to_text "" (of_target "tagName") with "INPUT" | "TEXTAREA" | "SELECT" -> true | _ -> false)
  || asked to_bool false (of_target "isContentEditable")

let event_chord () = List.exists (fun key -> asked to_bool false (of_event key)) [ "ctrlKey"; "metaKey"; "altKey" ]
let location_assign address = ignore (call (get window "location") "assign" [| text address |])
let in_history name address = ignore (call (get window "history") name [| null; text ""; text address |])
let push_state = in_history "pushState"
let replace_state = in_history "replaceState"
let matches query = to_bool (get (call window "matchMedia" [| text query |]) "matches")

(* Reading [localStorage] raises where the visitor does not allow any. *)
let storage f otherwise = match there (get window "localStorage") with Some storage -> f storage | None | (exception _) -> otherwise
let local_get name = storage (fun s -> Option.map to_text (there (call s "getItem" [| text name |]))) None

(* It raises when it is full, too. *)
let local_set name value = storage (fun s -> try ignore (call s "setItem" [| text name; text value |]) with _ -> ()) ()
let local_remove name = storage (fun s -> ignore (call s "removeItem" [| text name |])) ()
let on_keydown f = listen document "keydown" (fun e -> handling e f)

let focus selector =
  Option.iter
    (fun element ->
      ignore (call element "focus" [||]);
      if Option.is_some (there (get element "select")) then ignore (call element "select" [||]))
    (find selector)

let scroll_to selector top = Option.iter (fun element -> set element "scrollTop" (number top)) (find selector)

let rect selector =
  Option.map
    (fun element ->
      let r = call element "getBoundingClientRect" [||] in
      let n name = to_number (get r name) in
      (n "left", n "top", n "width", n "height"))
    (find selector)

let viewport () = (to_number (get window "innerWidth"), to_number (get window "innerHeight"))

(* A page that is not served over HTTPS has no [clipboard], and there is an older way: select a text that nobody sees, and copy. *)
let clipboard_write copied tell =
  let the_old_way () =
    let field = call document "createElement" [| text "textarea" |] and body = get document "body" and before = there (get document "activeElement") in
    set field "value" (text copied);
    set_attribute field "style" "position:fixed;opacity:0";
    ignore (call body "appendChild" [| field |]);
    ignore (call field "select" [||]);
    let copied = try to_bool (call document "execCommand" [| text "copy" |]) with _ -> false in
    ignore (call body "removeChild" [| field |]);
    Option.iter (fun element -> ignore (call element "focus" [||])) before;
    tell copied
  in
  match there (get (get window "navigator") "clipboard") with
  | Some clipboard ->
    let written = call clipboard "writeText" [| text copied |] in
    ignore (call written "then" [| callback (fun _ -> tell true); callback (fun _ -> the_old_way ()) |])
  | None -> the_old_way ()

(* Whoever asks for a picture that is still loading gets it once it is there. *)
let drawn selector f =
  Option.iter
    (fun image ->
      let draw () =
        let width = get image "naturalWidth" and height = get image "naturalHeight" in
        if to_number width > 0. then begin
          let canvas = call document "createElement" [| text "canvas" |] in
          set canvas "width" width;
          set canvas "height" height;
          ignore (call (call canvas "getContext" [| text "2d" |]) "drawImage" [| image; number 0.; number 0. |]);
          f canvas
        end
      in
      if to_bool (get image "complete") then draw ()
      else ignore (call image "addEventListener" [| text "load"; callback (fun _ -> draw ()); Js.obj [| ("once", bool true) |] |]))
    (find selector)

let save_image selector name =
  drawn selector (fun canvas ->
      let link = call document "createElement" [| text "a" |] in
      set_attribute link "download" name;
      set link "href" (call canvas "toDataURL" [||]);
      ignore (call link "click" [||]))

let shared parts name =
  let options = Js.obj [| ("type", text "image/png") |] in
  let file = Js.new_obj (get window "File") [| Js.array parts; text name; options |] in
  Js.obj [| ("files", Js.array [| file |]) |]

(* It is asked with an empty file: some browsers share an address and no picture. *)
let can_share () =
  let navigator = get window "navigator" in
  Option.is_some (there (get navigator "canShare")) && to_bool (call navigator "canShare" [| shared [||] "a.png" |])

let share_image selector name =
  drawn selector (fun canvas ->
      let share picture =
        let sharing = call (get window "navigator") "share" [| shared [| picture |] name |] in
        (* whoever thinks better of it has made no mistake *)
        ignore (call sharing "catch" [| callback (fun _ -> ()) |])
      in
      ignore (call canvas "toBlob" [| callback share |]))

let item () = there (get window "ClipboardItem")
let can_copy_image () = Option.is_some (item ()) && Option.is_some (there (get (get window "navigator") "clipboard"))

(* The clipboard gets a promise: Safari takes nothing that is only asked for once the click is over *)
let copy_image selector f =
  match item () with
  | None -> f false
  | Some item ->
    drawn selector (fun canvas ->
        let picture = Js.new_obj (get window "Promise") [| callback (fun resolve -> ignore (call canvas "toBlob" [| resolve |])) |] in
        let clipboard = get (get window "navigator") "clipboard" in
        let copied = call clipboard "write" [| Js.array [| Js.new_obj item [| Js.obj [| ("image/png", picture) |] |] |] |] in
        ignore (call copied "then" [| callback (fun _ -> f true); callback (fun _ -> f false) |]))

let now () = to_number (call (get window "Date") "now" [||]) /. 1000.

let timer start stop secs f =
  let id = call window start [| callback (fun _ -> f ()); number (secs *. 1000.) |] in
  fun () -> ignore (call window stop [| id |])

let set_interval = timer "setInterval" "clearInterval"
let set_timeout = timer "setTimeout" "clearTimeout"

let on_frame_scroll f =
  let asked_for = ref None in
  let ask () =
    if Option.is_none !asked_for then asked_for := Some (call window "requestAnimationFrame" [| callback (fun _ -> asked_for := None; f ()) |])
  in
  let stop_scroll = listen window "scroll" (fun _ -> ask ()) and stop_resize = listen window "resize" (fun _ -> ask ()) in
  ask ();
  fun () ->
    stop_scroll ();
    stop_resize ();
    Option.iter (fun id -> ignore (call window "cancelAnimationFrame" [| id |])) !asked_for;
    asked_for := None

let schedule f = ignore (call window "queueMicrotask" [| callback (fun _ -> f ()) |])

type 'a own = 'a

let own make = make ()
let mine it = it

module Table = struct
  type 'a t = Fur_js.t

  external of_value : 'a -> Fur_js.t = "%identity"
  external to_value : Fur_js.t -> 'a = "%identity"

  (* a text of OCaml has bytes, and as the key of a [Map] they stay what they are *)
  let key = Js.bytestring
  let map = get window "Map"
  let create () = Js.new_obj map [||]
  let find t name = Option.map to_value (there (call t "get" [| key name |]))
  let set t name v = ignore (call t "set" [| key name; of_value v |])
  let remove t name = ignore (call t "delete" [| key name |])
  let clear t = ignore (call t "clear" [||])
  let iter f t = ignore (call t "forEach" [| Obj.magic (Js.callback_with_arity 2 (fun v name -> f (Js.to_bytestring name) (to_value v))) |])
end

let seeds : string Table.t = Table.create ()
let slots : Obj.t Table.t = Table.create ()
let source = ref (fun _ _ -> ())
let with_data_context f = f ()
let seed_table () = seeds
let data_source () = !source
let set_data_source s = source := s
let slot_get name = Table.find slots name
let slot_set name value = Table.set slots name value
