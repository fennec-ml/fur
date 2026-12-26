module Js = Jsoo_runtime.Js

type t = Js.t

let window : t = Js.pure_js_expr "globalThis"
let null : t = Js.pure_js_expr "null"
let text = Js.string
let number = Js.number_of_float
let bool = Js.bool
let get o name = Js.get o (Js.string name)
let set o name v = Js.set o (Js.string name) v
let call o name args = Js.meth_call o name args
let document = get window "document"
let there v = if Js.equals v null then None else Some v
let same = Js.strict_equals
let is kind v = Js.strict_equals (Js.typeof v) (Js.string kind)
let to_text v = if is "string" v then Js.to_string v else ""
let to_number v = if is "number" v then Js.float_of_number v else 0.
let to_bool v = Js.strict_equals v (Js.bool true)
let callback (f : t -> unit) : t = Obj.magic (Js.wrap_callback f)

let listen target event f =
  let args = [| text event; callback f |] in
  ignore (call target "addEventListener" args);
  fun () -> ignore (call target "removeEventListener" args)

let find selector = there (call document "querySelector" [| text selector |])
let attribute element name = Option.map Js.to_string (there (call element "getAttribute" [| text name |]))
let set_attribute element name value = ignore (call element "setAttribute" [| text name; text value |])
let remove_attribute element name = ignore (call element "removeAttribute" [| text name |])

let event = ref None

let handling e f =
  event := Some e;
  match f () with
  | () -> event := None
  | exception why -> event := None; raise why
