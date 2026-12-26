(* The token is in the data of the page, so a form has it on both sides, however it came to be there. The browser keeps it: a later render of the same
   form needs it again. Only a page with a field asks for one, so pages without forms begin no session. *)

open Reactive
open Markup

let field_name = "_csrf_token"
let seed_key = "__fur_csrf"
let provider : (unit -> string option) ref = ref (fun () -> None)
let set_provider f = provider := f

let kept : string option ref = ref None  (* browser only: the token the page was served with *)

let token () =
  if !is_browser then (
    (match Data.take_seed seed_key with Some t -> kept := Some t | None -> ());
    !kept)
  else
    match !provider () with
    | Some t -> Data.put_seed seed_key t; Some t
    | None -> None

let field () =
  match token () with
  | Some t -> h "input" [ attr "type" "hidden"; attr "name" field_name; attr "value" t ] []
  | None -> text ""

let%test "field: empty without a provider; with one, the token rides the field AND the render's seed" =
  let empty = to_html (field ()) = "" in
  Data.clear_seed ();
  set_provider (fun () -> Some "tok-1");
  let html = to_html (field ()) in
  let seeded = Data.seed seed_key = Some "tok-1" in
  set_provider (fun () -> None);
  Data.clear_seed ();
  empty && html = {|<input type="hidden" name="_csrf_token" value="tok-1"/>|} && seeded

(* An address of this app: a path, a query, or nothing. What has a scheme or a host is somebody else's as far as a form knows, and a browser
   reads a backslash as a slash and leaves out what cannot be seen. *)
let is_own url =
  let url = String.trim url in
  let slash i = i < String.length url && (url.[i] = '/' || url.[i] = '\\') in
  let before_the_path = List.hd (String.split_on_char '/' (List.hd (String.split_on_char '?' (List.hd (String.split_on_char '#' url))))) in
  (not (slash 0 && slash 1)) && (not (String.contains before_the_path ':')) && String.for_all (fun c -> c > ' ') url

let%test "a form's address is the app's own if it names no other place" =
  List.for_all is_own [ ""; "/cart"; "cart/add"; "?do=remove&at=10:30"; "/at/10:30"; "#top" ]
  && not (List.exists is_own [ "https://x.org/a"; "//x.org/a"; "/\\x.org"; "\\\\x.org"; " //x.org"; "/\t/x.org"; "javascript:x"; "HTTP://x.org" ])

let value_of name attrs = List.find_map (function Attr (key, value) when key = name -> Some value | _ -> None) attrs

let is_the_field = function
  | Elem { tag = "input"; attrs; _ } -> value_of "name" attrs = Some field_name
  | _ -> false

let within attrs children =
  let posts = match value_of "method" attrs with Some how -> String.lowercase_ascii how = "post" | None -> false in
  let own = match value_of "action" attrs with Some url -> is_own url | None -> true in
  if posts && own && not (List.exists is_the_field children) then match token () with Some _ -> field () :: children | None -> children else children

let%test "a form that posts to the app has the field, once" =
  Data.clear_seed ();
  set_provider (fun () -> Some "tok-1");
  let has ?(children = []) attrs = List.length (List.filter is_the_field (within (List.map (fun (k, v) -> attr k v) attrs) children)) in
  let found =
    [ has [ ("method", "post") ]; has [ ("method", "POST"); ("action", "?do=x") ]; has ~children:[ field () ] [ ("method", "post") ];
      has []; has [ ("method", "get") ]; has [ ("method", "post"); ("action", "https://x.org") ] ]
  in
  set_provider (fun () -> None);
  Data.clear_seed ();
  found = [ 1; 1; 1; 0; 0; 0 ] && has [ ("method", "post") ] = 0
