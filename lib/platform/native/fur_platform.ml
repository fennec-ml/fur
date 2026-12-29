(* A server renders a page once and handles no event of it. *)

let event_value () = ""
let event_checked () = false
let event_key () = ""
let event_number _ = 0.
let event_prevent_default () = ()
let event_drag_set _ = ()
let event_drag_get () = ""
let location_assign _ = ()
let scroll_to _ _ = ()
let on_keydown (_ : unit -> unit) () = ()
let event_in_field () = false
let event_chord () = false
let focus (_ : string) = ()
let local_get _ = None
let local_set _ _ = ()
let local_remove _ = ()
let push_state _ = ()
let replace_state _ = ()
let matches (_ : string) = false
let schedule f = f ()

type 'a own = 'a Domain.DLS.key

let own make = Domain.DLS.new_key make
let mine = Domain.DLS.get

module Table = struct
  module By_name = Hashtbl.Make (struct
    include String

    let hash = Hashtbl.hash
  end)

  type 'a t = 'a By_name.t

  let create () = By_name.create 8
  let find = By_name.find_opt
  let set = By_name.replace
  let remove = By_name.remove
  let clear = By_name.clear
  let iter = By_name.iter
end

type context = {
  seeds : string Table.t;
  mutable source : string -> (string -> unit) -> unit;
  slots : Obj.t Table.t;
}

let fresh () = { seeds = Table.create (); source = (fun _ _ -> ()); slots = Table.create () }
let of_fiber : context Eio.Fiber.key = Eio.Fiber.create_key ()
let of_core = own (fun () -> ref (fresh ()))

(* Without Eio nobody handles the effect that asks for the fiber. Whatever else is raised is a mistake, and nobody hides it. *)
let context () = match Eio.Fiber.get of_fiber with Some context -> context | None | (exception Stdlib.Effect.Unhandled _) -> !(mine of_core)

let with_data_context f =
  match Eio.Fiber.get of_fiber with
  | _ -> Eio.Fiber.with_binding of_fiber (fresh ()) f
  | exception Stdlib.Effect.Unhandled _ ->
    let here = mine of_core in
    let outer = !here in
    here := fresh ();
    Fun.protect ~finally:(fun () -> here := outer) f

let seed_table () = (context ()).seeds
let data_source () = (context ()).source
let set_data_source source = (context ()).source <- source
let slot_get name = Table.find (context ()).slots name
let slot_set name value = Table.set (context ()).slots name value

let now () = Unix.gettimeofday ()

let set_interval (_ : float) (_ : unit -> unit) () = ()
let set_timeout (_ : float) (_ : unit -> unit) () = ()
let on_frame_scroll (_ : unit -> unit) () = ()
let rect (_ : string) = None
let viewport () = (0., 0.)
let clipboard_write (_ : string) (_ : bool -> unit) = ()
let save_image (_ : string) (_ : string) = ()
let can_share () = false
let share_image (_ : string) (_ : string) = ()
let can_copy_image () = false
let copy_image (_ : string) (_ : bool -> unit) = ()
