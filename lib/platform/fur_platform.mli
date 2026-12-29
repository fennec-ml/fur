(** What a component wants of the place where it runs. A program on a server links [fur.platform.native], a page
    [fur.platform.browser], so nothing asks at run time, and no code of a browser gets into a server. Components do not call this:
    they have {!Fur.Browser}, {!Fur.Data} and the functions of {!Fur} for events and time.

    On a server nothing here does anything, and what is asked for is [""], [None] or [false], unless it says something else. *)

(** {1 The event that is being handled} *)

val event_value : unit -> string
val event_checked : unit -> bool
val event_key : unit -> string

(** A property of the target that is a number, as [scrollTop]; [0.] if it has none of this name. *)
val event_number : string -> float

val event_prevent_default : unit -> unit

(** What a drag carries, as [text/plain]. *)
val event_drag_set : string -> unit

val event_drag_get : unit -> string

(** Whether somebody is typing into the target. *)
val event_in_field : unit -> bool

(** Whether Ctrl, Cmd or Alt is down. *)
val event_chord : unit -> bool

(** {1 The page} *)

val location_assign : string -> unit
val push_state : string -> unit
val replace_state : string -> unit

(** Whether a media query of CSS is true now. *)
val matches : string -> bool

val local_get : string -> string option
val local_set : string -> string -> unit
val local_remove : string -> unit

(** For every key that goes down on the page. Gives what stops it, as those below do. *)
val on_keydown : (unit -> unit) -> unit -> unit

(** The first element that a CSS selector finds. *)
val focus : string -> unit

val scroll_to : string -> float -> unit

(** Left, top, width, height, from the corner of what is visible. *)
val rect : string -> (float * float * float * float) option

val viewport : unit -> float * float

(** Tells whether the text has arrived there. *)
val clipboard_write : string -> (bool -> unit) -> unit

(** Downloads what an [img] shows as a PNG with this name. *)
val save_image : string -> string -> unit

(** Whether this browser can hand a picture to another program. *)
val can_share : unit -> bool

(** Hands what an [img] shows, as a PNG with this name, to the program that the visitor picks. *)
val share_image : string -> string -> unit

val can_copy_image : unit -> bool
val copy_image : string -> (bool -> unit) -> unit

(** {1 Time} *)

(** The seconds since 1970, on both sides. *)
val now : unit -> float

val set_interval : float -> (unit -> unit) -> unit -> unit
val set_timeout : float -> (unit -> unit) -> unit -> unit

(** Once at the next frame, and then at most once for each while the window scrolls or changes its size. *)
val on_frame_scroll : (unit -> unit) -> unit -> unit

(** After what is running now, so whatever a handler of an event writes is one change of the page. On a server at once. *)
val schedule : (unit -> unit) -> unit

(** {1 What belongs to one core} *)

(** A server renders on every core at once, and each has its own of these. A browser has one. *)
type 'a own

val own : (unit -> 'a) -> 'a own
val mine : 'a own -> 'a

(** {1 What belongs to one render} *)

(** By names. In a browser it is the [Map] that is there anyway. *)
module Table : sig
  type 'a t

  val create : unit -> 'a t
  val find : 'a t -> string -> 'a option
  val set : 'a t -> string -> 'a -> unit
  val remove : 'a t -> string -> unit
  val clear : 'a t -> unit
  val iter : (string -> 'a -> unit) -> 'a t -> unit
end

(** Runs this with a context of its own. On a server it belongs to the fiber, so pages that are rendered at the same time never see each
    other's; outside of Eio it belongs to the core, and the one before it is back afterwards. In a browser there is one for the page. *)
val with_data_context : (unit -> 'a) -> 'a

(** What the page comes with: JSON by the key it was asked for. *)
val seed_table : unit -> string Table.t

(** Where to get what is not there. *)
val data_source : unit -> string -> (string -> unit) -> unit

val set_data_source : (string -> (string -> unit) -> unit) -> unit

(** For what lives above this layer and has one value for each render. Whoever writes under a name casts it back. *)
val slot_get : string -> Obj.t option

val slot_set : string -> Obj.t -> unit
