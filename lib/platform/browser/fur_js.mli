(** The objects of a browser, without types: only what Fur needs of them. *)

type t = Jsoo_runtime.Js.t

val window : t
val document : t

val null : t
val text : string -> t
val number : float -> t
val bool : bool -> t

(** ["", 0., false] for what is of another kind, or is not there. *)
val to_text : t -> string

val to_number : t -> float
val to_bool : t -> bool

(** [None] for [null] and [undefined]. *)
val there : t -> t option

val same : t -> t -> bool
val get : t -> string -> t
val set : t -> string -> t -> unit
val call : t -> string -> t array -> t

(** A function for JavaScript to call. *)
val callback : (t -> unit) -> t

(** [listen target event f] gives what stops it. *)
val listen : t -> string -> (t -> unit) -> unit -> unit

(** The first element that a CSS selector finds. *)
val find : string -> t option

val attribute : t -> string -> string option
val set_attribute : t -> string -> string -> unit
val remove_attribute : t -> string -> unit

(** {1 The event that is being handled} *)

val event : t option ref

(** With this as {!event}. *)
val handling : t -> (unit -> unit) -> unit
