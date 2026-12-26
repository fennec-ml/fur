(** Whatever a function changes for its time only. *)

(** [always finally f] is [f ()], and [finally] runs after it, also when it raises. *)
val always : (unit -> unit) -> (unit -> 'a) -> 'a

(** With this in the ref while [f] runs. *)
val with_ref : 'a ref -> 'a -> (unit -> 'b) -> 'b
