(** The components that say [let island = Island.v __FILE__ json make]. *)

(** Whether a file that says this is one of them. *)
val is_one : string -> bool

(** Their modules, of the components in this folder. *)
val of_components : string -> string list

(** The program that wakes them on a page. *)
val boot : string list -> string
