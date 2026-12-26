(** The path of an address. The server and the browser have to read each the same way, so it has one form, {!plain}, whatever way
    somebody wrote it. *)

(** The one form: a slash at the beginning and none at the end, no empty name, no ["."] or [".."], and escaped is only what cannot
    stand there as it is. A slash that belongs to a name stays [%2F]. *)
val plain : string -> string

(** [covers above path]: whether [path] is [above] or below it, both plain. *)
val covers : string -> string -> bool

(** The names of a plain path, as they are written in it. *)
val split : string -> string list

(** The plain path of these names, as they are meant. What is none is left out. *)
val of_names : string list -> string

(** Whether a path can have such a name: not [""], ["."] or [".."]. *)
val is_name : string -> bool

(** Escapes all but letters, digits, [-], [.], [_] and [~]. *)
val encode : string -> string

(** Reads escapes; what is none stays. [plus] is what a plus means, a space in a query. *)
val decode : ?plus:char -> string -> string

(** Bytes that are no letter become U+FFFD, as in a browser. *)
val utf_8 : string -> string
