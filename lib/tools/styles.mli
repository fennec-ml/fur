(** The styles that stand in the files of components, each for the elements of its own file only.

    {@ocaml skip[
      [%%style {css|
        .card { padding: 1rem }
        .card:hover { translate: 0 -2px }
      |css}]
    ]}

    The ppx gives the elements of the file the attribute [data-fur] with its {!scope}, and here every selector gets it too. *)

(** The styles in the source of a file, each with the offset where it begins. *)
val in_source : string -> (int * string) list

(** The scope of a file that has these styles. *)
val scope : string list -> string

(** A stylesheet for the elements of one scope, as short as it can be written. What stands in [@media] and its like is scoped, too. So are the names of its
    [@keyframes]: [animation: turn 2s] means the [turn] of this file if it has one, and otherwise that of the stylesheet of the site. *)
val scoped : scope:string -> string -> string

(** The rules of a stylesheet that an e-mail can have in its [style=] attributes, as [(selector, declarations)]: those of one class,
    [.card], or one element, [p]. Programs for mail read no stylesheet. *)
val inline : string -> (string * string) list

(** The modules that a source uses, each once: whatever component it shows is among them. An island has the styles of those, too. A constructor that
    is called as some file is no use of it. *)
val mentioned : string -> string list

val is_island : string -> bool

(** A module with [css], the styles of these files, each with what it says, and [inline], for {!Fur_email.install}. The custom
    properties that the [:root] of the stylesheet [tokens] has are put in there, because programs for mail know no [var()].

    In [css] stands what belongs to which component, as comments, by which {!Fur.Doc.around} finds the styles of one page. Those of a document,
    which is around the pages and shows [Doc.styles], are on all of them.

    A file of which [in_pages] says no is only drawn for mails: its styles are in [inline] alone. Of a page, [is_page], no island has the styles: it is no component that somebody shows. [check] gets each style as it is in its file, everything else blank: what it finds in a line is in that line of the file. *)
val module_text : ?check:(file:string -> string -> unit) -> ?in_pages:(string -> bool) -> ?is_page:(string -> bool) -> ?tokens:string -> (string * string) list -> string

(** Writes it, for all [.mlx] below these folders. Here [tokens] is the file of the stylesheet. *)
val write : ?check:(file:string -> string -> unit) -> ?in_pages:(string -> bool) -> ?is_page:(string -> bool) -> ?tokens:string -> into:string -> string list -> unit
