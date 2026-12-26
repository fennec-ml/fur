(** Components as mails.

    Programs for mail read no stylesheet, and know no [var()]. So the styles of a component go into the [style] of each of its elements, and [fur styles] has
    resolved them when the app was built:

    {@ocaml mlx[
      let welcome ~name () = <p class="lead">Welcome, {name}!</p>
      let mail name = Fur_email.to_email (welcome ~name ())
    ]} *)

type t

(** Rules as [(scope, selector, declarations)]. A selector is an element, [p], or a class, [.lead]. *)
val of_rules : (string * string * string) list -> t

(** The rules for all mails from now on. The module that [fur styles] writes does this when it is linked. *)
val install : (string * string * string) list -> unit

(** The HTML of a mail. A class counts more than an element, and what stands in the [style] of an element more than both. *)
val to_email : ?stylesheet:t -> Fur.vnode -> string

(** The text that a mail has beside its HTML, {!Fur.to_text}: some read nothing else, and a mail without one is taken for junk sooner. *)
val to_text : Fur.vnode -> string
