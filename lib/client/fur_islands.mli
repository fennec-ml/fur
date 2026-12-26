(** What the bundle of a page with islands calls ({!Fur.Island}). Each [<fur-island>] that the server has rendered comes to life where it
    is, with the props that stand in it, and the rest of the page stays the HTML it is. An island that this bundle does not have, or whose
    props cannot be read, stays as it is too, and the console says why. *)

val start : Fur.Island.packed list -> unit
