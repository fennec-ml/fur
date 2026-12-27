(** What the bundle of an app calls: the browser takes over the page that the server has rendered. What is there stays there, and from then
    on it lives. When it is done, [window.__fur_hydrated] is [true], for tests that have to wait for it.

    Called once more, it ends the page that it has started before, with everything that this one listens to, and draws the new one in its place:
    that is how a page takes over code that has just changed. Signals of modules stay as they are, and those of components begin anew. *)

(** [start mounts] takes the app of these whose base the address is below. Links within it are followed without loading a page. *)
val start : Fur.Mount.t list -> unit

(** [start_page ~into view] is for a page by itself, without routes: [view] is what is in the element with the id [into].
    @param base of the app whose page it is, for the links in it (default: [""]) *)
val start_page : ?base:string -> into:string -> (unit -> Fur.vnode) -> unit

(** What {!start} does first, for whoever hydrates in a way of their own: the data that the page came with is there, and more is fetched
    from the server. *)
val install_data : unit -> unit
