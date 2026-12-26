(** The pages of an app are its files, and so are their paths.

    - [about.mlx] is [/about], [about_us.mlx] is [/about-us], [docs/index.mlx] is [/docs]
    - [products/id_.mlx] is [/products/:id]
    - [docs/rest__.mlx] is [/docs/*], everything below that no other page takes
    - [not_found.mlx] of the app itself is its page for what is not there, with a 404
    - [layout.mlx] stands around all of them, [docs/layout.mlx] within it around those in [docs], and [main.mlx] says where the app is and what document it has

    Each is a module with a [make], in a library with [(include_subdirs qualified)]. *)

type segment = Literal of string | Param of string | Rest of string

(** The segments of a page, of its file in the app: ["products/id_.mlx"]. [None] for a layout, for main, for [not_found.mlx], and
    for what is no page. *)
val segments : string -> segment list option

(** ["/products/:id"], as {!val:Fur.Router.page} takes it. *)
val pattern : segment list -> string

(** What the page is called in the [Paths] of its app: [products_id]. *)
val name : segment list -> string

(** What a file or a folder of this name is in an address: [about_us] is [about-us], [id_] a parameter, [rest__] a rest. *)
val segment : string -> segment

type page = { file : string; segments : segment list }

(** The pages of the app in this folder as they are to be asked: a name before a parameter, and that before a rest.
    It raises [Failure] for two pages of one path, and for a rest that something follows. *)
val pages : string -> page list

(** The same for pages that somebody else has found. *)
val in_order : page list -> page list

(** [layouts files file]: the layouts between that of the app and this page, by the files of the app, the outermost first, each with the
    pattern of its folder: [("/p/:pack", "p/pack_/layout.mlx")]. *)
val layouts : string list -> string -> (string * string) list

(** Whether the app is without a bundle of its own, with [let static = true] in its [main.mlx]. *)
val is_static : string -> bool

(** Writes [routes.ml], the router and the mount of the app, and [paths.ml], a function for each path:
    [Paths.products_id ~id]. *)
val write : app:string -> into:string -> unit
