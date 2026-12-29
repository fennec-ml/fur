(** Components for the server and the browser: signals, markup, a router, the head of a page and its data.

    A component is a function that gives markup. What stands before the markup runs once, when the component appears; the markup runs
    again whenever a signal that it reads has changed.

    {@ocaml mlx[
      let make ~start () =
        let count = signal start in
        <p>
          <button onClick={count -= 1}>−</button>
          <output>{!count}</output>
          <button onClick={count += 1}>+</button>
        </p>
    ]}

    [<Counter start=3 />] puts it into another one. Such files end in [.mlx] and have [-open Fur] in their flags; {!page-markup} has all of
    their language. The server renders with {!to_html}, or a whole app with [Fur_ssr] of [fur.server]. The browser takes over what is there
    with [Fur_csr] of [fur.client]. *)

(** {1 Signals} *)

(** A value that changes, and whatever has read it follows. It is the local state of a component: a counter, a boolean that opens a menu, a draft.
    Data that arrives by itself, over a socket for instance, goes into one as well: whoever receives it calls {!set}. *)
type 'a signal

(** Fur's local state: what one component alone knows, with what it is in the beginning. [let count = signal 0 in] is a local counter, [let open_ = signal false in] a boolean
    to toggle. An SSR page shows that first value, and it lives in the browser from there. A {!set} to something equal is no change. Equal is what [=] says, or for a value with a function in it, the same one; [eq] decides otherwise. *)
val signal : ?eq:('a -> 'a -> bool) -> 'a -> 'a signal

(** Read it, and run again when it changes: the markup of a component does, and so does {!watch}. In an [.mlx] file it is [!s]. *)
val get : 'a signal -> 'a

(** Read it, and do not run again. *)
val peek : 'a signal -> 'a

(** In an [.mlx] file it is [s := v]. {!peek} has the new value at once. The page of a browser changes once, after the handler of the event,
    however much that has set. *)
val set : 'a signal -> 'a -> unit

(** [update s f] sets it to [f] of what it is. *)
val update : 'a signal -> ('a -> 'a) -> unit

val ( += ) : int signal -> int -> unit
val ( -= ) : int signal -> int -> unit

(** A signal that is computed from others. It is computed again when somebody reads it after one of them has changed, and once for all
    who read it. *)
val memo : ?eq:('a -> 'a -> bool) -> (unit -> 'a) -> 'a signal

(** Runs this now, and again whenever a signal that it reads has changed. It ends with the component, or with what it gives. *)
val watch : (unit -> unit) -> unit -> unit

(** Everything that is set in here is one change, and it is on the page when this returns. *)
val batch : (unit -> unit) -> unit

(** {!batch}, for whoever wants to see the page changed. *)
val flush_sync : (unit -> unit) -> unit

(** {1 The life of a component}

    Call these before the markup. They are for the browser: on a server only {!on_cleanup} does something, and that is when the page is rendered. *)

(** Runs code when the component mounts: once, when its elements are in the page. *)
val on_mount : (unit -> unit) -> unit

(** Runs code when the component goes. *)
val on_cleanup : (unit -> unit) -> unit

(** [every 60. f] runs [f] periodically, every so many seconds, as long as the component is there. *)
val every : float -> (unit -> unit) -> unit

(** [after 1.5 f] runs [f] once, so many seconds from now. A handler may call it, too: [copied := true; after 1.5 (fun () -> copied := false)]. *)
val after : float -> (unit -> unit) -> unit

(** When the window scrolls or changes its size, at most once for each frame, and once in the beginning. {!val:Browser.rect} says where
    things are then. *)
val on_scroll : (unit -> unit) -> unit

(** Keyboard shortcuts of the whole page: it gets the {!key} of each that is pressed. Whoever types into a field, or holds Ctrl, Cmd or Alt,
    means something else, and it does not hear of that; of Escape it always does.
    {[
      let shortcuts () =
        on_key (function
          | "/" -> prevent_default (); Browser.focus "#search"
          | "Escape" -> Browser.focus "main"
          | _ -> ())
    ]} *)
val on_key : (string -> unit) -> unit

(** {1 The event that is being handled}

    For the handler of an event, as [onInput={name := target_value ()}]. *)

(** The value of the input, what is in the field now. *)
val target_value : unit -> string

(** Whether the box is checked. *)
val target_checked : unit -> bool

(** A property of the element that is a number: [target_number "scrollTop"]. *)
val target_number : string -> float

(** The key that was pressed: ["a"], ["Enter"], ["ArrowDown"]. *)
val key : unit -> string

(** Whether Ctrl, Cmd or Alt is held with the key. Ctrl+Enter submits a textarea with [onKeyDown={if key () = "Enter" && chord () then send ()}]. *)
val chord : unit -> bool

(** Keeps the browser from doing what it does by itself: send a form, follow a link, refuse a drop. *)
val prevent_default : unit -> unit

(** Drag and drop: [onDragStart] says what is being dragged, [onDragOver] accepts it with {!prevent_default}, and [onDrop] gets it from
    {!drag_data}. The element needs [draggable=true]. *)
val set_drag_data : string -> unit

(** [""] if it comes from somewhere else, as a file does. *)
val drag_data : unit -> string

(** What only a browser has: its storage, where a component can store data that survives a reload, the focus, scrolling, the clipboard. On a server these do
    nothing, or give [None]. *)
module Browser : sig
  (** Focus an input from code: [Browser.focus "#search"]. Each of these takes a CSS selector, and means the first element that it finds. What is in a field gets
      selected, too. *)
  val focus : string -> unit

  (** Scroll an element to so many pixels from its top. *)
  val scroll_to : string -> float -> unit

  type rect = { left : float; top : float; width : float; height : float }

  (** Where it is, from the corner of what is visible. *)
  val rect : string -> rect option

  (** The width and the height of the window. *)
  val viewport : unit -> float * float

  (** Data that this browser has stored under a name, in its [localStorage]. *)
  val local_get : string -> string option

  val local_set : string -> string -> unit
  val local_remove : string -> unit

  (** Copy a text to the clipboard, and hear whether it has arrived. *)
  val copy : string -> (bool -> unit) -> unit

  (** [save_image "#card img" "card.png"] downloads what an [img] shows, once it has loaded. *)
  val save_image : string -> string -> unit

  (** Whether a picture can be shared from here, with the messenger or the album of a phone. *)
  val can_share : unit -> bool

  (** [share_image "#card img" "card.png"] lets the visitor pick whom to send it to. Call it in the handler of a click. *)
  val share_image : string -> string -> unit

  val can_copy_image : unit -> bool
  (** Whether a picture can be put on the clipboard here. Ask in the browser: on the server it is [false]. *)

  (** [copy_image "#card img" (fun done_ -> …)] puts what an [img] shows on the clipboard, to be pasted into a message or a document. Call it in the
      handler of a click. *)
  val copy_image : string -> (bool -> unit) -> unit

  (** Whether a media query is true now: [matches "(prefers-reduced-motion: reduce)"]. For how something looks CSS asks it itself. *)
  val matches : string -> bool
end

(** {1 Markup}

    What an [.mlx] file writes as elements. *)

type vnode
type attr

val text : string -> vnode

(** HTML as it is. Only a server can render it: a browser shows it as text, so nothing gets into a page that way. *)
val raw : string -> vnode

(** Several, without an element around them: [<>…</>]. *)
val frag : vnode list -> vnode

(** [h "a" [ attr "href" "/" ] [ text "Home" ]] is [<a href="/">Home</a>]. *)
val h : ?key:string -> string -> attr list -> vnode list -> vnode

(** An attribute by its name, for one that Fur does not know: [attr "hx-post" "/"]. *)
val attr : string -> string -> attr

val class_ : string -> attr

(** Add a handler for an event: [on "click" f] is a click handler, as [onClick={f ()}] is in an element. *)
val on : string -> (unit -> unit) -> attr

(** Renders a list of items in a component: [<ul>{each foxes (fun fox -> <li>{fox}</li>)}</ul>]. Where items come and go each has a key, [<li key={fox.id}>], and
    keeps its elements and its state wherever it moves. *)
val each : 'a list -> ('a -> 'b) -> 'b list

val with_key : string -> vnode -> vnode

(** {2 What the ppx writes} *)

(** [comp ~cid setup] is a component: [setup ()] once, and what that gives for each render. Two with the same [cid] in the same place are
    the same one. *)
val comp : cid:string -> ?key:string -> (unit -> unit -> vnode) -> vnode

(** The props of a component, as a signal, so it has the new ones when its parent renders again. *)
val props : eq:('p -> 'p -> bool) -> 'p -> ('p signal -> unit -> vnode) -> unit -> vnode

(** An [{expression}] between tags: an [int], a [float], a [string], markup, or a list of these.
    For anything else it raises [Invalid_argument], and says what it was. A constant constructor cannot be told from an [int]. *)
val node : 'a -> vnode

(** Draw an SVG chart, an icon or a diagram in a component: [<svg>], [<rect>], [<path>] and the others are elements, and their numbers may be computed, as in
    [<rect x={i * 24} width={w} height=12 />]. This is how such a number is written: [12], [0.5], [40] for [40.], and a [string] as it is. Call it for a [points]
    or a [d] that you put together. *)
val num : 'a -> string

(** A key, of an [int] or a [string]. *)
val skey : 'a -> string

(** {1 To HTML} *)

(** Renders a component to HTML, as a string: what a server sends, and what a test looks at. *)
val to_html : vnode -> string

(** The same of its [make], for its tests: [to_html_of (Counter.make ~start:3)]. *)
val to_html_of : (unit -> unit -> vnode) -> string

(** A whole page, with its doctype. *)
val document : vnode -> string

(** [style] may give each element declarations of CSS. They come first in its own [style], so what the element says itself wins. *)
val to_html_styled : style:(tag:string -> attrs:(string * string) list -> string option) -> vnode -> string

(** The same as a text: a mail has one beside its HTML, a search index and the description of a page want nothing else. Paragraphs have an empty line between
    them, a link its address behind it or, if it is all there is in its paragraph, below it, a list its points, and a table its columns. *)
val to_text : vnode -> string

(** Changes the [href], [src] and [action] of all that is in there. What leaves the site has to name it: [map_links (( ^ ) "https://den.example") page]. *)
val map_links : (string -> string) -> vnode -> vnode

(** {1 For both sides} *)

(** The seconds since 1970. *)
val now : unit -> float

(** Format a timestamp as a date or a time, and read one: [Time.date], [Time.clock], [Time.ago]. *)
module Time = Time

module Url = Url

(** How a value becomes JSON and comes back, by the library of your choice. *)
module Json = Json

(** {1 The head of a page}

    Any component may say something for it, before its markup. The one that is deepest in the page wins, so a layout has a title for every
    page and a page its own. The browser keeps the head up to date. *)

(** The page's title, its description, and all else in the [<head>]. *)
module Head : sig
  (** Set the page title. *)
  val title : string -> unit

  (** What a search engine shows below the title. *)
  val description : string -> unit

  (** With [name] or with [property]: [Head.meta ~name:"robots" "noindex"], [Head.meta ~property:"og:title" "Foxes"]. *)
  val meta : ?name:string -> ?property:string -> string -> unit

  val link : rel:string -> ?attrs:(string * string) list -> string -> unit

  (** What search engines read, as JSON: [Head.json_ld {|{"@context":"https://schema.org","@type":"Product","name":"Sandpaw"}|}]. *)
  val json_ld : string -> unit

  (** The language of the page, as [<html lang>] has it: ["en"]. *)
  val lang : string -> unit

  (** {2 Several, or by signals} *)

  type tag =
    | Title of string
    | Meta of (string * string) list
    | Link of (string * string) list
    | Script of (string * string) list * string
    | Json_ld of string
    | Lang of string

  module Tag : sig
    val title : string -> tag
    val meta : ?name:string -> ?property:string -> string -> tag
    val link : rel:string -> ?attrs:(string * string) list -> string -> tag
    val script : ?attrs:(string * string) list -> ?body:string -> unit -> tag

    (** Nothing in it can end the [<script>] that it stands in. *)
    val json_ld : string -> tag

    val lang : string -> tag
  end

  (** Again when a signal changes that it reads: [Head.use (fun () -> [ Head.Tag.title (get name) ])]. *)
  val use : (unit -> tag list) -> unit

  (** {2 For whoever renders a page} *)

  (** What everybody has said so far, in the order in which they came. *)
  val sources : unit -> (int * tag list) list signal

  (** What is left of it, one for each {!tag_key}. *)
  val resolve : (int * tag list) list -> tag list

  val tag_key : tag -> string
  val resolved_lang : unit -> string option

  (** The tags of this render, for the [<head>]. *)
  val to_ssr : unit -> string
end

(** {1 Data}

    What a component shows and does not have itself. The server fetches it while it renders, and it is in the page: the browser does not ask
    for it again, until it is told to. *)

(** Data that a component loads. *)
module Data : sig
  type 'a t

  (** [string "/api/weather" ~fallback:"…" ()] is the text at an address. With [client_only] the server does not fetch it. *)
  val string : string -> ?fallback:string -> ?client_only:bool -> unit -> string t

  (** [model json "/api/fox" ~fallback ()] is a value whose JSON is there. If it cannot be read, the [fallback] stays. *)
  val model : 'a Json.t -> string -> ?client_only:bool -> fallback:'a -> unit -> 'a t

  (** What it is now, or the fallback. *)
  val value : 'a t -> 'a

  val loading : 'a t -> bool

  (** Ask for it anew. *)
  val refetch : 'a t -> unit

  (** With a decoder of your own. *)
  val resource : key:string -> ?client_only:bool -> fallback:'a -> decode:(string -> 'a) -> unit -> 'a t

  (** {2 With the code that fetches it}

      {!string} needs somebody at that address. Here the component says itself how the server comes by its data, and nothing else has to
      be written:

      {@ocaml skip[
        let weather = Data.local ("weather-" ^ city) ~fallback:"…" (Data.Server_only.fn (fun () -> Weather.of_city city))
        let view = <p onClick={Data.refetch weather}>{Data.value weather}</p>
      ]}

      {!refetch} asks the page that is open, by its own address, for this one value, and the server renders that page for it. So whoever may
      not see the page does not get its data either, and the code knows the same visitor and the same props.

      The name stands for one value of a page: make it of what the value depends on. The component has to be there when the server renders.

      The browser never gets that code, nor what only that code uses in this file: a key, a helper, a module. Where the ppx cannot tell, the
      build stops. *)

  module Server_only : sig
    type 'a t

    (** Whatever it gives goes to the browser, whether the page shows it or not. *)
    val fn : (unit -> 'a) -> 'a t
  end

  (** A text that the server fetches for this component. For local state, which only this browser has, use {!val:signal} instead. *)
  val local : string -> fallback:string -> string Server_only.t -> string t
  val model_local : 'a Json.t -> string -> fallback:'a -> 'a Server_only.t -> 'a t

  (**/**)

  (* what the ppx makes of them for the browser *)
  val local_client : string -> fallback:string -> string t
  val model_local_client : 'a Json.t -> string -> fallback:'a -> 'a t

  (**/**)

  (** {2 For whoever renders a page}

      [Fur_ssr] does all of this. *)

  (** One render. Nothing of it outlives this, and no other sees it, on whatever core or fiber that is. *)
  val with_context : (unit -> 'a) -> 'a

  (** [rendered render] is the HTML that [render] gives, with the data its components ask for: that is fetched when [render] is through, by
      their own code or by [source], and it runs again until nobody asks for anything new. With [~same:true] it renders the same view each
      time, and what that has asked for is told when it is there. *)
  val rendered : ?source:(string -> string option) -> ?same:bool -> (unit -> string) -> string

  (** The address of a page may ask for one of its values: the address without that, and the key of the value. *)
  val asked : string -> string * string option

  (** What the browser gets that has asked for it, once the page is rendered. Send it with [Cache-Control: no-store]. *)
  val answer : string -> [> `Json of int * string | `Text of int * string ]

  (** The value that a component of this render fetches itself. *)
  val fetch : string -> [ `Json of string | `Text of string ] option

  (** What the page takes along: by its key, JSON or a text. *)
  val seed : string -> string option

  val put_seed : string -> string -> unit
  val clear_seed : unit -> unit

  (** All of it, as JavaScript for a [<script>]. *)
  val to_script : unit -> string

  (** Who fetches what is not there: [f key tell]. *)
  val set_source : (string -> (string -> unit) -> unit) -> unit
end

(** One value per render, which on a server is one per request, and in a browser one for the page that is open. It is how a library has a singleton
    that two visitors never share: who is signed in, or a connection.

    {[
      let visitor : string Per_render.key = Per_render.key ()
      let greeting () = "Hello " ^ Per_render.get_or visitor (fun () -> "stranger")
    ]} *)
module Per_render : sig
  type 'a key

  (** Make it once, not in a function. *)
  val key : unit -> 'a key

  val get : 'a key -> 'a option
  val set : 'a key -> 'a -> unit
  val get_or : 'a key -> (unit -> 'a) -> 'a
end

(** {1 Pages}

    {[
      let shop =
        Router.make ~base:"/shop" ()
        |> Router.page "/" (fun () -> Home.make ())
        |> Router.page "/foxes/:name" (fun () -> Fox.make ~name:(param_or "name" "") ())
    ]}

    [fur routes] makes this from the files of a folder. In a browser a link to one of these is followed without loading a page. *)

(** The page, where the layout wants it. A layout within that one says for which part of the address it is, see {!val:Router.page}. *)
val outlet : ?within:string -> unit -> vnode

(** A parameter of the route, what [:name] stands for in this address: ["grün"] for [/tags/gr%C3%BCn]. In the rest of a page that takes any, ["*"], a slash parts two
    names, and one that belongs to a name stays [%2F]. *)
val param : string -> string option

(** The same, or else the second. *)
val param_or : string -> string -> string

(** Read the URL path of this page in a component, a layout or a page: ["/foxes/7"]. A nav highlights its active link with it: [class={if pathname () = "/about" then "here" else ""}]. *)
val pathname : unit -> string

(** Get a URL query parameter. Read it in any view, that of a page, a component or a form's handler: [query "page"] at [/foxes?page=2] is [Some "2"]. *)
val query : string -> string option

(** All of them, in their order. *)
val query_params : unit -> (string * string) list

(** A link within the app: [<a href={p "/tags/%s?page=%d" tag 2}>]. It knows where the app is mounted, and whatever is put in is escaped.
    For a page that the app does not have it raises [Failure]. *)
val p : ('a, unit, string) format -> 'a

(** A link to the page with this name, and its [:segments]. {!Url.with_query} adds a query. *)
val href : string -> (string * string) list -> string

(** A link to somewhere else, as it is. *)
val ext : ('a, unit, string) format -> 'a

(** Go to another page from code, as if a link had been clicked. *)
val navigate : string -> unit

(** Keep what a page shows in its address, so that it can be reloaded and sent to somebody: [readdress "/foxes?sort=age"] stays on the page, and
    {!query} follows. Going back leaves the page, as if there had been no other address. *)
val readdress : string -> unit

(** Return a 404: the markup that says that there is nothing here calls this as well. *)
val not_found : unit -> unit

(** {2 Instead of a page}

    What a component raises that cannot show what was asked for. *)

(** It is not there, or not for this visitor, which nobody can tell apart: the app's page for that, and a 404. *)
exception Missing

(** They may not, and this says why: a 403. *)
exception Forbidden of string

(** What was sent cannot be taken, and why, in the [field] if it has one: a 422. *)
exception Invalid of { field : string option; reason : string }

(** Pages and their patterns. [fur routes] makes a router of files, where [products/id_.mlx] is the dynamic route [/products/:id], and with it a typed function for each
    path, so a link to a page that does not exist does not compile. In a page {!param} has the segment, and {!p} makes a link that is checked. *)
module Router : sig
  type t
  type page = unit -> unit -> vnode

  (** With the path that the app is mounted at, and the page for whatever has none.
      @param fixed parts of an address and names of a query that hold as long as a page is there, as its language may: a link that changes one
        loads the next page *)
  val make : ?base:string -> ?fixed:string list -> ?not_found:page -> unit -> t

  (** The first that fits is taken. [:name] is one segment, and [*rest] at the end all that are left.
      @param apart whether a link there loads it, and a link from there loads the next one, because the server has something to say first: who may
        open it. Only its own query changes without that (default: [false])
      @param within the layouts between the one of the app and this page, the outermost first, each with the beginning of the pattern that it is for:
        [~within:[ ("/p/:pack", Pack.make); ("/p/:pack/settings", Settings.make) ]]. A layout shows what is in it with
        [outlet ~within:"/p/:pack" ()]. It stays, with all that has been done in it, from one of its pages to the next, as long as that part of
        the address is the same
      @param asked the deepest of these layouts of which the server says who may see it. A link into it loads the page, and one from a page in it to
        another does not *)
  val page : ?name:string -> ?apart:bool -> ?within:(string * page) list -> ?asked:string -> string -> page -> t -> t

  (** An address that the server answers in a way of its own, a form perhaps: a link there loads it. It stands before a {!val-page} that
      would take it as well, as [/products/new] before [/products/:id]. *)
  val elsewhere : string -> t -> t

  (** {2 Links} *)

  (** While somebody works on it, a path that no page has raises. A router without any pages takes every path. *)
  val path : t -> ('a, unit, string) format -> 'a
  val href : t -> string -> (string * string) list -> string

  (** Without the base. *)
  val build : t -> string -> (string * string) list -> string

  (** [at base pattern params], for the links that [fur routes] makes. *)
  val at : string -> string -> (string * string) list -> string

  val ext : ('a, unit, string) format -> 'a

  (** Whether a link on the page that is shown goes to a page of this app, and is followed without loading it. *)
  val handles : t -> string -> bool

  val base : t -> string
  val relativize : string -> string -> string
  val absolutize : string -> string -> string

  (** {2 Addresses in several languages}

      A page may be at [/about-us] and at [/ueber-uns]. Its pattern is one of them, and so are {!param} and {!current_path}: [read] makes that of a path
      as it was asked for, and [write] what a link says. Both get a whole plain path without its query, and leave one that is not theirs as it is. The
      server and the browser each set it once, at their start. *)

  type spelling = { read : string -> string; write : string -> string }

  val spelling : spelling ref

  (** {2 The one of this render} *)

  val current : unit -> t
  val param : string -> string option
  val param_or : string -> string -> string
  val current_path : t -> string
  val query_params : t -> (string * string) list
  val outlet : ?within:string -> t -> vnode
  val navigate : string -> unit

  (** The address has changed, and somebody else has done it. *)
  val sync_path : string -> unit

  val mark_not_found : unit -> unit

  (** {2 For whoever renders a page} *)

  (** The same pages, with an address of its own. *)
  val clone_for_render : t -> t

  (** The same, for one render, with a page that somebody else has drawn already: it comes before all others. *)
  val with_page : ?within:(string * page) list -> string -> page -> t -> t

  (** Its page for what is not there. *)
  val not_found : t -> page option

  val activate : t -> unit

  (** The path, with its query. *)
  val set_path : t -> string -> unit

  (** For a page that another router has found. *)
  val set_params : t -> (string * string) list -> unit

  (** Its [not_found] page from now on, whatever the address is. *)
  val render_missing : t -> unit

  (** Whether that is what it has rendered. *)
  val rendered_not_found : t -> bool

  val parse_query : string -> (string * string) list
end

(** The patterns of {!Router}, by themselves. *)
module Matcher : sig
  (** The names as they are meant, without the escapes of an address. *)
  type params = (string * string) list

  val segments : string -> string list
  val match_one : pattern:string -> string -> params option
  val find : (string * 'a) list -> string -> ('a * params) option
  val param : params -> string -> string option
end

(** {1 Forms and messages}

    What a server says to the next page. It has to tell Fur how, with a [set_provider]. *)

(** The CSRF token of a form as a hidden field. It shows the server that the form is one of the app's. A [<form method="post">] in a [.mlx] has it by
    itself, so this is for a form that is built in another way. *)
val csrf_field : unit -> vnode

(** The flash message, what the page before had to say: ["Saved"]. It is there once. *)
val flash : unit -> string option

(** The same, for what went wrong. *)
val alert : unit -> string option

module Flash : sig
  (** How to take ["flash"] or ["alert"] from what is kept for this visitor. *)
  val set_provider : (string -> string option) -> unit

  (**/**)

  val seed_key : string
  val alert_seed_key : string
end

module Csrf : sig
  (** ["_csrf_token"] *)
  val field_name : string

  val token : unit -> string option

  (** The token of the request that is being answered. *)
  val set_provider : (unit -> string option) -> unit

  val field : unit -> vnode

  (**/**)

  (** The children of a form with these attributes, with the field in front if it posts to an address of the app. A form that posts to another place
      does not get the token, and one that has the field keeps it. It is what a [<form>] in a [.mlx] is made with. *)
  val within : attr list -> vnode list -> vnode list

  (**/**)

  val seed_key : string
end

(** {1 The document}

    The one function of an app that writes [<html>]:

    {@ocaml mlx[
      let document (ctx : Doc.ctx) =
        <html lang={Doc.lang ctx}>
          {Doc.head ctx}
          <body>
            <div id="app">{Doc.outlet ctx}</div>
            {Doc.scripts ctx}
          </body>
        </html>
    ]} *)

module Doc : sig
  (** [script] is the address of the JavaScript that the page boots, or [""]. *)
  type ctx = { head : string; lang : string; data : string; body : string; styles : string; script : string }

  (** The [<head>], with what the components have said. *)
  val head : ctx -> vnode

  (** What they have said the language is, or else [default], ["en"]. *)
  val lang : ?default:string -> ctx -> string

  (** What the app has rendered. The browser takes over the element with the id [app], so nothing else may be in that. *)
  val outlet : ctx -> vnode

  (** The JavaScript of the page, and its data. An app without any has nothing here, but for a page with an island. *)
  val scripts : ctx -> vnode

  (** The styles of the components, for a [<style>] in the [<head>]. *)
  val styles : ctx -> vnode

  (** What components that have just been rendered have said, with their HTML. Call it in the same {!Data.with_context}. [head] comes
      behind theirs, and [styles] is CSS. If that is what [fur styles] has made, a page without a [script] has only the styles of what stands on it and of what its
      islands can show: of a component the rules for classes that its elements have. A class that a script of your own gives to an element later has its rule in the
      stylesheet of the site, or in an attribute, as in [.menu[data-open]]. *)
  val around : ?head:string -> ?styles:string -> ?script:string -> string -> ctx
end

(** An app at a path of a site. A server and a browser take the one that the address belongs to. *)
module Mount : sig
  type t = {
    base : string;
    root : unit -> unit -> vnode;  (** the layout, with its {!outlet} *)
    router : Router.t;
    document : Doc.ctx -> vnode;
    app : string;  (** its name, for the address of its JavaScript *)
    static : bool;  (** it has none, only islands *)
  }

  (** [/_apps/<app>/main.js], or [""]. *)
  val script : t -> string

  val of_path : t list -> string -> t option
end

(** {1 Islands}

    A page that is HTML and nothing else, but for a part of it that lives. The browser gets the JavaScript of that part, and a page
    without any gets none.

    {@ocaml skip[
      (* oracle.mlx: a component whose props are a record *)
      type t = { deck : string list }
      let make props () = …
      let island = Island.v __FILE__ json make

      (* in a page *)
      <Oracle.island deck={cards} />
    ]} *)

module Island : sig
  type 'p t

  (** [v __FILE__ json make]: its name is that of the file, and [json] brings the props into the browser. *)
  val v : string -> 'p Json.t -> ('p -> unit -> unit -> vnode) -> 'p t

  (** One without props. *)
  val plain : string -> (unit -> unit -> vnode) -> unit t

  (** What [<Oracle.island …/>] is. *)
  val render : 'p t -> 'p -> vnode

  val name : 'p t -> string

  type packed = Packed : 'p t -> packed

  (** For [Fur_islands.start], which the browser calls with all that there are. *)
  val pack : 'p t -> packed

  (** Where Fur expects that JavaScript: ["/_apps/fur_islands/main.js"]. *)
  val script : string

  (** Whether this render has one. *)
  val used : unit -> bool

  (**/**)

  val view : 'p t -> 'p -> vnode
  val decode : 'p t -> string -> ('p, string) result
end

(** {1 Another page than that of a browser} *)

(** The elements of a page, by which {!Reconcile} makes and changes them. *)
module type BACKEND = sig
  type node

  val create_text : string -> node
  val create_element : string -> node

  (** [svg], and all that is in it. *)
  val create_svg_element : string -> node

  (** Whether its children are drawn: it is of SVG, and no [foreignObject]. *)
  val svg_parent : node -> bool

  val get_text : node -> string
  val set_text : node -> string -> unit
  val get_attr : node -> string -> string option
  val set_attr : node -> string -> string -> unit
  val remove_attr : node -> string -> unit

  (** ["value"] and ["checked"], which a visitor changes, too. Checked is anything but [""]. *)
  val set_prop : node -> string -> string -> unit

  val get_prop : node -> string -> string

  (** [insert_before parent node before]: before this one, or at the end. *)
  val insert_before : node -> node -> node option -> unit

  (** The first is the parent. *)
  val remove : node -> node -> unit

  val parent : node -> node option

  (** Call what is in the ref when it is called. *)
  val listen : node -> string -> (unit -> unit) ref -> unit

  val first_child : node -> node option

  (** The one behind it, with the same parent. *)
  val next : node -> node option

  (** In small letters. [None] for a text. *)
  val node_tag : node -> string option

  val is_text : node -> bool
end

module Reconcile : functor (B : BACKEND) -> sig
  (** Takes over what is in an element, or fills it if it is empty, and keeps it up to date. *)
  val mount_root : B.node -> (unit -> vnode) -> unit

  (** The same, and gives what ends it, with everything in it. *)
  val mount_root_disposable : B.node -> (unit -> vnode) -> unit -> unit
end

(** {1 For whoever starts a page} *)

(** [Fur_csr] sets it in a browser. A test may, too. *)
val is_browser : bool ref

(** Runs what {!on_mount} has collected. *)
val flush_mounts : unit -> unit

val sync_path : string -> unit
