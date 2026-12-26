(** The pages of an app, for a server.

    [handler ~mounts target] takes the path of a request, with its query. [None] says that it belongs to no app. Otherwise it is the page, which is rendered when it is
    called:

    - with a 200, or with a 404 if the app has no such page, or the page raises {!Fur.Missing};
    - in a context of its own, so any number may be rendered at the same time, on all cores;
    - once, if no component asks for data. Otherwise that is fetched, and it is rendered again.

    A browser asks for a single value of a page, too, see {!Fur.Data.local}. Then that is the answer, as JSON or as a text, or a 404.

    [styles] is CSS for the document, [head_extra] comes behind what the components say for the [<head>], and [source] has the values of {!Fur.Data.string} and
    {!Fur.Data.model} by their address.

    [drawing app draw] is around each time that a page is drawn, and gives back what [draw ()] does. What a page asks for is fetched in between, outside of it. So
    a library that reads a database can tell a component, which runs in the browser as well, from the server's own code. *)
val handler :
  ?styles:string -> ?head_extra:string -> ?source:(string -> string option) -> ?drawing:(Fur.Mount.t -> (unit -> string) -> string) -> mounts:Fur.Mount.t list ->
  string -> (unit -> [> `Html of int * string | `Json of int * string | `Text of int * string ]) option
