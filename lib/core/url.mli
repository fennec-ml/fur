(** Paths, queries and links with query parameters, the same on both sides.

    {@ocaml mlx[
      let next ~words ~page () =
        let address = Url.with_query "/search" [ ("q", words); ("page", string_of_int page) ] in
        <a href={address}>More</a>
      let back here = "/login?next=" ^ Url.encode here
    ]} *)

(** For a name in a path, or a value in a query: everything but letters, digits and [-._~] is escaped. *)
val encode : string -> string

(** Back from there, with [+] as a space. What is no escape stays, and U+FFFD stands for bytes that are no UTF-8. *)
val decode : string -> string

(** ["k=v&…"]. A pair whose value is [""] is left out, so what nobody has chosen does not stand in the address. *)
val query : (string * string) list -> string

(** Builds a link with query parameters, or the path alone if nothing is left of that. *)
val with_query : string -> (string * string) list -> string

(** The pairs of a query without its [?]. A name alone has the value [""]. *)
val parse : string -> (string * string) list

(** The one form of a path, however somebody wrote it: a slash at the beginning and none at the end, no empty name, [.] and [..]
    resolved, and escaped only what has to be. Two paths are the same if these are:
    {[ let () = assert (Url.plain "//tags/./gr\195\188n/" = "/tags/gr%C3%BCn") ]} *)
val plain : string -> string

(** Whether a plain path is this one or below it: ["/admin"] covers ["/admin/users"], and not ["/administrator"]. *)
val covers : string -> string -> bool
