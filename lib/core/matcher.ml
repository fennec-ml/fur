(* A path with holes, as a page declares it. *)

type step = Name of string | One of string | Rest of string
type t = step list
type params = (string * string) list

(* Whether a name is a hole is seen in the pattern as it was written: %3A is a colon that only stands there. *)
let of_string pattern =
  let called name = String.sub name 1 (String.length name - 1) in
  let rec steps = function
    | [] -> []
    | [ "*" ] -> [ Rest "*" ]
    | [ name ] when name.[0] = '*' -> [ Rest (called name) ]
    | name :: after when name.[0] = ':' -> One (called name) :: steps after
    | name :: after -> List.map (fun name -> Name name) (Path.split (Path.plain ("/" ^ name))) @ steps after
  in
  steps (Path.split pattern)

let meant name = if String.contains name '%' then Path.utf_8 (Path.decode name) else name

let taken ~rest pattern names =
  let rec go values pattern names =
    match (pattern, names) with
    | [], [] -> Some (List.rev values)
    | [ Rest called ], names -> Some (List.rev ((called, String.concat "/" (List.map rest names)) :: values))
    | One called :: pattern, name :: names -> go ((called, meant name) :: values) pattern names
    | Name this :: pattern, name :: names when String.equal this name -> go values pattern names
    | _ -> None
  in
  go [] pattern names

let read = taken ~rest:(fun name -> if String.contains name '%' then String.concat "%2F" (String.split_on_char '/' (meant name)) else name)

let fill pattern values =
  let value called =
    match List.assoc_opt called values with
    | Some value -> value
    | None -> invalid_arg (String.concat "" [ "a link needs a value for \""; called; "\"" ])
  in
  Path.of_names
    (List.concat_map (function Name name -> [ Path.decode name ] | One called -> [ value called ] | Rest called -> String.split_on_char '/' (value called)) pattern)

let spread pattern path = Option.map (fill pattern) (taken ~rest:meant pattern (Path.split path))

let segments = Path.split

(* the documented invariant for ANY path: splitting yields only non-empty segments (so leading,
   trailing, and doubled slashes never produce an empty segment that would corrupt matching). *)
(* a table, not a let%prop: fur's core ships to the browser, and the property runtime's qcheck-core
   drags unix.cma (force-linked) into every client bundle *)
let%test "segments are always non-empty" =
  List.for_all
    (fun path -> List.for_all (fun seg -> seg <> "") (segments path))
    [ ""; "/"; "//"; "///"; "a"; "/a"; "a/"; "/a/"; "//a//b//"; "/a/b/c"; "?"; "/?x=1"; "/a?b"; "/#f"; "/a/#/b"; " "; "/ /"; "/é/日本" ]

let match_one ~pattern path : params option = read (of_string pattern) (segments path)

let%test "root" =
  match_one ~pattern:"/" "/" = Some []

let%test "exact" =
  match_one ~pattern:"/about" "/about" = Some []

let%test "named param" =
  match_one ~pattern:"/users/:id" "/users/42" = Some [("id","42")]

let%test "two params" =
  match_one ~pattern:"/p/:a/:b" "/p/x/y" = Some [("a","x");("b","y")]

let%test "catch-all" =
  match_one ~pattern:"/files/*" "/files/a/b" = Some [("*","a/b")]

let%test "no match (len)" =
  match_one ~pattern:"/users/:id" "/users" = None

let%test "no match (lit)" =
  match_one ~pattern:"/a" "/b" = None

let%test "trailing slash normalizes" =
  match_one ~pattern:"/about" "/about/" = Some []

let find routes path = List.find_map (fun (pattern, v) -> Option.map (fun params -> (v, params)) (match_one ~pattern path)) routes

let%test "find first-match" =
  let table = [("/", `Home); ("/products", `List); ("/products/:id", `Show)] in
  find table "/products" = Some (`List, [])

let%test "find param" =
  let table = [("/", `Home); ("/products", `List); ("/products/:id", `Show)] in
  find table "/products/7" = Some (`Show, [("id","7")])

let param (params : params) name = List.assoc_opt name params

let%test "param accessor" =
  param [("id","7")] "id" = Some "7"

let%fixture shown = function None -> "none" | Some values -> String.concat ", " (List.map (fun (called, value) -> Printf.sprintf "%s=%S" called value) values)

let%test_unit "a name reaches whoever reads it as it is meant, also with a slash in it" =
  let reads pattern path expected = Hunt_unit.check_eq (pattern ^ " of " ^ path) ~show:shown ~expected ~got:(read (of_string pattern) (Path.split (Path.plain path))) in
  reads "/users/:id" "/users/42" (Some [ ("id", "42") ]);
  reads "/users/:id" "/users" None;
  reads "/users/:id" "/users/42/x" None;
  reads "/p/:pack/b/:board" "/p/a%20b/b/%C3%A9" (Some [ ("pack", "a b"); ("board", "\195\169") ]);
  reads "/tags/:tag" "/tags/AC%2FDC" (Some [ ("tag", "AC/DC") ]);
  reads "/tags/:tag" "/tags/%2e%2E%2fetc" (Some [ ("tag", "../etc") ]);
  reads "/tags/:tag" "/tags/%ff" (Some [ ("tag", "\239\191\189") ]);
  reads "/tags/:tag" "/tags/100%25" (Some [ ("tag", "100%") ]);
  reads "/tags/:tag" "/tags/%2561" (Some [ ("tag", "%61") ]);
  reads "/tags/gr\195\188n" "/tags/gr%c3%bcn" (Some []);
  reads "/files/*rest" "/files" (Some [ ("rest", "") ]);
  reads "/files/*rest" "/files/a%20b/c.txt" (Some [ ("rest", "a b/c.txt") ]);
  reads "/files/*rest" "/files/private%2Fx/100%25" (Some [ ("rest", "private%2Fx/100%") ]);
  reads "/*" "/a/b" (Some [ ("*", "a/b") ]);
  reads "/%3Aid" "/7" None;
  reads "/%3Aid" "/:id" (Some []);
  reads "/%2A" "/a" None

let%test_unit "a link that is made of names leads back to them" =
  let fills pattern values expected = Hunt_unit.check_eq pattern ~show:Fun.id ~expected ~got:(fill (of_string pattern) values) in
  fills "/tags/:tag" [ ("tag", "AC/DC") ] "/tags/AC%2FDC";
  fills "/tags/:tag/x" [ ("tag", "50% off?") ] "/tags/50%25%20off%3F/x";
  fills "/tags/:tag" [ ("tag", "") ] "/tags";
  fills "/files/*rest" [ ("rest", "a b/c") ] "/files/a%20b/c";
  fills "/" [] "/";
  Hunt_unit.check "a hole without a value"
    (match fill (of_string "/tags/:tag") [] with _ -> false | exception Invalid_argument why -> Hunt_unit.contains why {|"tag"|})

let%prop "whatever the names are, the link that is made of them is read as them, and its path has them" [@count 2000] =
  let open Hunt_prop in
  let sign = Gen.oneof_list [ "a"; "/"; "%"; "."; ":"; "*"; "?"; "#"; " "; "2F"; "\195\188"; "\\"; "+"; ";" ] in
  let name = Gen.(map (fun name -> if Path.is_name name then name else "a") (map (String.concat "") (list_size (int_range 1 5) sign))) in
  forall ~print:Print.(triple string string (list string)) Gen.(triple name name (list_size (int_range 0 3) name)) @@ fun (tag, page, rest) ->
  let pattern = of_string "/t/:tag/:page/*rest" and whole = List.filter Path.is_name (List.concat_map (String.split_on_char '/') rest) in
  let path = fill pattern [ ("tag", tag); ("page", page); ("rest", String.concat "/" rest) ] in
  Path.plain path = path
  && read pattern (Path.split path) = Some [ ("tag", tag); ("page", page); ("rest", String.concat "/" whole) ]
