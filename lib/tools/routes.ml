type segment = Literal of string | Param of string | Rest of string
type page = { file : string; segments : segment list }

(* the underscores make a parameter a name that a module can have *)
let segment name =
  let without n = String.sub name 0 (String.length name - n) in
  if String.ends_with ~suffix:"__" name && String.length name > 2 then Rest (without 2)
  else if String.ends_with ~suffix:"_" name && String.length name > 1 then Param (without 1)
  else Literal (String.map (function '_' -> '-' | c -> c) name)

let not_found = "not_found.mlx"

let segments file =
  if file = "main.mlx" || file = not_found || Filename.basename file = "layout.mlx" || not (Filename.check_suffix file ".mlx") then None
  else
    match List.rev (String.split_on_char '/' (Filename.chop_suffix file ".mlx")) with
    | "index" :: folders -> Some (List.rev_map segment folders)
    | names -> Some (List.rev_map segment names)

let pattern segments = "/" ^ String.concat "/" (List.map (function Literal s -> s | Param p -> ":" ^ p | Rest _ -> "*") segments)

let keywords =
  [ "and"; "as"; "assert"; "asr"; "begin"; "class"; "constraint"; "do"; "done"; "downto"; "else"; "end"; "exception"; "external"; "false"; "for";
    "fun"; "function"; "functor"; "if"; "in"; "include"; "inherit"; "initializer"; "land"; "lazy"; "let"; "lor"; "lsl"; "lsr"; "lxor"; "match";
    "method"; "mod"; "module"; "mutable"; "new"; "nonrec"; "object"; "of"; "open"; "or"; "private"; "rec"; "sig"; "struct"; "then"; "to"; "true";
    "try"; "type"; "val"; "virtual"; "when"; "while"; "with" ]

(* a name that OCaml takes for a value: /new is [new_], /404 is [_404], /About-us is [about_us] *)
let value name =
  let name = String.map (function ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '\'') as c -> c | _ -> '_') name in
  if List.mem name keywords then name ^ "_"
  else match name.[0] with '0' .. '9' | '\'' -> "_" ^ name | _ -> String.uncapitalize_ascii name

let name = function
  | [] -> "root"
  | segments -> value (String.concat "_" (List.map (function Literal s | Param s | Rest s -> s) segments))

(* in the order in which they are asked, if each has a path of its own *)
let in_order pages =
  let once what key =
    let seen = Hashtbl.create 16 in
    List.iter
      (fun page ->
        let k = key page.segments in
        match Hashtbl.find_opt seen k with
        | Some other -> failwith (Printf.sprintf "%s and %s have the same %s. Keep one of them." other page.file what)
        | None -> Hashtbl.add seen k page.file)
      pages
  in
  let rank = function Literal _ -> 0 | Param _ -> 1 | Rest _ -> 2 in
  List.iter
    (fun page ->
      if List.exists (function Rest _ -> true | _ -> false) (match List.rev page.segments with [] -> [] | _ :: before -> before) then
        failwith (Printf.sprintf "%s: nothing can follow a rest, it takes all there is." page.file))
    pages;
  (* what a parameter is called makes no other path *)
  once "path" (fun segments -> pattern (List.map (function Param _ -> Param "" | s -> s) segments));
  once "name in Paths" name;
  List.stable_sort (fun a b -> compare (List.map rank a.segments) (List.map rank b.segments)) pages

let pages app = in_order (List.filter_map (fun file -> Option.map (fun segments -> { file; segments }) (segments file)) (Files.mlx app))

let%fixture app files f = Hunt_unit.with_files (List.map (fun file -> (file, "")) files) f
let%fixture routes files = app files (fun app -> List.map (fun page -> (pattern page.segments, page.file)) (pages app))

let%test "a file is its path" =
  routes [ "index.mlx"; "about.mlx"; "docs/index.mlx"; "docs/intro.mlx"; "about_us.mlx"; "main.mlx"; "layout.mlx"; "docs/layout.mlx"; "not_found.mlx"; "notes.md" ]
  = [ ("/", "index.mlx"); ("/about", "about.mlx"); ("/about-us", "about_us.mlx"); ("/docs", "docs/index.mlx"); ("/docs/intro", "docs/intro.mlx") ]

let%test "a name is asked before a parameter, and that before a rest" =
  routes [ "products/id_.mlx"; "products/new.mlx"; "docs/rest__.mlx"; "docs/api/rest__.mlx"; "docs/intro.mlx"; "lang_/rest__.mlx" ]
  = [ ("/docs/intro", "docs/intro.mlx"); ("/products/new", "products/new.mlx"); ("/docs/api/*", "docs/api/rest__.mlx");
      ("/products/:id", "products/id_.mlx"); ("/docs/*", "docs/rest__.mlx"); ("/:lang/*", "lang_/rest__.mlx") ]

let%fixture refused files = match routes files with _ -> "" | exception Failure why -> why

let%test "two pages of one path are refused, and so is a page behind a rest" =
  refused [ "docs.mlx"; "docs/index.mlx" ] = "docs/index.mlx and docs.mlx have the same path. Keep one of them."
  && refused [ "id_.mlx"; "slug_.mlx" ] = "id_.mlx and slug_.mlx have the same path. Keep one of them."
  && refused [ "a_b.mlx"; "a/b.mlx" ] = "a/b.mlx and a_b.mlx have the same name in Paths. Keep one of them."
  && Hunt_unit.contains (refused [ "rest__/x.mlx" ]) "nothing can follow a rest"

let layouts files file =
  let rec below before = function
    | [] | [ _ ] -> []
    | folder :: rest ->
      let here = before @ [ folder ] in
      let layout = String.concat "/" (here @ [ "layout.mlx" ]) in
      (if List.mem layout files then [ (pattern (List.map segment here), layout) ] else []) @ below here rest
  in
  below [] (String.split_on_char '/' file)

let%test "between the layout of the app and a page are those of its folders" =
  let files = [ "layout.mlx"; "p/pack_/layout.mlx"; "p/pack_/settings/layout.mlx"; "p/index.mlx" ] in
  layouts files "p/index.mlx" = [] && layouts files "about.mlx" = [] && layouts files "p/pack_/settings.mlx" = [ ("/p/:pack", "p/pack_/layout.mlx") ]
  && layouts files "p/pack_/settings/plan.mlx" = [ ("/p/:pack", "p/pack_/layout.mlx"); ("/p/:pack/settings", "p/pack_/settings/layout.mlx") ]

let is_static app =
  let main = Filename.concat app "main.mlx" in
  Sys.file_exists main && List.exists (String.starts_with ~prefix:"let static = true") (String.split_on_char '\n' (Files.read main))

let%test "an app is static only by a line of its own" =
  let static main = Hunt_unit.with_files [ ("main.mlx", main) ] is_static in
  static "let base = \"\"\nlet static = true" && (not (static "let base = \"\"")) && not (static "let f () =\n  let static = true in ()")

(* as dune calls the module of a file: Products.Id_ *)
let module_ file = String.concat "." (List.map String.capitalize_ascii (String.split_on_char '/' (Filename.chop_suffix file ".mlx")))

(* the folder of the app has its name, also from inside of it *)
let app_name app = match Filename.basename app with "." -> Filename.basename (Sys.getcwd ()) | name -> name

let write ~app ~into =
  let pages = pages app in
  let not_found = if Sys.file_exists (Filename.concat app not_found) then " ~not_found:Not_found.make" else "" in
  let files = Files.mlx app in
  let route page =
    let within = List.map (fun (part, layout) -> Printf.sprintf "(%S, %s.make)" part (module_ layout)) (layouts files page.file) in
    Printf.sprintf "  |> Router.page%s %S %s.make\n" (if within = [] then "" else " ~within:[ " ^ String.concat "; " within ^ " ]") (pattern page.segments) (module_ page.file)
  in
  let path page =
    let holes = List.filter_map (function Literal _ -> None | Param p -> Some (p, value p) | Rest r -> Some ("*", value r)) page.segments in
    Printf.sprintf "let %s %s = Router.at Main.base %S [%s]\n" (name page.segments)
      (if holes = [] then "()" else String.concat " " (List.map (fun (_, hole) -> "~" ^ hole) holes))
      (pattern page.segments)
      (String.concat "; " (List.map (fun (hole, value) -> Printf.sprintf "(%S, %s)" hole value) holes))
  in
  let made = "(* Made of the files of this app. *)\nmodule Router = Fur.Router\n" in
  Files.write (Filename.concat into "routes.ml")
    (Printf.sprintf
       "%slet base = Main.base\n\
        let template = Main.template\n\
        let router =\n\
       \  Router.make ~base%s ()\n\
        %slet mount : Fur.Mount.t = { base; root = Layout.make; router; document = template; app = %S; static = %b }\n"
       made not_found
       (String.concat "" (List.map route pages))
       (app_name app) (is_static app));
  Files.write (Filename.concat into "paths.ml") (made ^ String.concat "" (List.map path pages))

let%test "what is written for an app" =
  Hunt_unit.with_files
    [ ("shop/main.mlx", "let base = \"\"\nlet static = true\n"); ("shop/layout.mlx", ""); ("shop/index.mlx", ""); ("shop/new.mlx", "");
      ("shop/products/id_.mlx", ""); ("shop/docs/rest__.mlx", ""); ("shop/docs/layout.mlx", ""); ("shop/not_found.mlx", "") ]
  @@ fun folder ->
  let app = Filename.concat folder "shop" in
  write ~app ~into:app;
  let routes = Files.read (Filename.concat app "routes.ml") and paths = Files.read (Filename.concat app "paths.ml") in
  Hunt_unit.contains routes "Router.make ~base ~not_found:Not_found.make ()" && Hunt_unit.contains routes "|> Router.page \"/products/:id\" Products.Id_.make"
  && Hunt_unit.contains routes "|> Router.page ~within:[ (\"/docs\", Docs.Layout.make) ] \"/docs/*\" Docs.Rest__.make"
  && Hunt_unit.contains routes "app = \"shop\"; static = true"
  && Hunt_unit.contains paths "let root () = Router.at Main.base \"/\" []\n" && Hunt_unit.contains paths "let new_ () = "
  && Hunt_unit.contains paths "let products_id ~id = Router.at Main.base \"/products/:id\" [(\"id\", id)]\n"
  && Hunt_unit.contains paths "let docs_rest ~rest = Router.at Main.base \"/docs/*\" [(\"*\", rest)]\n"
