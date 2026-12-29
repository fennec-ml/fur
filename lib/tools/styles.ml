let find_from text from part =
  let n = String.length part and last = String.length text in
  let rec at k i = k = n || (text.[i + k] = part.[k] && at (k + 1) i) in
  let rec go i = if i + n > last then None else if at 0 i then Some i else go (i + 1) in
  go from

let next_that_is_not is text from =
  let n = String.length text in
  let rec go i = if i < n && is text.[i] then go (i + 1) else i in
  go from

let is_blank c = c = ' ' || c = '\n' || c = '\t' || c = '\r'
let slice text from until = String.sub text from (until - from)

(* ---- in the source ---- *)

let in_source source =
  let n = String.length source in
  let rec skip is i = if i < n && is source.[i] then skip is (i + 1) else i in
  let rec go from found =
    match find_from source from "[%%style" with
    | None -> List.rev found
    | Some at -> (
      let brace = skip is_blank (at + 8) in
      let bar = skip (fun c -> (c >= 'a' && c <= 'z') || c = '_') (brace + 1) in
      if bar < n && source.[brace] = '{' && source.[bar] = '|' then
        match find_from source (bar + 1) ("|" ^ slice source (brace + 1) bar ^ "}") with
        | Some close -> go close ((bar + 1, slice source (bar + 1) close) :: found)
        | None -> List.rev found
      else go (at + 8) found)
  in
  go 0 []

let%test "all styles of a file are of one scope, and each is known by its place" =
  let source = "let a = 1\n[%%style {css|.a { b: c }|css}]\n[%%style\n  {|.d { e: f }|}]\n" in
  List.map (fun (at, css) -> (css, String.sub source at (String.length css))) (in_source source) = [ (".a { b: c }", ".a { b: c }"); (".d { e: f }", ".d { e: f }") ]
  && in_source "[%%style \"no\"] [%%style {css| open" = []

(* It stands in each selector and at each element, so it is short, and it begins with a letter, so that a selector needs no quotes for it *)
let scope styles =
  let digest = Digest.string (String.concat "\n" styles) in
  String.init 6 (fun i -> let from = if i = 0 then 26 else 36 in "abcdefghijklmnopqrstuvwxyz0123456789".[String.get_uint16_be digest (2 * i) mod from])

let%test "a scope is a name" =
  let scopes = List.init 500 (fun i -> scope [ string_of_int i ]) in
  List.length (List.sort_uniq compare scopes) = 500 && List.for_all (fun s -> String.length s = 6 && s.[0] >= 'a' && s.[0] <= 'z') scopes

(* ---- as much of CSS as it takes to find the selectors ---- *)

let rec after_string css quote i =
  if i >= String.length css then i else if css.[i] = '\\' then after_string css quote (i + 2) else if css.[i] = quote then i + 1 else after_string css quote (i + 1)

(* the first of these characters from [i] on that is in no string and no brackets, or the end *)
let rec next css is i =
  if i >= String.length css then String.length css
  else
    match css.[i] with
    | '\\' -> next css is (i + 2)
    | ('"' | '\'') as quote -> next css is (after_string css quote (i + 1))
    | c when is c -> i
    | '(' -> next css is (next css (( = ) ')') (i + 1) + 1)
    | '[' -> next css is (next css (( = ) ']') (i + 1) + 1)
    | '{' -> next css is (next css (( = ) '}') (i + 1) + 1)
    | _ -> next css is (i + 1)

let without_comments css =
  let b = Buffer.create (String.length css) in
  let rec go i =
    if i < String.length css then
      match css.[i] with
      | ('"' | '\'') as quote ->
        let close = min (String.length css) (after_string css quote (i + 1)) in
        Buffer.add_string b (slice css i close);
        go close
      | '/' when i + 1 < String.length css && css.[i + 1] = '*' -> Option.iter (fun close -> go (close + 2)) (find_from css (i + 2) "*/")
      | c -> Buffer.add_char b c; go (i + 1)
  in
  go 0;
  Buffer.contents b

(* The same without what only a reader needs. Blanks stay where they may mean something: between the parts of a selector or a value, and around the signs of a sum *)
let compact css =
  let n = String.length css in
  let b = Buffer.create n in
  let last back = let at = Buffer.length b - 1 - back in if at < 0 then ' ' else Buffer.nth b at in
  let glued = function '{' | '}' | ';' | ',' | ':' | '(' | '>' | ' ' -> true | _ -> false in
  let is_zero_alone () = last 0 = '0' && (match last 1 with ' ' | ':' | ',' | '(' -> true | '-' -> List.mem (last 2) [ ' '; ':'; ','; '(' ] | _ -> false) in
  let without_last () = Buffer.truncate b (Buffer.length b - 1) in
  let rec go i blank =
    if i < n then
      match css.[i] with
      | c when is_blank c -> go (i + 1) true
      | '{' | '}' | ';' | ',' | ')' | '>' as c ->
        if c = '}' && last 0 = ';' then without_last ();
        Buffer.add_char b c;
        go (i + 1) false
      | c ->
        if blank && not (glued (last 0)) then Buffer.add_char b ' ';
        let stop = match c with '"' | '\'' -> min n (after_string css c (i + 1)) | '\\' -> min n (i + 2) | _ -> i + 1 in
        if c = '.' && is_zero_alone () && stop < n && css.[stop] >= '0' && css.[stop] <= '9' then without_last ();
        Buffer.add_string b (slice css i stop);
        go stop false
  in
  go 0 false;
  Buffer.contents b

let%test "blanks that mean nothing go, and the last semicolon" =
  compact ".a , .b > p {\n  color : red;\n  margin: 0 auto;\n}\n@media (min-width: 60rem) { .c { d: e; } }" = ".a,.b>p{color :red;margin:0 auto}@media (min-width:60rem){.c{d:e}}"

let%test "those that mean something stay" =
  List.for_all (fun css -> compact css = css || (print_endline (compact css); false))
    [ ".a .b :hover{c:d}"; ".a{width:calc(1px + 2px - var(--a,3px))}"; {|.a::before{content:" ; { 0.5 "}|}; ".a{margin:-1px 0 .5rem}"; ".x-0.y{b:c}"; {|.a\26 b{c:d}|}; "@media screen and (hover){.a{b:c!important}}" ]

let%test "a number needs no zero before its point" = compact ".a { opacity: 0.5; margin: -0.5em 10.5px; transition: all 0.2s cubic-bezier(0.3, 0.1, 0, 1) }" = ".a{opacity:.5;margin:-.5em 10.5px;transition:all .2s cubic-bezier(.3,.1,0,1)}"
let%prop "it has nothing left to do the second time, whatever the text" = fun (css : string) -> let once = compact css in String.length once <= String.length css && String.length (compact once) <= String.length once

(* [(".a, .b", Some "color: red")], and [("@import …;", None)] for what has no braces *)
let rules css =
  let n = String.length css in
  let rec go i found =
    let stop = next css (function '{' | ';' | '}' -> true | _ -> false) i in
    if stop >= n then List.rev found
    else
      match css.[stop] with
      | ';' -> go (stop + 1) ((String.trim (slice css i (stop + 1)), None) :: found)
      | '{' ->
        let close = next css (( = ) '}') (stop + 1) in
        go (close + 1) ((String.trim (slice css i stop), Some (slice css (stop + 1) close)) :: found)
      | _ -> go (stop + 1) found
  in
  go 0 []

let selectors list =
  let rec go i =
    let comma = next list (( = ) ',') i in
    String.trim (slice list i comma) :: (if comma < String.length list then go (comma + 1) else [])
  in
  go 0

(* the attribute stands before a pseudo-element, behind it no selector goes on; four of them have a single colon *)
let scoped_selector ~scope selector =
  let n = String.length selector in
  let rec pseudo_element i =
    let colon = next selector (( = ) ':') i in
    let is name = String.starts_with ~prefix:name (slice selector colon n) in
    if colon >= n then n else if List.exists is [ "::"; ":before"; ":after"; ":first-line"; ":first-letter" ] then colon else pseudo_element (colon + 1)
  in
  let at = pseudo_element 0 in
  Printf.sprintf "%s[data-fur=%s]%s" (slice selector 0 at) scope (slice selector at n)

let at_rules_of_rules = [ "@media"; "@supports"; "@container"; "@layer"; "@scope"; "@starting-style" ]

let name_of_rule head = String.lowercase_ascii (slice head 0 (next head (fun c -> is_blank c || c = '(') 0))
let is_word = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' | '\128' .. '\255' -> true | _ -> false

(* The name of an animation that this rule describes. One in quotes stays as it is *)
let animated head =
  if not (String.ends_with ~suffix:"keyframes" (name_of_rule head)) then None
  else
    let name = String.trim (slice head (next head is_blank 0) (String.length head)) in
    if name <> "" && String.for_all is_word name then Some name else None

(* The declarations of a rule, and of those in it, with [rename] for each word that may be the name of an animation *)
let with_animations rename body =
  let n = String.length body and b = Buffer.create (String.length body) in
  let rec words value i =
    let from = next value is_word i in
    let stop = next_that_is_not is_word value from in
    Buffer.add_string b (slice value i from);
    if from < String.length value then (Buffer.add_string b (rename (slice value from stop)); words value stop)
  in
  let rec go i =
    let stop = next body (function ';' | '{' | '}' -> true | _ -> false) i in
    let part = slice body i stop in
    let colon = next part (( = ) ':') 0 in
    (match String.lowercase_ascii (String.trim (slice part 0 colon)) with
     | ("animation" | "animation-name" | "-webkit-animation" | "-webkit-animation-name") when stop >= n || body.[stop] <> '{' -> Buffer.add_string b (slice part 0 colon); words part colon
     | _ -> Buffer.add_string b part);
    if stop < n then (Buffer.add_char b body.[stop]; go (stop + 1))
  in
  go 0;
  Buffer.contents b

let scoped ~scope css =
  let css = compact (without_comments css) in
  let rec names css =
    List.concat_map
      (function
        | head, Some body when head <> "" && head.[0] = '@' -> if List.mem (name_of_rule head) at_rules_of_rules then names body else Option.to_list (animated head)
        | _ -> [])
      (rules css)
  in
  let own = names css in
  let rename name = if List.mem name own then name ^ "-" ^ scope else name in
  let rec sheet css = String.concat "" (List.filter_map rule (rules css))
  and rule = function
    | "", _ -> None
    | statement, None -> Some statement
    | head, Some body when head.[0] = '@' ->
      if List.mem (name_of_rule head) at_rules_of_rules then Some (Printf.sprintf "%s{%s}" head (sheet body))
      else Some (Printf.sprintf "%s{%s}" (match animated head with Some name -> name_of_rule head ^ " " ^ rename name | None -> head) body)
    | head, Some body -> Some (Printf.sprintf "%s{%s}" (String.concat "," (List.map (scoped_selector ~scope) (selectors head))) (if own = [] then body else with_animations rename body))
  in
  sheet css

let%fixture is css expected =
  let made = scoped ~scope:"x" css in
  let expected = String.concat "[data-fur=x]" (String.split_on_char '@' expected) in
  made = expected || (Printf.printf "%s\n  instead of\n%s\n" made expected; false)

let%test "each selector is for the scope, before a pseudo-element" =
  is ".a, .b > p { color: red }" ".a@,.b>p@{color:red}"
  && is "details[open] > summary::after { top: 0 }" "details[open]>summary@::after{top:0}"
  && is "a:hover::before, a:before { top: 0 }" "a:hover@::before,a@:before{top:0}"

let%test "commas and colons in brackets and strings are no selector's end" =
  is ":is(.a, .b)[title='::,'] { color: red }" ":is(.a,.b)[title='::,']@{color:red}"
  && is {|.a[title="}\""] { content: "{;}" }|} {|.a[title="}\""]@{content:"{;}"}|}

let%test "rules in a condition are for the scope too, and so are those behind it" =
  scoped ~scope:"x" ".a { b: c }\n@media (max-width: 640px) { .b { d: e } }\n.f { g: h }"
  = ".a[data-fur=x]{b:c}@media (max-width:640px){.b[data-fur=x]{d:e}}.f[data-fur=x]{g:h}"

let%test "what has no selectors stays, and comments go" =
  scoped ~scope:"x" "/* a { brace */ @keyframes spin { from { rotate: 0 } to { rotate: 1turn } } @import 'a;b'; .s { a: b }"
  = "@keyframes spin-x{from{rotate:0}to{rotate:1turn}}@import 'a;b';.s[data-fur=x]{a:b}"

let%test "an animation is of its file, as a class is: two files may each have a turn" =
  let turn = "@media print { @keyframes turn { to { rotate: 1turn } } }" and made = "@media print{@keyframes turn-x{to{rotate:1turn}}}" in
  List.for_all
    (fun (declarations, expected) -> let css = scoped ~scope:"x" (Printf.sprintf ".a { %s } %s" declarations turn) in css = ".a[data-fur=x]{" ^ expected ^ "}" ^ made || (print_endline css; false))
    [ ("animation: turn 2s linear, var(--turn) 1s, other 3s", "animation:turn-x 2s linear,var(--turn) 1s,other 3s"); ("color: red; animation-name: turn; transition: turn 1s", "color:red;animation-name:turn-x;transition:turn 1s");
      ("&.turn:hover { animation: .3s turn }", "&.turn:hover{animation:.3s turn-x}"); ({|animation: "turn" 1s; --turn: turn|}, {|animation:"turn" 1s;--turn:turn|}); ("animation: re-turn 1s, turned 2s", "animation:re-turn 1s,turned 2s") ]
  && scoped ~scope:"x" ".a { animation: spin 1s }" = ".a[data-fur=x]{animation:spin 1s}"

let%test "a nested rule stays in its own" = is ".a { b: c; &:hover { d: e } }" ".a@{b:c;&:hover{d:e}}"
let%test "what is not closed ends with the text" = List.for_all (fun css -> String.length (scoped ~scope:"x" css) >= 0) [ ".a { b: c"; ".a {"; ".a"; "/* x"; "'x"; ".a[ { }"; "\\" ]

(* ---- for e-mails ---- *)

(* one class or one element, [.card] or [p] *)
let is_simple selector =
  let name = if String.starts_with ~prefix:"." selector then slice selector 1 (String.length selector) else selector in
  name <> "" && String.for_all (function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' -> true | _ -> false) name

let inline css =
  List.concat_map
    (function
      | head, Some body when String.trim body <> "" -> List.filter_map (fun s -> if is_simple s then Some (s, String.trim body) else None) (selectors head)
      | _ -> [])
    (rules (without_comments css))

let%test "an e-mail gets the rules of one class or one element" =
  inline ".a, p, .b .c, a:hover { color: red } @media print { .d { color: blue } } .e {}" = [ (".a", "color: red"); ("p", "color: red") ]

(* the custom properties of :root *)
let properties css =
  let property declaration =
    match String.index_opt declaration ':' with
    | Some colon when String.starts_with ~prefix:"--" (String.trim declaration) ->
      Some (String.trim (slice declaration 0 colon), String.trim (slice declaration (colon + 1) (String.length declaration)))
    | _ -> None
  in
  let rec declarations body i =
    if i >= String.length body then []
    else
      let stop = next body (( = ) ';') i in
      slice body i stop :: declarations body (stop + 1)
  in
  let rec of_rules css =
    List.concat_map
      (function
        | head, Some body when List.mem ":root" (selectors head) -> List.filter_map property (declarations body 0)
        | head, Some body when String.starts_with ~prefix:"@layer" head -> of_rules body
        | _ -> [])
      (rules css)
  in
  of_rules (without_comments css)

(* [var(--name)] and [var(--name, other)] with the value of the property, which may have others in it *)
let rec resolved properties css =
  match find_from css 0 "var(" with
  | None -> css
  | Some at ->
    let n = String.length css in
    let close = next css (( = ) ')') (at + 4) in
    let name = String.trim (slice css (at + 4) (min close (next css (( = ) ',') (at + 4)))) in
    let rest = if close < n then slice css (close + 1) n else "" in
    let value =
      match List.assoc_opt name properties with
      | Some value -> resolved (List.remove_assoc name properties) value
      | None -> slice css at (min n (close + 1))
    in
    slice css 0 at ^ value ^ resolved properties rest

(* ---- the module ---- *)

(* The names with a capital in a source: whatever component it shows is among them *)
let mentioned source =
  let n = String.length source and found = Hashtbl.create 32 in
  let is_part = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> true | _ -> false in
  let char i = if i >= 0 && i < n then source.[i] else ' ' in
  (* [before] is the word before this one. A module that is given a name has it after "module", and what it is comes next *)
  let rec go before i =
    if i < n then
      if not (is_part source.[i]) then go before (i + 1)
      else
        let stop = next_that_is_not is_part source i in
        let word = slice source i stop in
        match word.[0] with
        | 'A' .. 'Z' ->
          let has_more = char stop = '.' && (is_part (char (stop + 1)) || String.contains "([{" (char (stop + 1))) in
          if char (i - 1) <> '.' && (has_more || char (i - 1) = '<' || List.mem before [ "open"; "include"; "module =" ]) then Hashtbl.replace found word ();
          go (if before = "module" then "module =" else word) stop
        | _ -> go word stop
  in
  go "" 0;
  List.sort compare (Hashtbl.fold (fun name () names -> name :: names) found [])

let%test "the modules that a file uses, and not its constructors, which may be called as a file is" =
  mentioned "open Paths open! Kit let a = <Card x=(Fur.get b) y=Mars z=Planet.Venus />, Card.make' oN (Some Share) module W = Wheel (* Sun. And *) List.(map f)"
  = [ "Card"; "Fur"; "Kit"; "List"; "Paths"; "Planet"; "Wheel" ]

let is_island source = find_from source 0 "Island.v " <> None || find_from source 0 "Island.plain " <> None

(* What stands around the pages, and is not in them *)
let is_document source = find_from source 0 "Doc.styles " <> None
let module_name file = String.capitalize_ascii (Filename.remove_extension (Filename.basename file))

(* Each island with the scopes of all that it can show: of itself, of the components that it mentions, and of theirs. A page is shown by nobody, though a module that is mentioned may be called as it is *)
let islands ~is_page files =
  let known = Hashtbl.create 256 in
  List.iter (fun (file, source) -> if not (is_page file) then Hashtbl.add known (module_name file) source) files;
  let reached source =
    let seen = Hashtbl.create 32 and scopes = ref [] in
    let rec look source =
      (match in_source source with [] -> () | styles -> scopes := scope (List.map snd styles) :: !scopes);
      List.iter (fun name -> if Hashtbl.mem known name && not (Hashtbl.mem seen name) then (Hashtbl.replace seen name (); List.iter look (Hashtbl.find_all known name))) (mentioned source)
    in
    look source;
    List.sort_uniq compare !scopes
  in
  List.filter_map (fun (file, source) -> match if is_island source then reached source else [] with [] -> None | scopes -> Some (Filename.remove_extension (Filename.basename file), scopes)) files

let%test "an island comes with the styles of all that it can show" =
  let styled css more = Printf.sprintf "%s\n[%%%%style {|%s|}]" more css in
  islands ~is_page:(fun file -> file = "p/list.mlx") [ ("p/list.mlx", styled ".p{}" ""); ("c/oracle.mlx", styled ".o{}" "let island = Island.v __FILE__ codec make <Card /> List.map"); ("c/card.mlx", styled ".c{}" "<Mark />"); ("c/mark.mlx", "<Card />"); ("c/other.mlx", styled ".x{}" "") ]
  = [ ("oracle", List.sort compare [ scope [ ".o{}" ]; scope [ ".c{}" ] ]) ]

let module_text ?(check = fun ~file:_ _ -> ()) ?(in_pages = fun _ -> true) ?(is_page = fun _ -> false) ?tokens files =
  let properties = Option.fold ~none:[] ~some:properties tokens in
  let sheet (file, source) =
    match in_source source with
    | [] -> None
    | styles ->
      List.iter (fun (at, css) -> check ~file (String.map (function '\n' -> '\n' | _ -> ' ') (String.sub source 0 at) ^ css)) styles;
      let styles = List.map snd styles in
      Some (file, scope styles, String.concat "\n" styles)
  in
  let sheets = List.filter_map sheet files in
  let around_all, others = List.partition (fun (file, _, _) -> is_document (List.assoc file files)) (List.filter (fun (file, _, _) -> in_pages file) sheets) in
  let island (name, scopes) = Printf.sprintf "/*~%s*/" (String.concat " " (name :: scopes)) in
  let pages =
    List.map (fun (_, scope, css) -> scoped ~scope css) around_all
    @ (if others = [] then [] else List.map island (islands ~is_page files))
    @ List.map (fun (_, scope, css) -> Printf.sprintf "/*~%s*/%s" scope (scoped ~scope css)) others
  in
  let rules (_, scope, css) = List.map (fun (selector, body) -> Printf.sprintf "  (%S, %S, %S);\n" scope selector (resolved properties body)) (inline css) in
  Printf.sprintf "(* The styles of the components. *)\nlet css = {furcss|%s|furcss}\n\nlet inline = [\n%s]\n"
    (String.concat "\n" pages)
    (String.concat "" (List.concat_map rules sheets))

let write ?check ?in_pages ?is_page ?tokens ~into folders =
  let of_folder folder = List.map (fun file -> let file = Filename.concat folder file in (file, Files.read file)) (Files.mlx folder) in
  Files.write into (module_text ?check ?in_pages ?is_page ?tokens:(Option.map Files.read tokens) (List.concat_map of_folder folders))

let%test "the module of an app's styles" =
  Hunt_unit.with_files
    [ ("c/card.mlx", "let a = 1\n[%%style {css|.card { color: var(--ink, black); gap: var(--none, calc(1px + 2px)) }|css}]"); ("c/plain.mlx", "let a = 1");
      ("theme.css", "@layer theme { :root { --ink: var(--dark); --dark: #111; } }\n.x { --ink: red }") ]
  @@ fun folder ->
  let checked = ref [] and into = Filename.concat folder "styles.ml" in
  write ~check:(fun ~file css -> checked := (Filename.basename file, css) :: !checked) ~tokens:(Filename.concat folder "theme.css") ~into [ Filename.concat folder "c" ];
  let made = Files.read (Filename.concat folder "styles.ml") in
  let scope = scope [ ".card { color: var(--ink, black); gap: var(--none, calc(1px + 2px)) }" ] in
  Hunt_unit.contains made (Printf.sprintf ".card[data-fur=%s]{color:var(--ink,black)" scope)
  && Hunt_unit.contains made (Printf.sprintf "(%S, \".card\", \"color: #111; gap: var(--none, calc(1px + 2px))\");" scope)
  && (write ~in_pages:(fun file -> Filename.basename file <> "card.mlx") ~into [ Filename.concat folder "c" ];
      let made = Files.read into in
      Hunt_unit.contains made "{furcss||furcss}" && Hunt_unit.contains made ".card")
  && match !checked with [ ("card.mlx", css) ] -> String.starts_with ~prefix:"         \n" css && Hunt_unit.contains css "\n              .card {" | _ -> false
