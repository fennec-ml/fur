(* One walk over the source. Outside of elements it copies, and has to know as much of OCaml as it takes to see where a string, a
   character, a comment or a {|…|} ends: a < in one of them is no element. These rules are those of OCaml's own lexer. *)

type t = { source : string; out : Buffer.t; mutable at : int; mutable changes : Positions.change list }

let is_lower c = (c >= 'a' && c <= 'z') || c = '_'
let is_letter c = is_lower c || (c >= 'A' && c <= 'Z')
let is_of_a_name c = is_letter c || (c >= '0' && c <= '9') || c = '\''
let is_blank c = c = ' ' || c = '\t' || c = '\012'
let is_space c = is_blank c || c = '\n' || c = '\r'
let is_open t = t.at < String.length t.source
let peek t n = if t.at + n < String.length t.source then String.unsafe_get t.source (t.at + n) else '\000'
let skip t = t.at <- t.at + 1

(* copies up to a place *)
let copy_to t place =
  let place = min place (String.length t.source) in
  Buffer.add_substring t.out t.source t.at (place - t.at);
  t.at <- place

let copy t n = copy_to t (t.at + n)

(* writes something else for what was read since [from] *)
let change t ~from text =
  let length = t.at - from and new_length = String.length text in
  t.changes <- { from; length; to_ = Buffer.length t.out; new_length } :: t.changes;
  Buffer.add_string t.out text

(* ---- what of OCaml has to be known ---- *)

(* where a string that begins at [i] ends; one that is not closed ends with the source, and the parser tells of it *)
let after_string t i =
  let n = String.length t.source in
  let rec go i = if i >= n then n else match t.source.[i] with '\\' -> go (i + 2) | '"' -> i + 1 | _ -> go (i + 1) in
  go (i + 1)

(* the name at the beginning of a {name|…|name} *)
let quoted t =
  let rec go i = if is_lower (peek t i) then go (i + 1) else i in
  let n = go 1 in
  if peek t 0 = '{' && peek t n = '|' then Some (String.sub t.source (t.at + 1) (n - 1)) else None

let after_quoted t name =
  let close = "|" ^ name ^ "}" in
  let n = String.length close and last = String.length t.source in
  let rec go i =
    match String.index_from_opt t.source i '|' with
    | Some i when i + n <= last -> if String.sub t.source i n = close then i + n else go (i + 1)
    | _ -> last
  in
  go (t.at + 2 + String.length name)

(* where the character ends that begins here, as '<' and '\n' do; in ['a] and [x'] none does *)
let after_character t =
  if peek t 0 <> '\'' then None
  else
    match (peek t 1, peek t 2) with
    | '\\', _ -> (
      match String.index_from_opt t.source (min (t.at + 3) (String.length t.source)) '\'' with
      | Some close when not (String.contains (String.sub t.source t.at (close - t.at)) '\n') -> Some (close + 1)
      | _ -> None)
    | ('\000' | '\'' | '\n'), _ -> None
    | _, '\'' -> Some (t.at + 3)
    | _ -> None

let is_comment t = peek t 0 = '(' && peek t 1 = '*'

(* Copies what is one thing to OCaml: a string, a {|…|}, a character, a comment with all of these and comments in it. *)
let rec copy_literal t =
  match peek t 0 with
  | '"' -> copy_to t (after_string t t.at); true
  | '{' -> ( match quoted t with Some name -> copy_to t (after_quoted t name); true | None -> false)
  | '\'' -> ( match after_character t with Some place -> copy_to t place; true | None -> false)
  | '(' when is_comment t ->
    copy t 2;
    while is_open t && not (peek t 0 = '*' && peek t 1 = ')') do
      if not (copy_literal t) then copy t 1
    done;
    copy t 2;
    true
  | _ -> false

(* ---- text ---- *)

let quote text =
  let b = Buffer.create (String.length text + 8) in
  Buffer.add_char b '"';
  String.iter (function ('"' | '\\') as c -> Buffer.add_char b '\\'; Buffer.add_char b c | c -> Buffer.add_char b c) text;
  Buffer.add_char b '"';
  Buffer.contents b

(* The text that an element shows, [None] if that is nothing. Each line without the blanks at a line break, and one space for the
   break, as React does it. Blanks alone are one space between two elements of a line, and nothing beside a comment. *)
let shown ~beside_a_comment text =
  let lines = String.split_on_char '\n' text in
  if String.for_all is_space text then if beside_a_comment || List.compare_length_with lines 1 > 0 || String.contains text '\r' then None else Some text
  else
    let last = List.length lines - 1 in
    let trim i line =
      let n = String.length line in
      let n = if n > 0 && line.[n - 1] = '\r' then n - 1 else n in
      let rec first k = if i > 0 && k < n && is_blank line.[k] then first (k + 1) else k in
      let rec final k = if i < last && k > 0 && is_blank line.[k - 1] then final (k - 1) else k in
      let first = first 0 in
      String.sub line first (max 0 (final n - first))
    in
    Some (String.concat " " (List.filter (( <> ) "") (List.mapi trim lines)))

(* ---- the names of attributes ---- *)

let is_keyword = function
  | "and" | "as" | "assert" | "asr" | "begin" | "class" | "constraint" | "do" | "done" | "downto" | "else" | "end" | "exception" | "external" | "false"
  | "for" | "fun" | "function" | "functor" | "if" | "in" | "include" | "inherit" | "initializer" | "land" | "lazy" | "let" | "lor" | "lsl" | "lsr"
  | "lxor" | "match" | "method" | "mod" | "module" | "mutable" | "new" | "nonrec" | "object" | "of" | "open" | "or" | "private" | "rec" | "sig"
  | "struct" | "then" | "to" | "true" | "try" | "type" | "val" | "virtual" | "when" | "while" | "with" -> true
  | _ -> false

(* where the name ends that begins here; [dashes] may be in it *)
let after_name ?(dashes = false) t =
  let rec go i = if is_of_a_name (peek t i) || (dashes && i > 0 && peek t i = '-' && is_of_a_name (peek t (i + 1))) then go (i + 1) else i in
  t.at + go 0

(* data-room is data_room to OCaml, and what would be a keyword has the name that {!Fur_html_spec} gives it *)
let copy_attribute t =
  let from = t.at in
  t.at <- after_name ~dashes:true t;
  match String.sub t.source from (t.at - from) with
  | "class" -> change t ~from "className"
  | "for" -> change t ~from "htmlFor"
  | name when is_keyword name -> change t ~from (name ^ "_")
  | name -> Buffer.add_string t.out (String.map (function '-' -> '_' | c -> c) name)

(* ---- elements ---- *)

(* Is a <> here where a value begins? Then it opens a fragment. The operator stands behind a value, or in parentheses as ( <> ). *)
let opens_a_fragment t =
  let rec next i = if is_space (peek t i) then next (i + 1) else peek t i in
  let rec back is i = if i >= 0 && is (Buffer.nth t.out i) then back is (i - 1) else i in
  let last = back is_space (Buffer.length t.out - 1) in
  peek t 0 = '<' && peek t 1 = '>'
  && next 2 <> ')'
  && (last < 0
     ||
     match Buffer.nth t.out last with
     | '=' | '(' | '[' | '{' | ';' | ',' | '>' -> true
     | c when is_of_a_name c ->
       let first = back is_of_a_name last + 1 in
       List.mem (Buffer.sub t.out first (last - first + 1)) [ "then"; "else"; "in"; "do"; "begin" ]
     | _ -> false)

(* OCaml up to the [until] that closes the bracket opened before it, or all of it. The caller takes what closes. *)
let rec code ?until t =
  let opening = match until with Some '}' -> '{' | Some ')' -> '(' | _ -> '\000' in
  let rec go depth =
    if is_open t then
      match peek t 0 with
      | '<' when is_letter (peek t 1) -> element t; go depth
      | '<' when opens_a_fragment t -> fragment t; go depth
      | ('"' | '{' | '\'' | '(') when copy_literal t -> go depth
      | c when Some c = until && depth = 0 -> ()
      | c ->
        copy t 1;
        go (if c = opening then depth + 1 else if Some c = until then depth - 1 else depth)
  in
  go 0

(* {expr} becomes (expr), and (expr) stays *)
and value t =
  let until = if peek t 0 = '{' then '}' else ')' in
  skip t;
  Buffer.add_char t.out '(';
  code ~until t;
  if is_open t then begin
    skip t;
    Buffer.add_char t.out ')'
  end

(* at the < of <p class="x"> *)
and element t =
  copy t 1;
  let is_html = is_lower (peek t 0) in
  while is_of_a_name (peek t 0) || peek t 0 = '.' do copy t 1 done;
  (* [given]: behind a =, where a name is a value *)
  let rec attributes ~given =
    if is_open t then
      match peek t 0 with
      | '>' -> copy t 1; children t
      | '/' when peek t 1 = '>' -> copy t 2
      | '=' -> copy t 1; attributes ~given:true
      | '(' when is_comment t -> ignore (copy_literal t); attributes ~given
      | ('"' | '{' | '\'') when copy_literal t -> attributes ~given:false
      | '{' | '(' -> value t; attributes ~given:false
      | c when is_letter c ->
        if given then while is_of_a_name (peek t 0) || peek t 0 = '.' do copy t 1 done
        else if is_html then copy_attribute t
        else copy_to t (after_name t);
        attributes ~given:false
      | _ -> copy t 1; attributes ~given
  in
  attributes ~given:false

(* at the < of <> *)
and fragment t =
  let from = t.at in
  t.at <- from + 2;
  change t ~from "<__frag>";
  children t

(* behind the > of an element, up to and with what closes it *)
and children t =
  let text_from = ref t.at and after_a_comment = ref false in
  let end_of_text ?(before_a_comment = false) () =
    let from = !text_from in
    let text = String.sub t.source from (t.at - from) in
    (match shown ~beside_a_comment:(before_a_comment || !after_a_comment) text with
    | Some shown when text <> "" -> change t ~from (quote shown)
    | _ -> Buffer.add_string t.out text (* to the parser it is nothing, and so nothing moves *));
    after_a_comment := false
  in
  let rec go () =
    let child ?before_a_comment read =
      end_of_text ?before_a_comment ();
      read ();
      text_from := t.at;
      go ()
    in
    if not (is_open t) then end_of_text ()
    else
      match (peek t 0, peek t 1) with
      | '<', '/' ->
        end_of_text ();
        let from = t.at in
        if peek t 2 = '>' then begin
          t.at <- from + 3;
          change t ~from "</__frag>"
        end
        else copy_to t (match String.index_from_opt t.source from '>' with Some close -> close + 1 | None -> max_int)
      | '<', '>' -> child (fun () -> fragment t)
      | '<', c when is_letter c -> child (fun () -> element t)
      | '{', _ -> child (fun () -> if not (copy_literal t) then value t)
      | '"', _ -> child (fun () -> ignore (copy_literal t))
      | '(', '*' ->
        child ~before_a_comment:true (fun () ->
            ignore (copy_literal t);
            after_a_comment := true)
      | _ -> skip t; go ()
  in
  go ()

let read source =
  let t = { source; out = Buffer.create (String.length source + 64); at = 0; changes = [] } in
  code t;
  (Buffer.contents t.out, Positions.make source (List.rev t.changes))

(* where [part] stands in the source, against where the text that is parsed says so *)
let%fixture find s part =
  let n = String.length part in
  let rec go i = if String.sub s i n = part then i else go (i + 1) in
  go 0

let%fixture place source at =
  let before = String.split_on_char '\n' (String.sub source 0 at) in
  let column = String.length (List.nth before (List.length before - 1)) in
  { Lexing.pos_fname = "x.mlx"; pos_lnum = List.length before; pos_bol = at - column; pos_cnum = at }

let%fixture there_and_back source part =
  let text, positions = read source in
  let source = place source (find source part) and text = place text (find text part) in
  Positions.in_source positions text = source && (Positions.as_read positions source).pos_cnum = text.pos_cnum

let%test "what stands behind text, a renamed attribute or a fragment is told of its own place" =
  there_and_back "let v = <div>todos: {List.length xs} of {all}</div>" "List.length"
  && there_and_back "let v = <div>todos: {List.length xs} of {all}</div>" "all"
  && there_and_back {|let v = <p class="a" id=(name)>x</p>|} "name"
  && there_and_back "let v = <><b>{x}</b>{name}</>" "name"

let%test "text of several lines moves neither the lines nor the columns behind it" =
  there_and_back "let v =\n  <p>\n    several\n    lines\n  </p>\nlet after = 1" "after"

let%test "a file without any of it has no place to tell" =
  Positions.is_unchanged (snd (read "let f a = a < 1 (* <p> *)"))

let%prop "any text at all is read to its end, and its places are in the order of the source" = fun (pieces : int list) ->
  let words = [| "<"; ">"; "/"; "{"; "}"; "("; ")"; "(*"; "*)"; "\""; "'"; "\\"; "|"; "{|"; "|}"; "p"; "class"; "="; " "; "\n"; "<p>"; "</p>"; "<>"; "</>" |] in
  let source = String.concat "" (List.map (fun i -> words.((i land 0xffff) mod Array.length words)) pieces) in
  let text, positions = read source in
  let told = List.init (String.length text + 1) (fun at -> (Positions.in_source positions { Lexing.dummy_pos with pos_cnum = at }).pos_cnum) in
  List.sort compare told = told && List.for_all (fun at -> 0 <= at && at <= String.length source) told

(* what is written, and what OCaml's parser gets of it *)
let%fixture reads cases =
  List.for_all
    (fun (source, expected) ->
      let text, _ = read source in
      text = expected || (Printf.printf "%s\n  is read as\n%s\n  instead of\n%s\n" source text expected; false))
    cases

let%test "text stands for itself, with keywords, signs and parentheses in it" =
  reads
    [ ("<h1>Welcome to the den</h1>", {|<h1>"Welcome to the den"</h1>|});
      ("<a>Sign in</a>", {|<a>"Sign in"</a>|});
      ("<p>use fun and match here</p>", {|<p>"use fun and match here"</p>|});
      ("<p>Hi, there: ok! 50% — a & b 🦊</p>", {|<p>"Hi, there: ok! 50% — a & b 🦊"</p>|});
      ("<p>a &gt; b</p>", {|<p>"a &gt; b"</p>|});
      ("<p>Call us (now) — it's free</p>", {|<p>"Call us (now) — it's free"</p>|});
      ("<p>f(x) = y (nested (deep))</p>", {|<p>"f(x) = y (nested (deep))"</p>|});
      ("<span>(get s)</span>", {|<span>"(get s)"</span>|});
      ({|<p>a \ b</p>|}, {|<p>"a \\ b"</p>|}) ]

let%test "{expr} is a value, whatever closes a brace inside of it" =
  reads
    [ ("<span>{!count}</span>", "<span>(!count)</span>");
      ({|<span>{label ^ ":"}</span>|}, {|<span>(label ^ ":")</span>|});
      ("<li>{f { a = 1; b = 2 }}</li>", "<li>(f { a = 1; b = 2 })</li>");
      ("<p>{ {|a}b|} }</p>", "<p>( {|a}b|} )</p>");
      ({|<p>{g "}"}</p>|}, {|<p>(g "}")</p>|});
      ("<p>{g '}' (* } *) x}</p>", "<p>(g '}' (* } *) x)</p>");
      ("<p>a {x} b</p>", {|<p>"a "(x)" b"</p>|});
      ("<p>Hi {name} (v2)!</p>", {|<p>"Hi "(name)" (v2)!"</p>|}) ]

let%fixture stay sources = reads (List.map (fun s -> (s, s)) sources)

let%test "elements in elements, with their text" =
  reads
    [ ("<div><p>one</p><span>two</span></div>", {|<div><p>"one"</p><span>"two"</span></div>|});
      ("<div><br/>after</div>", {|<div><br/>"after"</div>|});
      ("<div>hi <Counter/></div>", {|<div>"hi "<Counter/></div>|}) ]
  && stay [ "<div><Counter start=3 /></div>"; "<Foo.Bar x=1 />"; "<span></span>"; {|<h1>"Welcome"</h1>|} ]

let%test "elements in the value of an element, as deep as it goes" =
  reads
    [ ( "<nav>{each links (fun (href, label) -> <a href=href>{label}</a>)}</nav>",
        "<nav>(each links (fun (href, label) -> <a href=href>(label)</a>))</nav>" );
      ( "<span>{match x with None -> <b>none</b> | Some u -> <i>{name u}</i>}</span>",
        {|<span>(match x with None -> <b>"none"</b> | Some u -> <i>(name u)</i>)</span>|} );
      ("<ul>{each xs (fun x -> <li>row (#{x.id})</li>)}</ul>", {|<ul>(each xs (fun x -> <li>"row (#"(x.id)")"</li>))</ul>|});
      ( "<div>{each rows (fun r -> <tr>{each r.cells (fun c -> <td>{c}</td>)}</tr>)}</div>",
        "<div>(each rows (fun r -> <tr>(each r.cells (fun c -> <td>(c)</td>))</tr>))</div>" );
      ("<div>{wrap (<b>hi</b>)}</div>", {|<div>(wrap (<b>"hi"</b>))</div>|});
      ("<Card title=(<b>hi</b>) />", {|<Card title=(<b>"hi"</b>) />|}) ]

let%test "lines are joined, and only what is written in one line keeps its spaces" =
  reads
    [ ("<p>\n    line one\n\n    line two\n  </p>", {|<p>"line one line two"</p>|});
      ("<p>\r\n  one\r\n  two\r\n</p>", {|<p>"one two"</p>|});
      ("<div>\n  <p>{a}</p>\n  <p>{b}</p>\n</div>", "<div>\n  <p>(a)</p>\n  <p>(b)</p>\n</div>");
      ("<div><a/> <b/></div>", {|<div><a/>" "<b/></div>|});
      ("<p><i>{who}</i>  <b/></p>", {|<p><i>(who)</i>"  "<b/></p>|}) ]

let%test "a comment between elements is none of the text" =
  reads
    [ ("<p>Call (now) (* a note *)</p>", {|<p>"Call (now) "(* a note *)</p>|});
      ("<i>{a}   (* a note *)</i>", "<i>(a)   (* a note *)</i>") ]
  && stay [ "<p>(* only this *)</p>"; {|<i>"x"  (* a note *)  "y"</i>|}; "<i a=1 (* > *) b=2 />" ]

let%test "an attribute's value is any expression" =
  reads
    [ ({|<a href="/x" onClick=(go ())>label</a>|}, {|<a href="/x" onClick=(go ())>"label"</a>|});
      ("<input value={draft} disabled={not ok} />", "<input value=(draft) disabled=(not ok) />") ]
  && stay [ "<input disabled ?value />"; "<li key=(t.id) className=(cls) value=M.x.y />" ]

let%test "HTML's own names of attributes, but not in a component and not as a value" =
  reads
    [ ({|<div class="x">Hi</div>|}, {|<div className="x">"Hi"</div>|});
      ({|<label for="email" />|}, {|<label htmlFor="email" />|});
      ({|<input type="email" />|}, {|<input type_="email" />|});
      ({|<form method="post" />|}, {|<form method_="post" />|});
      ("<details open=true>x</details>", {|<details open_=true>"x"</details>|});
      ({|<b data-room=(r) aria-label="open" data-x-y="1" />|}, {|<b data_room=(r) aria_label="open" data_x_y="1" />|}) ]
  && stay [ {|<Widget type="primary" />|}; {|<script defer=true type_="text" />|} ]

let%test "a fragment is one where a value begins; elsewhere <> compares" =
  reads
    [ ("let v = <><b/><i/></>", "let v = <__frag><b/><i/></__frag>");
      ("let v = <></>", "let v = <__frag></__frag>");
      ("<div><><b/></></div>", "<div><__frag><b/></__frag></div>");
      ("<div>{if x then <><b/></> else <i/>}</div>", "<div>(if x then <__frag><b/></__frag> else <i/>)</div>");
      ("fun () -> <><b/></>", "fun () -> <__frag><b/></__frag>") ]
  && stay
       [ "a <> b"; "a<>b"; "(g a) <> b"; {|a <> "x"|}; "if a <> b then 1 else 2"; {|List.filter (( <> ) "") l|}; "let ne = (<>)" ]

let%test "all other OCaml stays as it is" =
  stay
    [ "let x = 1 + 2"; "a < b"; "r.x <- 5"; "a <= b || a lsl b > 0"; {|let s = "<div>{x}</div> \" <b>"|}; "let c = '<'"; "let c = '\"'";
      {|let c = '\'' and d = '\\' and e = '\n'|}; "let f (x : 'a) x' = x'"; {|(* a <div> with "a *) string" and {braces} *) let x = 1|};
      "(* outer (* inner <span> *) still outer *) let x = 1"; "(* '\"' *) let x = 1"; "let s = {|raw <div> {x}|}"; "let s = {js|こ <b>|js}";
      "[%%style {scss|\n.todo { color: #c0392b }\n.x:hover { opacity: .5 }\n|scss}]"; {|[%q title <> ""]|}; "type t = { a : int } [@@deriving model]" ]
  && reads [ ("let c = '<' in <p>x</p>", {|let c = '<' in <p>"x"</p>|}) ]

let%test "what is not closed goes to the parser as far as it is" =
  reads [ ("<p>oops {1 +", {|<p>"oops "(1 +|}); ("<p>{ {|x", "<p>( {|x"); ("<p", "<p"); ("<", "<"); ("<p>a</", {|<p>"a"</|}) ]
  && stay [ {|let s = "x\|}; "(* x"; "'\\"; "{a|" ]
