(* Markup as a text, for whoever sees no page: the other half of a mail, a search index, the description of a page. *)

open Markup

(* What has been written, and what is owed before the next letter: so many ends of a line, or a space. A line begins with [margin], and the
   first one of a point in a list with its [lead]. *)
type t = { out : Buffer.t; mutable lines : int; mutable space : bool; mutable margin : string; mutable lead : string option }

let paper () = { out = Buffer.create 512; lines = 0; space = false; margin = ""; lead = None }

let letter p c =
  if Buffer.length p.out = 0 || p.lines > 0 then begin
    if Buffer.length p.out > 0 then for i = 1 to p.lines do
      Buffer.add_char p.out '\n';
      if i < p.lines && String.trim p.margin <> "" then Buffer.add_string p.out (String.trim p.margin)
    done;
    Buffer.add_string p.out (match p.lead with Some lead -> p.lead <- None; lead | None -> p.margin)
  end
  else if p.space then Buffer.add_char p.out ' ';
  p.lines <- 0;
  p.space <- false;
  Buffer.add_char p.out c

let ends p lines = p.lines <- max p.lines lines; p.space <- false

let words p s =
  let n = String.length s in
  for i = 0 to n - 1 do
    match s.[i] with
    | ' ' | '\n' | '\t' | '\r' -> if p.lines = 0 then p.space <- true
    | '\xc2' when i + 1 < n && s.[i + 1] = '\xa0' -> ()
    | '\xa0' when i > 0 && s.[i - 1] = '\xc2' -> if p.lines = 0 then p.space <- true
    | c -> letter p c
  done

let as_it_is p s =
  List.iteri (fun i line ->
      if i > 0 then ends p (p.lines + 1);
      String.iter (letter p) line)
    (String.split_on_char '\n' s)

(* within a margin of its own *)
let set_in p ?lead margin write =
  let before = p.margin in
  let lead_before = p.lead in
  let outer = match lead_before with Some lead -> lead | None -> before in
  p.lead <- (match lead with Some lead -> Some (outer ^ lead) | None -> Option.map (fun outer -> outer ^ margin) lead_before);
  p.margin <- before ^ margin;
  write ();
  p.lead <- None;
  p.margin <- before

(* as many columns as it has letters *)
let width s = String.fold_left (fun n c -> if Char.code c land 0xc0 = 0x80 then n else n + 1) 0 s

let columns rows =
  let widths = Hashtbl.create 8 in
  let widest i = Option.value (Hashtbl.find_opt widths i) ~default:0 in
  List.iter (List.iteri (fun i cell -> Hashtbl.replace widths i (max (widest i) (width cell)))) rows;
  let line cells =
    let last = List.length cells - 1 in
    String.concat "  " (List.mapi (fun i cell -> if i = last then cell else cell ^ String.make (widest i - width cell) ' ') cells)
  in
  List.map line rows

(* the elements of these names, wherever they are below *)
let rec found names v =
  match v with
  | Text _ | Raw _ -> []
  | Fragment (_, l) -> List.concat_map (found names) l
  | Comp (_, c) -> found names (c.setup () ())
  | Elem { tag; _ } when List.mem tag names -> [ v ]
  | Elem { children; _ } -> List.concat_map (found names) children

let attribute name attrs = List.find_map (function Attr (k, v) when k = name -> Some v | _ -> None) attrs

(* of HTML as it is, what stands between the tags *)
let without_tags s =
  let b = Buffer.create (String.length s) in
  ignore (String.fold_left (fun inside c -> match c with '<' -> true | '>' when inside -> false | c -> if not inside then Buffer.add_char b c; inside) false s);
  Buffer.contents b

(* the one element in here, if there is nothing beside it *)
let alone children =
  match List.filter (function Text s -> String.trim s <> "" | _ -> true) (flatten children) with [ (Elem _ as one) ] -> Some one | _ -> None

let rec write p v =
  match v with
  | Text s -> words p s
  | Raw (_, s) -> words p (without_tags s)
  | Fragment (_, l) -> List.iter (write p) l
  | Comp (_, c) -> write p (c.setup () ())
  | Elem { attrs; _ } when attribute "hidden" attrs <> None -> ()
  | Elem { tag; attrs; children; _ } -> (
    let inside () = List.iter (write p) children in
    let block lines = ends p lines; inside (); ends p lines in
    match tag with
    | "head" | "style" | "script" | "template" | "svg" -> ()
    | "br" -> ends p (p.lines + 1)
    | "hr" -> ends p 2; String.iter (letter p) "---"; ends p 2
    | "img" -> Option.iter (words p) (attribute "alt" attrs)
    | "a" -> link p attrs children
    | ("p" | "div") when (match alone children with Some (Elem { tag = "a"; _ }) -> true | _ -> false) ->
      ends p (if tag = "p" then 2 else 1);
      (match alone children with Some (Elem { attrs; children; _ }) -> link p ~alone:true attrs children | _ -> ());
      ends p (if tag = "p" then 2 else 1)
    | "p" | "h1" | "h2" | "h3" | "h4" | "h5" | "h6" | "section" | "article" | "header" | "footer" | "main" | "figure" | "dl" -> block 2
    | "div" | "dt" | "tr" | "figcaption" | "address" | "form" | "fieldset" -> block 1
    | "dd" -> ends p 1; set_in p "  " inside; ends p 1
    | "blockquote" -> ends p 2; set_in p "> " inside; ends p 2
    | "pre" -> ends p 2; List.iter (function Text s -> as_it_is p s | v -> write p v) children; ends p 2
    | "ul" | "ol" ->
      (* a list in a point of another one stands right below it *)
      let around = if p.margin = "" then 2 else 1 in
      ends p around;
      List.iteri
        (fun i -> function
          | Elem { children; _ } ->
            ends p 1;
            let lead = if tag = "ol" then string_of_int (i + 1) ^ ". " else "- " in
            set_in p ~lead (String.make (String.length lead) ' ') (fun () -> List.iter (write p) children)
          | _ -> ())
        (List.concat_map (found [ "li" ]) children);
      ends p around
    | "table" -> table p children
    | _ -> inside ())

(* where it goes stands behind it, unless it says that itself. One that has the paragraph for itself is to be opened, so it has a line for itself, with
   nothing behind it that a program could take for a part of it. *)
and link p ?(alone = false) attrs children =
  let says = to_text (frag children) in
  words p says;
  match attribute "href" attrs with
  | None | Some "" -> ()
  | Some href when href.[0] = '#' || href = says || href = "mailto:" ^ says || href = "tel:" ^ says -> ()
  | Some href when alone && says <> "" -> letter p ':'; ends p 1; words p href
  | Some href -> words p (if says = "" then href else " (" ^ href ^ ")")

(* A table of data has its columns below each other. One that is there for the looks, as mails have them, is what is in it. *)
and table p children =
  let cells row = List.map to_text (match row with Elem { children; _ } -> List.concat_map (found [ "td"; "th" ]) children | _ -> []) in
  let rows = List.map cells (List.concat_map (found [ "tr" ]) children) in
  let is_data = List.exists (fun row -> List.length row > 1) rows && List.for_all (List.for_all (fun cell -> not (String.contains cell '\n'))) rows in
  ends p 2;
  let line text = as_it_is p text; ends p (if is_data then 1 else 2) in
  if is_data then List.iter line (columns rows) else List.iter (List.iter (fun cell -> if cell <> "" then line cell)) rows;
  ends p 2

and to_text v =
  let p = paper () in
  write p v;
  Buffer.contents p.out

let%fixture says what expected v = Hunt_unit.check_eq what ~show:Fun.id ~expected:(String.concat "\n" expected) ~got:(to_text v)
let%fixture p words = h "p" [] [ text words ]
let%fixture a href words = h "a" [ attr "href" href ] [ text words ]

let%test_unit "paragraphs have a line between them, and spaces are one" =
  says "blocks" [ "Hello"; ""; "one two"; "three"; ""; "four" ]
    (h "div" [] [ h "h1" [] [ text " Hello\n" ]; h "p" [] [ text "one\n   "; h "b" [] [ text "two" ]; h "br" [] []; text " three" ]; p "four " ]);
  says "what nobody sees" [ "seen" ] (frag [ h "head" [] [ h "title" [] [ text "no" ] ]; h "div" [ attr "hidden" "" ] [ text "no" ]; p "seen" ]);
  says "as it is" [ "let a =\n  1" ] (h "pre" [] [ text "let a =\n  1" ]);
  says "a component" [ "3 & 4" ] (comp ~cid:"c" (fun () () -> p "3 & 4"))

let%test_unit "a link says where it goes, once" =
  says "behind it" [ "Read it (https://x.test/a) now" ] (h "p" [] [ a "https://x.test/a" "Read it"; text " now" ]);
  says "one alone" [ "Hi"; ""; "Read it:"; "https://x.test/a"; ""; "Bye" ] (frag [ p "Hi"; h "p" [] [ text " "; a "https://x.test/a" "Read it" ]; p "Bye" ]);
  says "it is the address" [ "https://x.test/a" ] (a "https://x.test/a" "https://x.test/a");
  says "an address for mail" [ "a@x.test" ] (a "mailto:a@x.test" "a@x.test");
  says "a picture" [ "The shop (https://x.test)" ] (h "a" [ attr "href" "https://x.test" ] [ h "img" [ attr "alt" "The shop" ] [] ])

let%test_unit "lists, also in each other, and what is quoted" =
  let li children = h "li" [] children in
  says "points" [ "Due:"; ""; "- one"; "- two"; "  more"; "  1. a"; "  2. b"; ""; "end" ]
    (frag [ p "Due:"; h "ul" [] [ li [ text "one" ]; frag [ li [ text "two"; h "div" [] [ text "more" ]; h "ol" [] [ li [ text "a" ]; li [ text "b" ] ] ] ] ]; p "end" ]);
  says "quoted" [ "> one"; ">"; "> two"; ""; "end" ] (frag [ h "blockquote" [] [ p "one"; p "two" ]; p "end" ])

let%test_unit "a table of data has columns, and one for the looks is not seen" =
  let row cells = h "tr" [] (List.map (fun cell -> h "td" [] [ text cell ]) cells) in
  says "data" [ "Order"; ""; "2 × Tea   4.00 €"; "10 × Mug  80.00 €" ] (frag [ p "Order"; h "table" [] [ h "tbody" [] [ row [ "2 × Tea"; "4.00 €" ]; row [ "10 × Mug"; "80.00 €" ] ] ] ]);
  says "looks" [ "one"; ""; "two" ] (h "table" [] [ h "tr" [] [ h "td" [] [ p "one"; h "table" [] [ row [ "two" ] ] ] ] ])
