(* The styles of an app are one text, and [fur styles] has written into it what belongs to whom: before those of a file stands its scope, "/*~k1a2b3*/", and at the
   beginning, for each island, the scopes of all that it may ever show, "/*~oracle k1a2b3 m4d5e6*/". So a page that boots no app can have its own and no others: of
   each component that stands on it the rules whose classes do, and all those of what an island may show, since it has other classes a moment later. *)

(* A rule has its selectors, each with the classes without which it means nobody *)
type rule = Always of string | For of (string * string list) list * string | Within of string * rule list
type t = { always : string; islands : (string * string list) list; scoped : (string * (string * rule list)) list }

let index_of text from part =
  let n = String.length part and last = String.length text in
  let rec same k i = k = n || (String.unsafe_get text (i + k) = String.unsafe_get part k && same (k + 1) i) in
  let rec go i = if i + n > last then None else if same 0 i then Some i else go (i + 1) in
  go from

(* Where the first of these characters stands that is in no string and no brackets, or the end *)
let rec next text is i =
  let n = String.length text in
  if i >= n then n
  else
    match text.[i] with
    | '\\' -> next text is (i + 2)
    | ('"' | '\'') as quote ->
      let rec behind i = if i >= n then n else if text.[i] = '\\' then behind (i + 2) else if text.[i] = quote then i + 1 else behind (i + 1) in
      next text is (behind (i + 1))
    | c when is c -> i
    | '(' -> next text is (next text (( = ) ')') (i + 1) + 1)
    | '[' -> next text is (next text (( = ) ']') (i + 1) + 1)
    | '{' -> next text is (next text (( = ) '}') (i + 1) + 1)
    | _ -> next text is (i + 1)

let cut text from until = String.sub text from (max 0 (until - from))
let is_name = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '\128' .. '\255' -> true | _ -> false

(* What stands in brackets, as in [:not(.a)], is not needed. Nor is anything of a selector whose names are written with a backslash *)
let classes selector =
  let n = String.length selector in
  let rec from i =
    let dot = next selector (( = ) '.') i in
    if dot >= n then []
    else
      let rec behind i = if i < n && is_name selector.[i] then behind (i + 1) else i in
      let stop = behind (dot + 1) in
      cut selector (dot + 1) stop :: from stop
  in
  if String.contains selector '\\' then [] else from 0

let rec rules css =
  let n = String.length css in
  let rec selectors list from = let comma = next list (( = ) ',') from in let one = cut list from comma in (one, classes one) :: (if comma < String.length list then selectors list (comma + 1) else []) in
  let rec go i =
    let stop = next css (function '{' | ';' -> true | _ -> false) i in
    if stop >= n then if i < n then [ Always (cut css i n) ] else []
    else if css.[stop] = ';' then Always (cut css i (stop + 1)) :: go (stop + 1)
    else
      let close = next css (( = ) '}') (stop + 1) in
      let head = cut css i stop and body = cut css (stop + 1) close in
      let is name = String.starts_with ~prefix:name (String.trim head) in
      let rule =
        if List.exists is [ "@media"; "@supports"; "@container" ] then Within (head, rules body)
        else if is "@" || is "/" then Always (cut css i (min n (close + 1)))
        else For (selectors head 0, "{" ^ body ^ "}")
      in
      rule :: go (close + 1)
  in
  go 0

(* The rules for elements that have, of all classes, those of which [has] says yes *)
let rec add into has rules =
  List.iter
    (function
      | Always text -> Buffer.add_string into text
      | For (selectors, body) -> (
        match List.filter (fun (_, classes) -> List.for_all has classes) selectors with
        | [] -> ()
        | those -> List.iteri (fun i (selector, _) -> if i > 0 then Buffer.add_char into ','; Buffer.add_string into selector) those; Buffer.add_string into body)
      | Within (head, inner) ->
        let before = Buffer.length into in
        Buffer.add_string into head; Buffer.add_char into '{';
        let empty = Buffer.length into in
        add into has inner;
        if Buffer.length into = empty then Buffer.truncate into before else Buffer.add_char into '}')
    rules

let%test "of a style only what somebody on the page has the classes for" =
  let of_ css = let into = Buffer.create 64 in add into (fun name -> name = "a" || name = "b") (rules css); Buffer.contents into in
  of_ ".a{x:y}.c{x:y}.a .c,.b>p,p{x:y}.a.b:not(.c){x:y}" = ".a{x:y}.b>p,p{x:y}.a.b:not(.c){x:y}"
  && of_ "@media (min-width:1px){.c{x:y}}@media print{.c{x:y}.a{x:y}}@keyframes c{to{x:y}}" = "@media print{.a{x:y}}@keyframes c{to{x:y}}"
  && of_ {|.a[title=".c,{"]{content:"}.c"}:is(.a,.c){x:y}.c{&.a{x:y}}.\63 {x:y}@import "c";|} = {|.a[title=".c,{"]{content:"}.c"}:is(.a,.c){x:y}.\63 {x:y}@import "c";|}

let read css =
  let rec go from t =
    match index_of css from "*/" with
    | None -> t
    | Some close ->
      let next = index_of css close "/*~" in
      let until = Option.value next ~default:(String.length css) in
      let text = String.sub css (close + 2) (until - close - 2) in
      let t =
        match String.split_on_char ' ' (String.sub css (from + 3) (close - from - 3)) with
        | [ scope ] -> { t with scoped = (scope, (text, rules text)) :: t.scoped }
        | island :: scopes -> { t with islands = (island, scopes) :: t.islands }
        | [] -> t
      in
      (match next with None -> t | Some next -> go next t)
  in
  match index_of css 0 "/*~" with
  | None -> { always = css; islands = []; scoped = [] }
  | Some first ->
    let t = go first { always = String.sub css 0 first; islands = []; scoped = [] } in
    { t with scoped = List.rev t.scoped }

(* An app has one text, which stays the same as long as it runs *)
let last = ref ("", { always = ""; islands = []; scoped = [] })
let known css = match !last with text, sheets when text == css -> sheets | _ -> let sheets = read css in last := (css, sheets); sheets

type page = { scopes : (string, unit) Hashtbl.t; classes : (string, unit) Hashtbl.t; islands_on_it : (string, unit) Hashtbl.t }

(* What the elements of a page have in the attributes that matter here. A page has thousands of them and few that differ, so a value is looked into once *)
let look_at body =
  let n = String.length body in
  let page = { scopes = Hashtbl.create 64; classes = Hashtbl.create 256; islands_on_it = Hashtbl.create 8 } and seen = Hashtbl.create 256 in
  let is name at =
    let k = String.length name in
    let rec same i = i = k || (String.unsafe_get body (at - k + i) = String.unsafe_get name i && same (i + 1)) in
    at >= k && same 0
  in
  let rec quote i = if i < n && String.unsafe_get body i <> '"' then quote (i + 1) else i in
  let value from = String.sub body from (quote from - from) in
  let rec go i =
    if i < n - 1 then
      (* a text may have the same signs in it, so nothing is skipped *)
      if String.unsafe_get body i <> '=' || String.unsafe_get body (i + 1) <> '"' then go (i + 1)
      else (
        (match if i = 0 then ' ' else String.unsafe_get body (i - 1) with
         | 'r' when is " data-fur" i -> Hashtbl.replace page.scopes (value (i + 2)) ()
         | 's' when is " class" i ->
           let classes = value (i + 2) in
           if not (Hashtbl.mem seen classes) then (Hashtbl.replace seen classes (); List.iter (fun one -> Hashtbl.replace page.classes one ()) (String.split_on_char ' ' classes))
         | 'd' when is " data-island" i -> Hashtbl.replace page.islands_on_it (value (i + 2)) ()
         | _ -> ());
        go (i + 2))
  in
  go 0;
  page

let of_page css body =
  match known css with
  | { scoped = []; _ } -> css
  | { always; islands; scoped } ->
    let there = look_at body and lively = Hashtbl.create 32 in
    List.iter (fun (island, scopes) -> if Hashtbl.mem there.islands_on_it island then List.iter (fun scope -> Hashtbl.replace lively scope ()) scopes) islands;
    let page = Buffer.create 16_384 in
    Buffer.add_string page always;
    List.iter (fun (scope, (text, rules)) -> if Hashtbl.mem lively scope then Buffer.add_string page text else if Hashtbl.mem there.scopes scope then add page (Hashtbl.mem there.classes) rules) scoped;
    Buffer.contents page

let%test "a page has the styles of what stands on it, and of all that its islands may show" =
  let css = "p{}/*~oracle fb fc*//*~fa*/.a{x:y}.z{x:y}/*~fb*/.b{x:y}.b2{x:y}/*~fc*/.c{x:y}/*~fd*/.d{x:y}" in
  of_page css {|<b data-fur="fa" class="u a">=</b> a="fd|} = "p{}.a{x:y}"
  && of_page css {|x="<b class="a" data-fur="fa">|} = "p{}.a{x:y}"
  && of_page css {|<fur-island data-island="oracle"><i data-fur="fb"></i></fur-island>|} = "p{}.b{x:y}.b2{x:y}.c{x:y}"
  && of_page css "" = "p{}" && of_page ".x{} /* no marks */" "" = ".x{} /* no marks */"

let%prop "whatever stands in it, nothing fails" = fun (css : string) (body : string) -> ignore (of_page ("/*~" ^ css) body : string); true
