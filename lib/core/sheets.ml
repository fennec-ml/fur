(* The styles of an app are one text, and [fur styles] has written into it what belongs to whom: before those of a file stands its scope, "/*~fur-1a2b3c*/", and at the
   beginning, for each island, the scopes of all that it may ever show, "/*~oracle fur-1a2b3c fur-4d5e6f*/". So a page that boots no app can have its own and no others. *)

type t = { always : string; islands : (string * string list) list; scoped : (string * string) list }

let index_of text from part =
  let n = String.length part and last = String.length text in
  let rec same k i = k = n || (String.unsafe_get text (i + k) = String.unsafe_get part k && same (k + 1) i) in
  let rec go i = if i + n > last then None else if same 0 i then Some i else go (i + 1) in
  go from

let read css =
  let rec go from t =
    match index_of css from "*/" with
    | None -> t
    | Some close ->
      let next = index_of css close "/*~" in
      let until = Option.value next ~default:(String.length css) in
      let rules = String.sub css (close + 2) (until - close - 2) in
      let t =
        match String.split_on_char ' ' (String.sub css (from + 3) (close - from - 3)) with
        | [ scope ] -> { t with scoped = (scope, rules) :: t.scoped }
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

(* The values that an attribute has in the HTML, each once *)
let values body names found =
  let ends_here at name = let n = String.length name in at >= n && (let rec same k = k = n || (String.unsafe_get body (at - n + k) = String.unsafe_get name k && same (k + 1)) in same 0) in
  let rec go from =
    match String.index_from_opt body from '=' with
    | Some at when at + 1 < String.length body ->
      (if body.[at + 1] = '"' && List.exists (ends_here at) names then
         match String.index_from_opt body (at + 2) '"' with Some close -> Hashtbl.replace found (String.sub body (at + 2) (close - at - 2)) () | None -> ());
      go (at + 1)
    | _ -> ()
  in
  go 0

let of_page css body =
  match known css with
  | { scoped = []; _ } -> css
  | { always; islands; scoped } ->
    let found = Hashtbl.create 64 in
    values body [ "data-fur"; "data-island" ] found;
    List.iter (fun (island, scopes) -> if Hashtbl.mem found island then List.iter (fun scope -> Hashtbl.replace found scope ()) scopes) islands;
    always ^ String.concat "" (List.filter_map (fun (scope, rules) -> if Hashtbl.mem found scope then Some rules else None) scoped)

let%test "a page has the styles of what stands on it, and of all that its islands may show" =
  let css = "p{}/*~oracle fur-b fur-c*//*~fur-a*/.a{}/*~fur-b*/.b{}/* said */ .b2{}/*~fur-c*/.c{}/*~fur-d*/.d{}" in
  of_page css {|<b data-fur="fur-a">=</b> a="fur-d|} = "p{}.a{}" && of_page css {|<fur-island data-island="oracle"><i data-fur="fur-b"></i></fur-island>|} = "p{}.b{}/* said */ .b2{}.c{}"
  && of_page css "" = "p{}" && of_page ".x{} /* no marks */" "" = ".x{} /* no marks */"

let%prop "whatever stands in it, nothing fails" = fun (css : string) (body : string) -> ignore (of_page ("/*~" ^ css) body : string); true
