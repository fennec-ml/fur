(* The head of the page follows what its components say of it. The server has marked every tag with its key, and the first run finds them all
   by these: so nothing flickers, no title is there twice, and no script runs again. *)

open Fur
open Fur_js

let mark = "data-fh"

let start () =
  let head = get document "head" and html = get document "documentElement" in
  (* the language of the document itself, for pages that say none *)
  let language = attribute html "lang" in
  let there_now : Fur_js.t Fur_platform.Table.t = Fur_platform.Table.create () in
  let marked = call head "querySelectorAll" [| text ("[" ^ mark ^ "]") |] in
  for i = 0 to int_of_float (to_number (get marked "length")) - 1 do
    let element = call marked "item" [| number (float_of_int i) |] in
    Option.iter (fun key -> if key <> "" then Fur_platform.Table.set there_now key element) (attribute element mark)
  done;
  let write element (tag : Head.tag) =
    let attributes = List.iter (fun (name, v) -> set_attribute element name v) and body s = set element "textContent" (text s) in
    match tag with
    | Title s -> body s
    | Meta all | Link all -> attributes all
    | Script (all, s) -> attributes all; body s
    | Json_ld s -> set_attribute element "type" "application/ld+json"; body s
    | Lang _ -> ()
  in
  let add key (tag : Head.tag) =
    let name = match tag with Title _ -> "title" | Meta _ -> "meta" | Link _ -> "link" | Script _ | Json_ld _ | Lang _ -> "script" in
    let element = call document "createElement" [| text name |] in
    write element tag;
    set_attribute element mark key;
    ignore (call head "appendChild" [| element |]);
    Fur_platform.Table.set there_now key element
  in
  (* as long as the page is there *)
  let (_stop : unit -> unit) =
    Fur.watch (fun () ->
        let languages, tags = List.partition (function Head.Lang _ -> true | _ -> false) (Head.resolve (Fur.get (Head.sources ()))) in
        (match (languages, language) with
        | Lang l :: _, _ | _, Some l -> set_attribute html "lang" l
        | _, None -> remove_attribute html "lang");
        let tags = List.map (fun tag -> (Head.tag_key tag, tag)) tags in
        List.iter (fun (key, tag) -> match Fur_platform.Table.find there_now key with Some element -> write element tag | None -> add key tag) tags;
        let gone = ref [] in
        Fur_platform.Table.iter (fun key element -> if not (List.mem_assoc key tags) then gone := (key, element) :: !gone) there_now;
        List.iter (fun (key, element) -> ignore (call element "remove" [||]); Fur_platform.Table.remove there_now key) !gone)
  in
  ()
