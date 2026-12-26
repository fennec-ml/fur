(* Takes the examples out of the documentation, for the compiler to read.

   What one of them defines is there for the next ones on the same page of doc/ and in the README, as for whoever reads it. *)

let read path = In_channel.with_open_bin path In_channel.input_all

let starts part text at = at + String.length part <= String.length text && String.sub text at (String.length part) = part

(* the line where each begins, and what it is *)
let between openings closing path =
  let text = read path in
  let line at = 1 + String.fold_left (fun n c -> if c = '\n' then n + 1 else n) 0 (String.sub text 0 at) in
  let rec find part at = if starts part text at then at else find part (at + 1) in
  let rec go at =
    if at >= String.length text then []
    else
      match List.find_opt (fun opening -> starts opening text at) openings with
      | None -> go (at + 1)
      | Some opening ->
        let first = at + String.length opening in
        let last = find closing first in
        (line first, String.sub text first (last - first)) :: go (last + String.length closing)
  in
  go 0

let of_ocaml path = if Filename.check_suffix path ".md" then between [ "```ocaml\n" ] "\n```" path else between [ "{["; "{@ocaml mlx[" ] "]}" path

(* A mistake is told with the place where it is. Nothing of it is run. *)
let print path =
  let begin_ () = print_string "module _ = struct open Names\n" in
  let example (line, text) = Printf.printf "\n# %d %S\n%s\n" line path text in
  if Filename.check_suffix path ".mli" then List.iter (fun it -> begin_ (); example it; print_string "\nend\n") (of_ocaml path)
  else (begin_ (); List.iter example (of_ocaml path); print_string "\nend\n")

(* dune's own copies of them, already read by a ppx, are among the files *)
let () = List.iter print (List.filter (fun path -> not (Filename.check_suffix path ".pp.mli")) (List.tl (Array.to_list Sys.argv)))
