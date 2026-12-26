(* dune exec examples/site/site.exe public
   writes the site into a folder. A server of your own does the same with a path of a request: Fur_ssr.handler gives it the page. *)

let page path =
  match Fur_ssr.handler ~styles:Styles.css ~mounts:[ Pages.Routes.mount ] path with
  | None -> failwith (path ^ " is nobody's")
  | Some page -> ( match page () with `Html (_, html) -> html | `Json (_, text) | `Text (_, text) -> text)

let rec make_folder folder =
  if not (Sys.file_exists folder) then begin
    make_folder (Filename.dirname folder);
    Sys.mkdir folder 0o755
  end

let write into path text =
  let file = into ^ path in
  make_folder (Filename.dirname file);
  Out_channel.with_open_bin file (fun out -> output_string out text)

let () =
  let into = if Array.length Sys.argv = 2 then Sys.argv.(1) else (prerr_endline "site.exe FOLDER"; exit 2) in
  let built file = In_channel.with_open_bin (Filename.concat (Filename.dirname Sys.executable_name) file) In_channel.input_all in
  let paths = Pages.Paths.root () :: Pages.Paths.about () :: List.map (fun name -> Pages.Paths.foxes_name ~name) Den.all in
  List.iter (fun path -> write into (Filename.concat path "index.html") (page path)) paths;
  write into "/404.html" (page "/nowhere");
  write into "/theme.css" (built "theme.css");
  write into (Fur.Mount.script Pages.Routes.mount) (built "browser.bc.js")
