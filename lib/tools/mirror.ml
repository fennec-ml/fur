let write ~folder ~path ~into =
  let folders = List.sort_uniq compare (List.map Filename.dirname (Files.mlx folder)) in
  let copy inside = Printf.sprintf "(copy_files# (files %%{project_root}/%s/*.mlx))\n" (if inside = "." then path else path ^ "/" ^ inside) in
  Files.write (Filename.concat into "dune.inc") (Printf.sprintf "; Every .mlx of %s, for the browser.\n" path ^ String.concat "" (List.map copy folders))

let%test "a mirror has each folder with components, and none twice" =
  Hunt_unit.with_files [ ("a.mlx", ""); ("b.mlx", ""); ("forms/deep/c.mlx", ""); ("notes/d.md", "") ] @@ fun folder ->
  write ~folder ~path:"web/components" ~into:folder;
  let made = Files.read (Filename.concat folder "dune.inc") in
  List.filter (( <> ) "") (List.tl (String.split_on_char '\n' made))
  = [ "(copy_files# (files %{project_root}/web/components/*.mlx))"; "(copy_files# (files %{project_root}/web/components/forms/deep/*.mlx))" ]
