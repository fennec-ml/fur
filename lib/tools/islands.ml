let says line part =
  let n = String.length part in
  let rec at i = i + n <= String.length line && (String.sub line i n = part || at (i + 1)) in
  at 0

let is_one source =
  List.exists
    (fun line -> String.starts_with ~prefix:"let island" line && (says line "Island.v " || says line "Island.plain "))
    (String.split_on_char '\n' source)

let of_components folder =
  Files.mlx folder
  |> List.filter (fun file -> is_one (Files.read (Filename.concat folder file)))
  |> List.map (fun file -> String.capitalize_ascii (Filename.chop_suffix (Filename.basename file) ".mlx"))
  |> List.sort compare

let boot modules = Printf.sprintf "let () = Fur_islands.start [ %s ]\n" (String.concat "; " (List.map (Printf.sprintf "Fur.Island.pack %s.island") modules))

let%test "an island says so at the top of its file" =
  Hunt_unit.with_files
    [ ("oracle.mlx", "type props = { deck : string }\nlet island = Island.v __FILE__ json make\n"); ("sub/blend_builder.mlx", "let island = Fur.Island.plain __FILE__ make");
      ("local.mlx", "let make () =\n  let island = Island.plain __FILE__ inner in\n  <p/>"); ("card.mlx", "(* not Island.v *)\nlet make () = <p/>") ]
  @@ fun folder ->
  of_components folder = [ "Blend_builder"; "Oracle" ]
  && boot [ "A"; "B" ] = "let () = Fur_islands.start [ Fur.Island.pack A.island; Fur.Island.pack B.island ]\n"
