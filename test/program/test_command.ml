(* [fur mlx], as dune runs it *)
let run source =
  let path name = Filename.concat (Sys.getcwd ()) ("command_" ^ name) in
  let file = path "card.mlx" and out = path "out" and err = path "err" in
  Out_channel.with_open_bin file (fun c -> output_string c source);
  let code = Sys.command (Filename.quote_command "../../bin/fur.exe" ~stdout:out ~stderr:err [ "mlx"; file ]) in
  let read f = In_channel.with_open_bin f In_channel.input_all in
  (code, read out, read err, file)

let has = Hunt_unit.contains

let%test "a file becomes the tree that the compiler reads, and nothing is told" =
  let code, out, err, _ = run "let v = <p>hello world {1 + 2}</p>" in
  code = 0 && err = "" && String.starts_with ~prefix:Config.ast_impl_magic_number out

let%test "a mistake is told as the compiler tells one" =
  let code, out, err, file = run "let v = <p>oops here {1 +" in
  code = 1 && out = "" && has err (Printf.sprintf "File \"%s\", line 1" file) && has err "Error: "

let%test "a mistake in a copy is told of the file that somebody wrote" =
  let code, _, err, file = run "# 1 \"web/components/card.mlx\"\nlet a = 1\nlet v = <p>oops here {1 +" in
  code = 1 && has err "\"web/components/card.mlx\", line 2" && not (has err file)

let () = exit (Hunt_unit.run ())
