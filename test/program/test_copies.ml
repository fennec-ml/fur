(* The program fur, started once and called often: each call has to come out as if it had been started for it. *)

let fur = Unix.realpath "../../bin/fur.exe"

let read_all line =
  let text = Buffer.create 256 and piece = Bytes.create 4096 in
  let rec go () = match Unix.read line piece 0 4096 with 0 | (exception Unix.Unix_error (ECONNRESET, _, _)) -> () | n -> Buffer.add_subbytes text piece 0 n; go () in
  go ();
  Unix.close line;
  Buffer.contents text

let%fixture in_a_folder f =
  Hunt_unit.with_files
    [ ("card.mlx", "let view = <p>\"a\"</p>\n"); ("list.mlx", String.concat "" (List.init 400 (Printf.sprintf "let v%d = <li class=\"x\">\"b\"</li>\n"))); ("wrong.mlx", "let view = <p>\n") ]
    (fun folder ->
      let folder = Unix.realpath folder in
      let program = Fur_copies.start [ fur; "copies" ] in
      Fun.protect ~finally:(fun () -> Fur_copies.close program) (fun () -> f folder program))

let%fixture alone folder words =
  let at = Filename.concat folder in
  let code = Sys.command (Printf.sprintf "cd %s && %s" (Filename.quote folder) (Filename.quote_command fur ~stdout:(at "out") ~stderr:(at "err") words)) in
  let read file = In_channel.with_open_bin (at file) In_channel.input_all in
  (code, read "err", read "out")

let%test_unit "a call comes out as the program itself does [budget 5s: starts programs]" =
  in_a_folder (fun folder program ->
      let call i words = Option.get (Fur_copies.call program ~folder ~output:(Filename.concat folder (Printf.sprintf "out%d" i)) words) in
      let calls = [ [ "mlx"; "card.mlx" ]; [ "mlx"; "list.mlx" ]; [ "mlx"; "wrong.mlx" ]; [ "mlx"; "nowhere.mlx" ]; [ "islands"; "." ]; [ "what" ]; [ "mlx"; "card.mlx" ] ] in
      (* all of them at once *)
      let lines = List.mapi call calls in
      List.iteri
        (fun i (words, line) ->
          let what = String.concat " " words in
          let code, said, printed = alone folder words in
          (match Fur_copies.ending (read_all line) with
           | None -> Hunt_unit.check (what ^ " has an end") false
           | Some ending -> Hunt_unit.check_eq what ~expected:(string_of_int code ^ said) ~got:(string_of_int ending.code ^ ending.said));
          Hunt_unit.check (what ^ " prints the same") (In_channel.with_open_bin (Filename.concat folder (Printf.sprintf "out%d" i)) In_channel.input_all = printed))
        (List.combine calls lines))

let%test_unit "nothing is known of a call when there is no copy [budget 5s: starts programs]" =
  let asked words = let program = Fur_copies.start words in Fun.protect ~finally:(fun () -> Fur_copies.close program) (fun () -> Option.bind (Fur_copies.call program ~folder:"/" [ "mlx"; "a" ]) (fun line -> Fur_copies.ending (read_all line))) in
  Hunt_unit.check "it is not there" (asked [ "/no/such/program" ] = None);
  let temporary = Filename.get_temp_dir_name () in
  Filename.set_temp_dir_name ("/tmp/" ^ String.make 120 'a');
  Fun.protect ~finally:(fun () -> Filename.set_temp_dir_name temporary) (fun () -> Hunt_unit.check "there is no place to call it at" (asked [ fur; "copies" ] = None));
  Hunt_unit.check "it knows nothing of calls" (asked [ "/usr/bin/true" ] = None);
  Hunt_unit.check "it says something of its own" (asked [ fur; "what" ] = None)

let%test_unit "one that nobody wants any more does nothing afterwards [budget 5s: starts programs]" =
  in_a_folder (fun folder program ->
      let fifo = Filename.concat folder "slow.mlx" in
      Unix.mkfifo fifo 0o600;
      (* it reads, and nobody writes *)
      let line = Option.get (Fur_copies.call program ~folder ~output:(Filename.concat folder "out") [ "mlx"; "slow.mlx" ]) in
      Fur_copies.stop line "";
      let line = Option.get (Fur_copies.call program ~folder [ "mlx"; "card.mlx" ]) in
      Hunt_unit.check "and the next one is served" (Option.map (fun (e : Fur_copies.ending) -> e.code) (Fur_copies.ending (read_all line)) = Some 0))

let%test_unit "it ends with the one that started it, and leaves nothing [budget 10s: waits until it has noticed]" =
  Hunt_unit.with_files [] (fun folder ->
      let folder = Unix.realpath folder in
      (match Unix.fork () with
       | 0 ->
         Filename.set_temp_dir_name folder;
         ignore (Fur_copies.start [ fur; "copies" ]);
         Unix._exit 0
       | pid -> ignore (Unix.waitpid [] pid));
      let rec wait n = if Sys.readdir folder <> [||] && n > 0 then (Unix.sleepf 0.1; wait (n - 1)) in
      wait 80;
      Hunt_unit.check "nothing is left" (Sys.readdir folder = [||]))

(* A program of our own, for fur learns nothing: each copy says what is known and adds its word. *)
let learns () =
  let known = ref "" in
  let news, tell = Unix.pipe ~cloexec:true () in
  let take () = let piece = Bytes.create 64 in known := !known ^ Bytes.sub_string piece 0 (Unix.read news piece 0 64) in
  let words = Fur_copies.words ~also:(news, take) () in
  prerr_string !known;
  let said = String.concat " " words ^ "." in
  ignore (Unix.write_substring tell said 0 (String.length said));
  exit 0

let%test_unit "what a copy has found out the later ones know [budget 2s: starts programs]" =
  let program = Fur_copies.start [ Unix.realpath Sys.executable_name; "learns" ] in
  Fun.protect ~finally:(fun () -> Fur_copies.close program) @@ fun () ->
  let call word = Option.map (fun (e : Fur_copies.ending) -> e.said) (Fur_copies.ending (read_all (Option.get (Fur_copies.call program ~folder:"/" [ word ])))) in
  let heard = List.map call [ "a"; "b"; "c" ] in
  Hunt_unit.check "each has what was said before it" (heard = [ Some ""; Some "a."; Some "a.b." ])

let () = if Array.to_list Sys.argv |> List.tl = [ "learns" ] then learns () else exit (Hunt_unit.run ())
