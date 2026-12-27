(* A call is a connection. First the caller says what he wants, as one text with its length before it. Then the copy says its number and whatever it has to say, and when it has ended the program says how, for nobody
   else knows: a zero and the code. *)

let version = "1"
let remove file = try Unix.unlink file with Unix.Unix_error _ -> ()

let rec again f = try f () with Unix.Unix_error (EINTR, _, _) -> again f
let write line text = let rec go from = if from < String.length text then go (from + again (fun () -> Unix.write_substring line text from (String.length text - from))) in go 0

(* ---- in the program ---- *)

exception Gone

let read_exactly line length =
  let text = Bytes.create length in
  let rec go from = if from < length then match again (fun () -> Unix.read line text from (length - from)) with 0 -> raise Gone | n -> go (from + n) in
  go 0;
  Bytes.unsafe_to_string text

let digits = 8

let rec split n = function
  | rest when n = 0 -> ([], rest)
  | one :: rest -> let some, rest = split (n - 1) rest in (one :: some, rest)
  | [] -> raise Gone

(* In the copy: it becomes the program that was asked for. *)
let become line =
  match String.split_on_char '\000' (read_exactly line (int_of_string (read_exactly line digits))) with
  | said :: folder :: output :: count :: rest when said = version ->
    let settings, words = split (int_of_string count) rest in
    List.iter (fun setting -> match String.index_opt setting '=' with Some i -> Unix.putenv (String.sub setting 0 i) (String.sub setting (i + 1) (String.length setting - i - 1)) | None -> ()) settings;
    write line (string_of_int (Unix.getpid ()) ^ "\n");
    let nothing = Unix.openfile "/dev/null" [ O_RDWR; O_CLOEXEC ] 0 in
    let out = if output = "" then nothing else Unix.openfile output [ O_WRONLY; O_CREAT; O_TRUNC; O_CLOEXEC ] 0o644 in
    Unix.dup2 ~cloexec:false nothing Unix.stdin;
    Unix.dup2 ~cloexec:false out Unix.stdout;
    Unix.dup2 ~cloexec:false line Unix.stderr;
    List.iter Unix.close [ line; nothing ];
    if output <> "" then Unix.close out;
    Unix.chdir folder;
    words
  | _ -> raise Gone

let words ?also () =
  let calls = Unix.dup ~cloexec:true Unix.stdin in
  (* the caller has the other end of it as long as he is there, however he ends *)
  let caller = Unix.dup ~cloexec:true Unix.stdout in
  Unix.dup2 ~cloexec:false Unix.stderr Unix.stdout;
  let ended, ends = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock ends;
  let on_end = Sys.signal Sys.sigchld (Signal_handle (fun _ -> try ignore (Unix.write_substring ends "." 0 1) with Unix.Unix_error _ -> ())) in
  let lines = Hashtbl.create 8 in
  let rec reap () =
    match again (fun () -> Unix.waitpid [ WNOHANG ] (-1)) with
    | 0, _ | (exception Unix.Unix_error _) -> ()
    | pid, status ->
      Option.iter
        (fun line ->
          Hashtbl.remove lines pid;
          (match status with WEXITED code -> (try write line (Printf.sprintf "\000%d" code) with Unix.Unix_error _ -> ()) | WSIGNALED _ | WSTOPPED _ -> ());
          Unix.close line)
        (Hashtbl.find_opt lines pid);
      reap ()
  in
  let rec attend () =
    match Unix.select (calls :: ended :: caller :: Option.fold ~none:[] ~some:(fun (news, _) -> [ news ]) also) [] [] (-1.) with
    | exception Unix.Unix_error (EINTR, _, _) -> attend ()
    | ready, _, _ ->
      if List.mem caller ready then begin
        (match Unix.getsockname calls with ADDR_UNIX address -> remove address | ADDR_INET _ -> () | exception Unix.Unix_error _ -> ());
        Unix._exit 0
      end;
      if List.mem ended ready then (ignore (Unix.read ended (Bytes.create 64) 0 64); reap ());
      (* before the next copy is made, for that one is to have it *)
      Option.iter (fun (news, take) -> if List.mem news ready then take ()) also;
      if List.mem calls ready then
        match Unix.accept ~cloexec:true calls with
        | exception Unix.Unix_error _ -> attend ()
        | line, _ -> (
          match Unix.fork () with
          | 0 ->
            Sys.set_signal Sys.sigchld on_end;
            Sys.set_signal Sys.sigpipe Signal_default;
            Hashtbl.iter (fun _ line -> Unix.close line) lines;
            List.iter Unix.close [ calls; caller; ended; ends ];
            (* without a word of how it ended the caller knows that this was nothing *)
            (try become line with _ -> Unix.kill (Unix.getpid ()) Sys.sigkill; [])
          | pid -> Hashtbl.replace lines pid line; attend ())
      else attend ()
  in
  Sys.set_signal Sys.sigpipe Signal_ignore;
  attend ()

(* ---- for the one who calls it ---- *)

type t = { pid : int option; address : string; here : Unix.file_descr (* open as long as we are there *) }

let count = ref 0

(* The place where it is called is there before the program is: who calls meanwhile is heard when it has come up. When it is gone, so is the place. *)
let start words =
  incr count;
  (* the way of a socket has a hundred letters at most *)
  let address = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "copies-%d-%d" (Unix.getpid ()) !count) in
  remove address;
  let calls = Unix.socket ~cloexec:true PF_UNIX SOCK_STREAM 0 in
  let nothing = Unix.openfile "/dev/null" [ O_WRONLY; O_CLOEXEC ] 0 in
  let there, here = Unix.pipe ~cloexec:true () in
  Fun.protect ~finally:(fun () -> List.iter Unix.close [ calls; nothing; there ]) @@ fun () ->
  let run () =
    Unix.bind calls (ADDR_UNIX address);
    Unix.listen calls 128;
    Unix.create_process (List.hd words) (Array.of_list words) calls there nothing
  in
  { address; here; pid = (try Some (run ()) with Unix.Unix_error _ -> None) }

let call t ~folder ?(settings = []) ?(output = "") words =
  let line = Unix.socket ~cloexec:true PF_UNIX SOCK_STREAM 0 in
  let text = String.concat "\000" (version :: folder :: output :: string_of_int (List.length settings) :: (List.map (fun (name, value) -> name ^ "=" ^ value) settings @ words)) in
  (* one that ends just now is no reason for the caller to end *)
  let before = Sys.signal Sys.sigpipe Signal_ignore in
  match
    Fun.protect ~finally:(fun () -> Sys.set_signal Sys.sigpipe before) @@ fun () ->
    Unix.connect line (ADDR_UNIX t.address);
    write line (Printf.sprintf "%0*d%s" digits (String.length text) text)
  with
  | () -> Some line
  | exception Unix.Unix_error _ -> Unix.close line; None

type ending = { code : int; said : string }

let ending text =
  match (String.index_opt text '\n', String.rindex_opt text '\000') with
  | Some first, Some last when first < last -> Option.map (fun code -> { code; said = String.sub text (first + 1) (last - first - 1) }) (int_of_string_opt (String.sub text (last + 1) (String.length text - last - 1)))
  | _ -> None

let stop line said =
  Unix.clear_nonblock line;
  let piece = Bytes.create 4096 in
  let more () = match again (fun () -> Unix.read line piece 0 4096) with 0 | (exception Unix.Unix_error _) -> None | n -> Some (Bytes.sub_string piece 0 n) in
  let rec number said = match String.index_opt said '\n' with Some i -> int_of_string_opt (String.sub said 0 i) | None -> Option.bind (more ()) (fun text -> number (said ^ text)) in
  Option.iter (fun pid -> try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ()) (number said);
  (* the program hangs up when the copy is no more *)
  let rec wait () = if more () <> None then wait () in
  wait ();
  Unix.close line

let close t =
  remove t.address;
  Unix.close t.here;
  Option.iter (fun pid -> (try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ()); ignore (try again (fun () -> Unix.waitpid [] pid) with Unix.Unix_error _ -> (0, WEXITED 0))) t.pid
