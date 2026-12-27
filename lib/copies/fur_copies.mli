(** A program that is called again and again, and is started once.

    What is linked from many modules takes ten to thirty milliseconds before it does anything, and a preprocessor then works for one. Here it is started, waits, and makes a copy of
    itself for each call, which takes a millisecond. The copy goes on as if it had been started with the words of the call, and ends as such a program ends. So nothing is left of one call when the
    next one comes, and a program needs no more for it than one line:

    {[
      let run = function [ "--version" ] -> print_endline "1" | _ -> exit 2
      let () = match List.tl (Array.to_list Sys.argv) with [ "copies" ] -> run (Fur_copies.words ()) | words -> run words
    ]}

    Whoever calls it does so in a loop of his own, and nothing waits:

    {[
      let program = Fur_copies.start [ "/opt/bin/fur"; "copies" ] in
      match Fur_copies.call program ~folder:"/home/me/shop" ~output:"/tmp/card.ml" [ "mlx"; "web/card.mlx" ] with
      | None -> prerr_endline "start it as any other program"
      | Some line -> print_string (In_channel.input_all (Unix.in_channel_of_descr line))
    ]} *)

(** {1 In the program} *)

val words : ?also:Unix.file_descr * (unit -> unit) -> unit -> string list
(** Comes back in the copies alone, once in each, with the words of its call. It stands in the folder of the call and has its environment, what it prints goes where the caller wants it, and what it says on stderr goes to the caller.
    The program itself ends with the one that started it. To be called before there is a second thread or domain, and with nothing in the buffers of stdout.

    What a copy does is gone with it. When it has found something that all later ones could use, it can write so into a pipe that the program made before: with [also:(ear, take)] the program calls [take] whenever there is
    something to read from [ear], before it makes the next copy. *)

(** {1 For the one who calls it} *)

type t

val start : string list -> t
(** The program and the words with which it comes to {!words}. It can be called at once. One that cannot be started, or never comes there, is no error: its calls have no {!ending}. *)

val call : t -> folder:string -> ?settings:(string * string) list -> ?output:string -> string list -> Unix.file_descr option
(** Something to read on what this gives means that there is news, and its end that the copy has ended. The folder and the file for what it prints are whole paths; without a file nobody
    gets that. [settings] are added to the environment. [None]: the program is gone. *)

type ending = { code : int; said : string  (** on stderr *) }

val ending : string -> ending option
(** Of all that was read until the end. [None]: no copy was made or it was killed, so nobody knows anything of this call. *)

val stop : Unix.file_descr -> string -> unit
(** Ends a copy that nobody wants any more, of which this has been read, and closes the line. When this comes back it does nothing any longer. *)

val close : t -> unit
