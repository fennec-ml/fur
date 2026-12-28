(** Timestamps as dates and times for a page, in UTC and the same on both sides. An instant is the number of seconds since 1970, as {!Fur.now} gives it and
    [Unix.gettimeofday].

    {@ocaml mlx[
      let sent ~at () = <time datetime={Time.iso at}>{Time.clock at}</time>
      let touched at = Time.ago ~now:(now ()) at
      let a_week_ago () = now () -. Time.days 7
    ]} *)

(** {1 Spans, in seconds} *)

val minutes : int -> float
val hours : int -> float
val days : int -> float

(** {1 As a text} *)

(** A timestamp as a date: ["2026-12-20"], as [<input type="date">] has it. *)
val date : float -> string

(** Its time: ["14:05"]. *)
val clock : float -> string

(** ["2026-12-20 14:05"] *)
val datetime : float -> string

(** ["Dec 20, 14:05"] *)
val short : float -> string

(** ["December 20"], for what comes back each year: a birthday, a season. *)
val month_day : float -> string

(** ["December 20, 2026"] *)
val long : float -> string

(** ["2026-12-20T14:05:09Z"], for [<time datetime>], JSON and feeds. *)
val iso : float -> string

(** ["Sun, 20 Dec 2026 14:05:09 GMT"], for RSS and HTTP. *)
val rfc822 : float -> string

(** How long ago it was, by the calendar: ["today"], ["yesterday"], ["5 days ago"]. What is still to come is ["today"]. *)
val ago : now:float -> float -> string

(** How {!short}, {!month_day}, {!long} and {!ago} are said, given in English: for a page in another language. *)
val say : (string -> string) ref

(** {1 From a text} *)

(** ["2026-12-20"] at midnight, ["2026-12-20 14:05"] or ["2026-12-20T14:05:09Z"]. [None] for whatever no calendar has, as ["2026-02-29"]. *)
val parse : string -> float option

(** {1 The calendar} *)

(** The year, the month from 1, and the day from 1. *)
val civil : float -> int * int * int

(** Monday is 0. *)
val weekday : float -> int

val month_names : string array
val weekday_names : string array

(** [days_in_month 2028 2] is 29. *)
val days_in_month : int -> int -> int
