open Reactive
open Markup

(* The setup runs once, and the props stay current.

   A parent that renders again has a new description of its child, and with it new props. The child stays, with its signals and timers, so its setup must not run
   again. The props lie in a cell of the child, which its markup and its handlers read. To fill it, the reconciler runs the new setup in FEED mode: its arguments are
   evaluated, {!props} puts them into the cell that is there, and the setup ends before it has begun. [eq] compares field by field with [==]: if a parent has
   nothing new, the child does not render. *)
let feeding : (Obj.t -> unit) option ref = ref None        (* reconcile → props: deliver, don't set up *)
let feed_slot : (Obj.t -> unit) option ref option ref = ref None   (* instantiate ← props: the cell's setter *)

let props ~eq p k =
  match !feeding with
  | Some deliver ->
    feeding := None;
    deliver (Obj.repr p);
    fun () -> frag []
  | None ->
    let cell = signal ~eq p in
    (match !feed_slot with
     | Some slot -> feed_slot := None; slot := Some (fun x -> set cell (Obj.obj x))
     | None -> ());
    k cell
