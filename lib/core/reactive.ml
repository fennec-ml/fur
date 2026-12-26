(* Signals, and what runs again when one changes. A signal that the setup of a component makes belongs to that instance, one of a
   module to everybody: one primitive, and where it stands decides. *)

module Platform = Fur_platform

(* [dirty]: it is in the queue already. [alive]: nobody has disposed of it since it was put there. [epoch] and [runs] count how often it ran in this flush, so an
   effect that sets what it reads ends after [reentry_cap] rounds. *)
type reaction =
  { run : unit -> unit; mutable deps : psig list;
    mutable dirty : bool; mutable alive : bool; mutable epoch : int; mutable runs : int }
(* [subs] is atomic: a module-level signal is read by renders on every domain of the server at once,
   and a plain [mutable] list would lose or resurrect subscribers under that race (a resurrected,
   disposed reaction is a leak). Under js_of_ocaml an [Atomic.t] is a plain field — no browser tax. *)
and 'a signal = { mutable v : 'a; subs : reaction list Atomic.t; eq : 'a -> 'a -> bool }
and psig = P : 'a signal -> psig

(* One for each core, since a server renders on all of them. {!Platform.mine} is one read of an array, and each function does it once. *)
type rt = {
  current : reaction option ref;
  pending : reaction Queue.t;
  batch_depth : int ref;
  flush_scheduled : bool ref;   (* a microtask flush is already queued (browser) *)
  flushing : bool ref;          (* re-entrancy guard: a flush is in progress *)
  flush_epoch : int ref;
  current_cleanups : (unit -> unit) list ref ref;
  root_cleanups : (unit -> unit) list ref;  (* the scope outside any mounted instance *)
  mount_queue : ((unit -> unit) list ref * (unit -> unit)) list ref;
}
let rt_key =
  Platform.own (fun () ->
      let root = ref [] in
      { current = ref None; pending = Queue.create (); batch_depth = ref 0; flush_scheduled = ref false;
        flushing = ref false; flush_epoch = ref 0; current_cleanups = ref root; root_cleanups = root; mount_queue = ref [] })
let rt () = Platform.mine rt_key
let mk_reaction run = { run; deps = []; dirty = false; alive = true; epoch = 0; runs = 0 }

(* platform flag: the client entrypoint flips this true; native SSR leaves it false. Defined
   here (above the scheduler) because the flush-timing decision reads it. *)
let is_browser = ref false

(* What cannot be compared, a function or an object of JavaScript, counts as changed when it is another one. *)
let same a b = try a = b with Invalid_argument _ -> a == b
let signal ?(eq = same) v = { v; subs = Atomic.make []; eq }
let rec subscribe s e =
  let l = Atomic.get s.subs in
  if not (List.memq e l) then
    if Atomic.compare_and_set s.subs l (e :: l) then e.deps <- P s :: e.deps else subscribe s e
let rec unsubscribe s e =
  let l = Atomic.get s.subs in
  if List.memq e l && not (Atomic.compare_and_set s.subs l (List.filter (fun e' -> e' != e) l)) then unsubscribe s e
let peek s = s.v

let%test "peek initial" =
  let s = signal 0 in
  peek s = 0

let get s =
  (match !((rt ()).current) with
   | Some e -> subscribe s e
   | None -> ());
  s.v
let run_effect e =
  List.iter (fun (P s) -> unsubscribe s e) e.deps;
  e.deps <- [];
  Leaving.with_ref (rt ()).current (Some e) e.run

(* [set] writes at once and only puts what depends on it into the queue. One flush runs that, each once, however many signals changed and by however many ways it
   depends on them. Within a [batch] the flush comes at the end of the outermost one; otherwise in a browser after the handler, and on a server at once. *)
let reentry_cap = 100             (* max re-runs of one reaction within a single flush *)

let mark e =
  if e.alive && not e.dirty then (e.dirty <- true; Queue.add e (rt ()).pending)

(* runs the [on_mount]s that components mounted during this flush queued (set below, once
   [flush_mounts] exists); true if it ran any — their writes may have dirtied more reactions *)
let run_queued_mounts : (unit -> bool) ref = ref (fun () -> false)

let flush () =
  let { flushing; flush_epoch; flush_scheduled; pending; _ } = rt () in
  if not !flushing then begin
    flushing := true;
    incr flush_epoch;
    let ep = !flush_epoch in
    Leaving.always (fun () -> flushing := false; flush_scheduled := false) (fun () ->
      let rec drain () =
        while not (Queue.is_empty pending) do
          let e = Queue.pop pending in
          e.dirty <- false;
          if e.alive then begin
            if e.epoch <> ep then (e.epoch <- ep; e.runs <- 0);
            e.runs <- e.runs + 1;
            (* a self-writing effect re-marks itself; stop re-running it past the cap so the
               flush terminates (bounded), rather than spinning or overflowing the stack *)
            if e.runs <= reentry_cap then run_effect e
          end
        done;
        (* the DOM is patched: components this pass mounted get their on_mount now (and what those
           write is drained in the same flush) *)
        if !run_queued_mounts () then drain ()
      in
      drain ())
  end

let request_flush () =
  let { batch_depth; flush_scheduled; _ } = rt () in
  if !batch_depth > 0 then ()                 (* deferred to the batch close *)
  else if !is_browser then
    (if not !flush_scheduled then (flush_scheduled := true; Platform.schedule flush))
  else flush ()                               (* native: synchronous *)

let set s v = if not (s.eq v s.v) then (s.v <- v; List.iter mark (Atomic.get s.subs); request_flush ())
let update s f = set s (f (peek s))

(* When the outermost one ends, everything that depends on what was set has run, and the page shows it. *)
let flush_sync f =
  let batch_depth = (rt ()).batch_depth in
  incr batch_depth;
  Leaving.always (fun () -> decr batch_depth; if !batch_depth = 0 then flush ()) f

(* the value write is synchronous even though the effect flush is batched: [get]/[peek] right
   after [set] must observe the new value (only the re-render is deferred). *)
let%test "get right after set sees the new value (write is synchronous)" =
  let s = signal 0 in
  set s 7;
  peek s = 7 && (let seen = ref (-1) in flush_sync (fun () -> set s 9; seen := peek s); !seen = 9)

let batch f = flush_sync f

let dispose e =  (* unmount: unsubscribe from everything so it never re-runs *)
  e.alive <- false; e.dirty <- false;
  List.iter (fun (P s) -> unsubscribe s e) e.deps;
  e.deps <- []

(* What ends with a component is registered here while its setup runs. The reconciler points this at the component that is being made. *)
(* On a server nothing is unmounted, so it ends with the render. Otherwise each request would leave behind what its components had begun, with everything that
   holds, for as long as a signal lives that it reads. *)
let render_scope_slot = "fur:render-scope"
let on_cleanup f =
  let { current_cleanups; root_cleanups; _ } = rt () in
  let r = !current_cleanups in
  if r == root_cleanups && not !is_browser then
    match Platform.slot_get render_scope_slot with
    | Some scope -> let scope : (unit -> unit) list ref = Obj.obj scope in scope := f :: !scope
    | None -> r := f :: !r
  else r := f :: !r

(* What is to run when the page is there. Each callback keeps the scope of the component that registered it, so what it begins ends with that component. *)
let on_mount f =
  if !is_browser then (let { mount_queue; current_cleanups; _ } = rt () in mount_queue := (!current_cleanups, f) :: !mount_queue)
(* Whoever boots a page or changes to another calls [flush_mounts] when the page is there. From then on components also come with a render, so each flush ends with
   the mounts that it brought. *)
let mounts_armed = ref false
let flush_mounts () =
  mounts_armed := true;
  let { mount_queue; current_cleanups; _ } = rt () in
  let q = List.rev !mount_queue in
  mount_queue := [];
  List.iter (fun (owner, f) -> Leaving.with_ref current_cleanups owner f) q
let () = run_queued_mounts := fun () -> !mounts_armed && !((rt ()).mount_queue) <> [] && (flush_mounts (); true)

(* reactive side-effect (à la Solid createEffect / MobX autorun): runs now, re-runs
   when a signal it read changes, auto-disposed on the owning component's unmount.
   Returns a stop handle. (Named [watch] because [effect] is an OCaml 5 keyword.) *)
let watch f =
  let e = mk_reaction f in
  run_effect e;
  on_cleanup (fun () -> dispose e);
  fun () -> dispose e

let%test_unit "effect runs once on create" =
  let s = signal 0 in
  let runs = ref 0 in
  let (_ : unit -> unit) = watch (fun () -> incr runs; ignore (get s)) in
  Hunt_unit.check "effect runs once on create" (!runs = 1)

let%test_unit "effect re-runs on change" =
  let s = signal 0 in
  let runs = ref 0 in
  let (_ : unit -> unit) = watch (fun () -> incr runs; ignore (get s)) in
  set s 1;
  Hunt_unit.check "effect re-runs on change" (!runs = 2)

let%test_unit "no re-run on equal set" =
  let s = signal 0 in
  let runs = ref 0 in
  let (_ : unit -> unit) = watch (fun () -> incr runs; ignore (get s)) in
  set s 1; set s 1;
  Hunt_unit.check "no re-run on equal set" (!runs = 2)

let%test_unit "update notifies" =
  let s = signal 0 in
  let runs = ref 0 in
  let (_ : unit -> unit) = watch (fun () -> incr runs; ignore (get s)) in
  set s 1; update s (fun n -> n + 1);
  Hunt_unit.check "update notifies" (!runs = 3 && peek s = 2)

let%test_unit "disposed effect never re-runs" =
  let s = signal 0 in
  let r2 = ref 0 in
  let stop = watch (fun () -> incr r2; ignore (get s)) in
  let before = !r2 in
  stop (); set s 99;
  Hunt_unit.check "disposed effect never re-runs" (!r2 = before)

let%test_unit "dynamic deps: tracks a" =
  let a = signal 1 and b = signal 10 and pick = signal true in
  let last = ref 0 in
  let (_ : unit -> unit) = watch (fun () -> last := if get pick then get a else get b) in
  Hunt_unit.check "dynamic deps: tracks a" (!last = 1)

let%test_unit "switches to b" =
  let a = signal 1 and b = signal 10 and pick = signal true in
  let last = ref 0 in
  let (_ : unit -> unit) = watch (fun () -> last := if get pick then get a else get b) in
  set pick false;
  Hunt_unit.check "switches to b" (!last = 10)

let%test_unit "no longer tracks a after switch" =
  let a = signal 1 and b = signal 10 and pick = signal true in
  let last = ref 0 in
  let (_ : unit -> unit) = watch (fun () -> last := if get pick then get a else get b) in
  set pick false; set a 5;
  Hunt_unit.check "no longer tracks a after switch" (!last = 10)

let%test_unit "custom eq (always-notify) re-runs on equal set" =
  let no = signal 0 ~eq:(fun _ _ -> false) in
  let c = ref 0 in
  let (_ : unit -> unit) = watch (fun () -> incr c; ignore (get no)) in
  set no 0;
  Hunt_unit.check "custom eq (always-notify) re-runs on equal set" (!c = 2)

(* re-entrancy guard: an effect that SETs a signal it GETs must terminate (bounded), not recurse
   into a stack overflow or spin forever. After it settles, the signal advanced by the cap and the
   effect ran a bounded number of times. *)
let%test "self-writing effect terminates (bounded, no overflow)" =
  let c = signal 0 in
  let runs = ref 0 in
  let (_ : unit -> unit) = watch (fun () -> incr runs; let v = get c in if v < 1_000_000 then set c (v + 1)) in
  (* it must have stopped on its own; the cap bounds both the run count and the value *)
  !runs <= reentry_cap + 1 && peek c <= reentry_cap + 1 && peek c > 0

(* flush_sync forces a synchronous flush: after it returns, a pending re-render has ALREADY run,
   even though a bare batched write would otherwise defer. Here the effect's side effect (a ref)
   is observable immediately after flush_sync, with no extra flush. *)
let%test "flush_sync forces a synchronous flush" =
  let s = signal 0 in
  let mirror = ref 0 in
  let (_ : unit -> unit) = watch (fun () -> mirror := get s) in
  flush_sync (fun () -> set s 42);
  !mirror = 42

(* A memo is a signal that a reaction keeps up to date. It runs [f] once for each flush in which something it reads changed, before whoever reads the memo, since
   those come into the queue only when its value is another one. *)
let memo (type a) ?(eq = (same : a -> a -> bool)) (f : unit -> a) : a signal =
  let out : a signal = { v = Obj.magic (); subs = Atomic.make []; eq } in
  let seeded = ref false in
  let tracker =
    mk_reaction (fun () ->
        let v = f () in
        (* first computation writes [out] directly (no spurious notify, no eq on the junk seed);
           later recomputes go through [set] so observers are marked + the eq guard applies *)
        if not !seeded then (out.v <- v; seeded := true) else set out v)
  in
  run_effect tracker;                          (* seed: compute now, track deps from the start *)
  on_cleanup (fun () -> dispose tracker);
  out

let%test "a memo of a closure is fine: a new one is a change, the same one is not — never a crash" =
  let n = signal 1 in
  let runs = ref 0 in
  let lookup = memo (fun () -> let k = get n in fun x -> x + k) in
  let (_ : unit -> unit) = watch (fun () -> incr runs; ignore ((get lookup) 0)) in
  set n 2;
  let after_change = !runs in
  set lookup (peek lookup);
  get lookup 1 = 3 && after_change = 2 && !runs = 2

(* a memo caches between reads (f runs at most once per change) and recomputes once per batch even
   when several deps change together; downstream observers see the fresh value. *)
let%test "memo caches between reads and recomputes once per batch" =
  let a = signal 2 and b = signal 3 in
  let calls = ref 0 in
  let m = memo (fun () -> incr calls; get a + get b) in
  let seed_calls = !calls in                       (* 1: seeded at construction *)
  let r1 = peek m and r2 = peek m and r3 = peek m in
  let cached = !calls in                           (* still seed_calls — reads don't recompute *)
  flush_sync (fun () -> set a 10; set b 20);        (* two deps in one batch → ONE recompute *)
  let after_batch_calls = !calls in
  seed_calls = 1 && r1 = 5 && r2 = 5 && r3 = 5 && cached = 1
  && peek m = 30 && after_batch_calls = 2

(* a memo is glitch-free with batching: an effect that reads the memo sees the post-batch value
   once, not an intermediate value per dep write. *)
let%test "memo is glitch-free: observer sees one consistent update per batch" =
  let a = signal 1 and b = signal 1 in
  let m = memo (fun () -> get a + get b) in
  let observed = ref [] in
  let (_ : unit -> unit) = watch (fun () -> observed := get m :: !observed) in   (* initial run records 2 *)
  flush_sync (fun () -> set a 5; set b 5);                       (* one update to 10 *)
  (* the observer ran once at creation (2) and once for the batched memo change (10) — never on a
     half-applied intermediate like 6 *)
  !observed = [ 10; 2 ]

(* int-signal arithmetic sugar: count += 1 / count -= 1 *)
let ( += ) s n = update s (fun x -> x + n)
let ( -= ) s n = update s (fun x -> x - n)
