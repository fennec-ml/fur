let%test_unit "two fibers that take turns see what is theirs, and nobody else does" =
  let seeds () =
    let all = ref [] in
    Fur_platform.Table.iter (fun key text -> all := (key, text) :: !all) (Fur_platform.seed_table ());
    !all
  in
  Eio_main.run @@ fun _ ->
  let render value () =
    Fur.Data.with_context @@ fun () ->
    Fur.Data.put_seed "k" value;
    Eio.Fiber.yield ();
    seeds ()
  in
  Hunt_unit.check "each has its own" (Eio.Fiber.pair (render "A") (render "B") = ([ ("k", "A") ], [ ("k", "B") ]));
  Hunt_unit.check "none is left" (seeds () = [])

(* If two domains shared the reaction that runs or the queue of those that are to run, one would subscribe what the other reads. *)
let%test "pages on four domains, each with signals of its own and one of all [budget 1s: 8,000 pages]" =
  let shared = Fur.signal 10 in
  let page n =
    Fur.Data.with_context @@ fun () ->
    let own = Fur.signal n and seen = ref 0 in
    let sum = Fur.memo (fun () -> Fur.get own + Fur.get shared) in
    let (_ : unit -> unit) = Fur.watch (fun () -> seen := Fur.get sum) in
    Fur.set own (n + 1);
    Fur.to_html (Fur.h "i" [] [ Fur.node !seen ])
  in
  let right n = page n = Printf.sprintf "<i>%d</i>" (n + 11) in
  let domains = List.init 4 (fun d -> Domain.spawn (fun () -> List.for_all right (List.init 2_000 (fun i -> (d * 100_000) + i)))) in
  List.for_all Domain.join domains && Fur.peek shared = 10

let () = exit (Hunt_unit.run ())
