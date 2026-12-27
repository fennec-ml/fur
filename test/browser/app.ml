let start () = Fur_csr.start Den.mounts
let () = start ()

(* as if its code had changed *)
let (_stop : unit -> unit) = Fur_js.listen Fur_js.window "start-again" (fun _ -> start ())
