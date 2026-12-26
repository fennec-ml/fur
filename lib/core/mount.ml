(* An app that is mounted at a base: its shell, its router, its document. The generator writes a list of these, and it is the one
   description of what runs where: a server picks by the path of the request, a browser by its address. *)

type t = {
  base : string;
  root : unit -> unit -> Markup.vnode;  (* the layout of the app *)
  router : Router.t;
  document : Doc.ctx -> Markup.vnode;
  app : string;  (* web/apps/<app>, whose bundle is at /_apps/<app>/main.js *)
  static : bool;  (* no bundle of its own, only islands *)
}

let script m = if m.static || m.app = "" then "" else "/_apps/" ^ m.app ^ "/main.js"

let of_path mounts path =
  let path = Path.plain path in
  List.fold_left
    (fun best m ->
      match best with
      | Some b when String.length b.base >= String.length m.base -> best
      | _ -> if Path.covers m.base path then Some m else best)
    None mounts

let%test "a page is the same one however its path is written, and what it reads of it, too" =
  let dummy _ = fun () -> Markup.text "" in
  let shop = Router.make ~base:"/shop" () |> Router.page "/" dummy |> Router.page "/products/:id" dummy in
  Router.activate shop;
  let mount base router = { base; root = (fun () () -> Markup.text ""); router; document = (fun _ -> Markup.text ""); app = base; static = false } in
  let mounts = [ mount "" (Router.make ()); mount "/shop" shop ] in
  let base_of path = Option.map (fun (m : t) -> m.base) (of_path mounts path) in
  List.for_all
    (fun path ->
      Router.set_path shop (path ^ "?page=2");
      Router.current_path shop = "/products/7" && Router.query_params shop = [ ("page", "2") ] && base_of path = Some "/shop")
    [ "/shop/products/7"; "//shop/products/7"; "/shop/./products//7/"; "/x/../%73hop/products/%37" ]
  && base_of "/shop" = Some "/shop" && base_of "/shop/" = Some "/shop" && base_of "/shopping" = Some "" && base_of "/shop%2Fproducts" = Some ""
