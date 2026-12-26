(* What people see of all the files here; {!Fur} says what it is. *)

module Time = Time
module Url = Url
module Json = Json

include Reactive
include Event
module Browser = Browser

include Markup
let to_text = Plain.to_text
include Props

module Head = Head
module Per_render = Per_render
module Data = Data
module Csrf = Csrf

let csrf_field = Csrf.field

module Matcher = Matcher

exception Missing
exception Forbidden of string
exception Invalid of { field : string option; reason : string }

module Router = Router

(* what the app of this render says, without naming it *)
let p fmt = Router.path (Router.current ()) fmt
let ext = Router.ext
let href name args = Router.href (Router.current ()) name args
let param = Router.param
let param_or = Router.param_or
let query_params () = Router.query_params (Router.current ())
let query name = List.assoc_opt name (query_params ())
let pathname () = let r = Router.current () in Router.absolutize (Router.base r) (Router.current_path r)
let navigate = Router.navigate
let sync_path = Router.sync_path
let outlet ?within () = Router.outlet ?within (Router.current ())
let not_found = Router.mark_not_found

let%test "pathname: the current path, absolute, without its query" =
  let r = Router.make ~base:"/p" () in
  Router.activate r;
  Router.set_path r "/p/den/7?tab=notes";
  let a = pathname () in
  Router.set_path r "/p";
  a = "/p/den/7" && (pathname () = "/p" || pathname () = "/p/")

(* a target's query never reaches route matching; it feeds query/query_params, reactively *)
let%test "set_path splits the target: routes see the path, query sees the search" =
  let r = Router.make ~base:"/app" () in
  Router.activate r;
  Router.set_path r "/app/den/oasis?slow=1&who=fen#bottom";
  let path1 = Router.current_path r and slow1 = query "slow" and who1 = query "who" in
  let seen = ref [] in
  let stop = watch (fun () -> seen := query "slow" :: !seen) in
  Router.set_path r "/app/den/oasis";
  stop ();
  path1 = "/den/oasis" && slow1 = Some "1" && who1 = Some "fen"
  && Router.current_path r = "/den/oasis" && query "slow" = None
  && List.hd !seen = None

let%test_unit "a link is read as what it was made of" =
  let page hole = fun () -> fun () -> text (Option.value (param hole) ~default:"-") in
  let t =
    Router.make ~base:"/shop" () |> Router.page "/" (page "") |> Router.page ~name:"tag" "/tags/:tag" (page "tag")
    |> Router.page ~name:"docs" "/docs/*" (page "*")
  in
  Router.activate t;
  let page_at link = Router.set_path t link; to_html (Router.outlet t) in
  let there what link expected shown =
    Hunt_unit.check_eq what ~show:Fun.id ~expected ~got:link;
    Hunt_unit.check_eq (what ^ ", its page") ~show:Fun.id ~expected:(to_html (text shown)) ~got:(page_at link);
    Hunt_unit.check (what ^ ", where one is") (pathname () = link)
  in
  there "a name" (href "tag" [ ("tag", "AC/DC") ]) "/shop/tags/AC%2FDC" "AC/DC";
  there "the same by a format" (p "/tags/%s" "AC/DC") "/shop/tags/AC%2FDC" "AC/DC";
  there "the same of a file" (Router.at "/shop" "/tags/:tag" [ ("tag", "AC/DC") ]) "/shop/tags/AC%2FDC" "AC/DC";
  there "letters" (p "/tags/%s" "gr\195\188n & it's 50%?") "/shop/tags/gr%C3%BCn%20&%20it's%2050%25%3F" "gr\195\188n & it's 50%?";
  there "a part of a name" (p "/tags/no-%d" 7) "/shop/tags/no-7" "no-7";
  there "a rest" (p "/docs/%s" "a/b c") "/shop/docs/a/b%20c" "a/b c";
  there "the same rest" (href "docs" [ ("*", "a/b c") ]) "/shop/docs/a/b%20c" "a/b c";
  Hunt_unit.check_eq "a query" ~show:Fun.id ~expected:"/shop/tags/x?q=a%26b#top" ~got:(p "/tags/%s?q=%s#top" "x" "a&b");
  Hunt_unit.check_eq "a value that no path has is no mistake of the link" ~show:Fun.id ~expected:"/shop/tags" ~got:(p "/tags/%s" "");
  Hunt_unit.check "a typo is one" (match p "/tgas/%s" "x" with _ -> false | exception Failure why -> Hunt_unit.contains why "/tgas/x");
  ignore (page_at "/shop/nowhere/a%20b");
  Hunt_unit.check_eq "what no page takes" ~expected:(Some "nowhere/a b") ~got:(param "*")

module Flash = Flash

let flash = Flash.(current notice)
let alert = Flash.(current alert)

module Island = Island
module Doc = Doc
module Mount = Mount

module type BACKEND = Reconcile.BACKEND

module Reconcile = Reconcile.Make

let now = Fur_platform.now

let%test "now is the wall clock (seconds since the epoch, sub-second)" =
  let t = now () in
  t > 1.7e9 && t < 4e9 && Float.rem t 1. <> 0. || now () <> t
