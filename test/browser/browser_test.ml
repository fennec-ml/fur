open Hunt.Browser

let () = optional ()

let read file = In_channel.with_open_bin file In_channel.input_all
let script file = Hunt.Stub.reply ~headers:[ ("Content-Type", "text/javascript") ] (read file)
let asked_for_weather = Atomic.make 0

let site =
  Hunt.Stub.http () ~handler:(fun request ->
      match request.path with
      | "/_apps/den/main.js" -> script "app.bc.js"
      | "/_apps/fur_islands/main.js" -> script "islands.bc.js"
      | "/api/weather" -> Hunt.Stub.reply (if Atomic.fetch_and_add asked_for_weather 1 = 0 then "rain" else "more rain")
      | path -> (
        let target = match request.query with [] -> path | query -> path ^ "?" ^ String.concat "&" (List.map (fun (k, v) -> k ^ "=" ^ v) query) in
        match Fur_ssr.handler ~source:(fun _ -> Some "sun") ~mounts:Den.mounts target with
        | None -> Hunt.Stub.reply ~status:404 ""
        | Some page -> (
          match page () with
          | `Html (status, html) -> Hunt.Stub.reply ~status ~headers:[ ("Content-Type", "text/html; charset=utf-8") ] html
          | `Json (status, text) | `Text (status, text) -> Hunt.Stub.reply ~status text)))

let () = Hunt.app (Hunt.App.at (Hunt.Stub.url site))
let alive = wait_for "window.__fur_hydrated === true"

(* what the server has sent gets a mark before anything runs, so nothing of it can have been made anew *)
let kept = before_load "addEventListener('DOMContentLoaded', () => document.querySelectorAll('main *').forEach(e => e.fromServer = true))"

let all_from_server = expect_js ~descr:"everything is what the server has sent" "[...document.querySelectorAll('main *')].every(e => e.fromServer)"

let%browser "the page of the server comes to life, and nothing of it is made anew" = fun page ->
  page |> kept |> goto "/" |> alive |> all_from_server
  |> expect_text_is "#weather" "sun" |> expect_text_is "#count" "3"
  |> click "#more" |> click "#more" |> click "#less" |> expect_text_is "#count" "4"
  |> all_from_server |> expect_no_errors |> ignore

let%browser "data comes with the page, and anew when it is asked for" = fun page ->
  page |> goto "/" |> alive |> expect_text_is "#weather" "sun" |> click "#again" |> expect_text "#weather" "rain" |> expect_no_errors |> ignore

let%browser "a box follows the signal, and the signal the box" = fun page ->
  page |> goto "/" |> alive |> check "#dark" |> expect_text_is "#mode" "dark" |> click "#light" |> expect_unchecked "#dark"
  |> expect_text_is "#mode" "light" |> ignore

let%browser "keys are for the page, unless somebody is typing" = fun page ->
  page |> goto "/" |> alive |> press "body" "g" |> expect_text_is "#pressed" "g" |> press "body" "/" |> expect_focused "#search"
  |> type_text "#search" "x" |> expect_value "#search" "x" |> expect_text_is "#pressed" "/" |> press "#search" "Escape"
  |> expect_text_is "#pressed" "Escape" |> ignore

let%browser "what a browser remembers, copies and counts" = fun page ->
  page |> at_time "2026-12-31T23:59" |> goto "/" |> alive |> expect_text_is "#visits" "1" |> reload |> alive |> expect_text_is "#visits" "2" |> click "#copy"
  |> expect_text_is "#copied" "copied" |> ignore;
  Hunt_unit.check_eq "clipboard" ~expected:"a fox" ~got:(read_clipboard page);
  page |> advance 120. |> expect_text_is "#minutes" "2" |> ignore

let%browser "a picture that is still loading is saved once it is there" = fun page ->
  let hurry = {|document.querySelector('#dot').src = "data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='9' height='9'/%3E"; document.querySelector('#save').click()|} in
  let file = page |> goto "/" |> alive |> downloaded_by (eval hurry) in
  Hunt_unit.check "a PNG" (file.filename = "dot.png" && String.starts_with ~prefix:"\137PNG" file.data)

let%browser "a list keeps the elements of what is still in it" = fun page ->
  page |> goto "/foxes" |> alive |> fill "li:has-text(\"Bo\") .note" "sleeps" |> click "#turn"
  |> expect_texts "li b" [ "Dag"; "Cleo"; "Bo"; "Ada" ]
  |> expect_value "li:has-text(\"Bo\") .note" "sleeps"
  |> click "li:has-text(\"Dag\") .gone" |> click "#first-last"
  |> expect_texts "li b" [ "Bo"; "Ada"; "Cleo" ]
  |> expect_value "li:has-text(\"Bo\") .note" "sleeps"
  |> fill "#name" "Ede" |> press "#name" "Enter"
  |> expect_texts "li b" [ "Bo"; "Ada"; "Cleo"; "Ede" ]
  |> expect_value "#name" "" |> expect_no_errors |> ignore

let%browser "links are followed without loading a page, and back again" = fun page ->
  page |> goto "/" |> alive |> eval "window.sameDocument = true" |> click "#to-ada" |> expect_url_is "/foxes/ada?from=menu"
  |> expect_text_is "h1" "ada" |> expect_text_is "#where" "/foxes/ada from menu"
  |> expect_js "document.title === 'Fox ada' && document.documentElement.lang === 'de'"
  |> click "#more" |> expect_text_is "#count" "2" |> back |> expect_text_is "#count" "3"
  |> expect_js "document.title === 'The den' && document.documentElement.lang === 'en'"
  |> expect_js "document.querySelectorAll('title').length === 1 && window.sameDocument" |> expect_no_errors |> ignore

let%browser "a layout within a layout stays from one of its pages to the next, and is a new one for something else" = fun page ->
  page |> kept |> goto "/dens/thorns" |> alive |> all_from_server |> click "#knock" |> click "#knock" |> click "#to-pantry"
  |> expect_text_is "#room" "pantry" |> expect_text_is "#knock" "2" |> back |> expect_text_is "#room" "hall" |> expect_text_is "#knock" "2"
  |> click "#to-other" |> expect_text_is "#room" "pantry" |> expect_text_is "h2" "ochre" |> expect_text_is "#knock" "0" |> expect_no_errors |> ignore

let%browser "a page that is started again is drawn anew, once, and the one from before listens to nothing" = fun page ->
  page |> goto "/" |> alive |> click "#more" |> expect_text_is "#count" "4" |> eval "document.querySelector('main').isOld = true; dispatchEvent(new Event('start-again'))"
  |> expect_js "!document.querySelector('main').isOld && document.querySelectorAll('main').length === 1 && document.querySelectorAll('title').length === 1"
  |> expect_text_is "#count" "3" |> click "#more" |> expect_text_is "#count" "4" |> press "body" "g" |> expect_text_is "#pressed" "g"
  |> eval "window.entries = history.length" |> click "#to-ada" |> expect_text_is "h1" "ada" |> expect_js "history.length === window.entries + 1"
  |> back |> expect_text_is "#count" "3" |> expect_js "document.title === 'The den'" |> expect_no_errors |> ignore

let%browser "nobody at an address" = fun page ->
  page |> goto "/foxes/nobody" |> expect_text_is "#missing" "nobody is here" |> alive |> expect_text_is "#missing" "nobody is here" |> ignore

let%browser "what is added to a drawing is drawn" = fun page ->
  page |> goto "/chart" |> alive |> click "#bar"
  |> expect_js "[...document.querySelectorAll('rect')].map(r => r.getBoundingClientRect().height).join() === '10,30,50'" |> ignore

let%browser "a page says in its address what it shows, and there is nothing to go back to" = fun page ->
  page |> goto "/" |> alive |> eval "window.entries = history.length" |> click "#readdress" |> expect_url_is "/?from=here" |> expect_text_is "#where" "/ from here"
  |> expect_js "history.length === window.entries" |> expect_no_errors |> ignore

let%browser "a picture is handed to whom the visitor picks, where a browser can do that" = fun page ->
  let share = before_load "navigator.canShare = what => what.files.length === 1; navigator.share = what => { window.shared = what.files[0]; return Promise.reject('no, thanks') }" in
  page |> before_load "navigator.canShare = undefined" |> goto "/" |> alive |> click "#share" |> expect_text_is "#copied" "nowhere to share"
  |> share |> goto "/" |> alive |> click "#share" |> wait_for "window.shared && shared.name === 'dot.png' && shared.type === 'image/png' && shared.size > 50" |> expect_no_errors |> ignore

let%browser "a picture is put on the clipboard, and one hears whether it has arrived" = fun page ->
  let write = before_load "Object.defineProperty(navigator, 'clipboard', { configurable: true, value: { write: async ([item]) => { window.pasted = await item.getType('image/png') } } })" in
  let no = before_load "Object.defineProperty(navigator, 'clipboard', { value: { write: () => Promise.reject('no') } })" in
  page |> write |> goto "/" |> alive |> click "#copy-dot" |> expect_text_is "#copied" "a dot" |> expect_js "pasted.type === 'image/png' && pasted.size > 50" |> expect_no_errors
  |> no |> goto "/" |> alive |> click "#copy-dot" |> expect_text_is "#copied" "no" |> before_load "delete window.ClipboardItem" |> goto "/" |> alive |> click "#copy-dot" |> expect_text_is "#copied" "no pictures" |> ignore

let%browser "how wide the page is, as its styles would ask" = fun page ->
  page |> resize 400 700 |> goto "/" |> alive |> click "#narrow" |> expect_text_is "#copied" "narrow" |> resize 900 700 |> click "#narrow" |> expect_text_is "#copied" "wide" |> ignore

let%browser "a page that is still, but for its islands" = fun page ->
  page |> goto "/paper?from=a" |> alive |> expect_attr ".greeter" "title" "/papera" |> click ".greeter button >> text=Ada" |> click "text=Bo" |> click "text=Bo"
  |> expect_js ~descr:"an island knows the address" "[...document.querySelectorAll('.greeter')].every(p => p.title === '/papera')"
  |> expect_texts ".greeter output" [ "1"; "0"; "2" ]
  |> expect_js "document.querySelectorAll('script[src]').length === 1" |> ignore

let%browser "fields without an element around them live, too, and stay before what is behind them" = fun page ->
  let is_there names = expect_js ~descr:("there is " ^ names) ("[...document.querySelector('.asker').children].map(e => e.localName).join() === '" ^ names ^ "'") in
  page |> kept |> goto "/paper" |> alive |> expect_text ".asker output" "Hello Ada" |> is_there "input,button,output"
  |> expect_js ~descr:"the field is what the server has sent, and says what is known" "(e => e.fromServer && e.value === 'Ada')(document.querySelector('#asked'))"
  |> fill "#asked" "Bo" |> expect_text ".asker output" "Hello Bo"
  |> click "#forget" |> expect_text ".asker output" "Hello" |> is_there "input,output"
  |> fill "#asked" "Cleo" |> expect_text ".asker output" "Hello Cleo" |> is_there "input,button,output" |> ignore
