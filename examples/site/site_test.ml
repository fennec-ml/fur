open Hunt.Browser

let () = optional ()
let folder = Filename.temp_dir "site" ""
let () = assert (Sys.command (Filename.quote_command "./site.exe" [ folder ]) = 0)

let host =
  let types = [ (".html", "text/html"); (".css", "text/css"); (".js", "text/javascript") ] in
  Hunt.Stub.http () ~handler:(fun request ->
      let file = folder ^ if Filename.extension request.path = "" then Filename.concat request.path "index.html" else request.path in
      let is, file = if Sys.file_exists file then (200, file) else (404, folder ^ "/404.html") in
      Hunt.Stub.reply ~status:is ~headers:[ ("Content-Type", List.assoc (Filename.extension file) types) ]
        (In_channel.with_open_bin file In_channel.input_all))

let () = Hunt.app (Hunt.App.at (Hunt.Stub.url host))

let%browser "look for a fox, pet it, and visit it" = fun page ->
  page |> goto "/" |> expect_texts "h2" [ "Ada"; "Bo"; "Cleo" ] |> wait_for "window.__fur_hydrated"
  |> fill "input" "c" |> expect_texts "h2" [ "Cleo" ]
  |> click "button" |> click "button" |> expect_text_is ".card p" "2 times"
  |> click "text=Cleo" |> expect_url_is "/foxes/Cleo" |> expect_text "main" "Cleo sleeps by day."
  |> click "text=About" |> expect_text_is ".here" "About" |> expect_no_errors |> ignore

let%browser "a page that is not there" = fun page -> page |> goto "/foxes/Dag" |> expect_text "main" "There is nothing here." |> ignore
let%browser "a fox has an address" = fun page -> page |> goto "/foxes/Bo" |> expect_js "document.title === 'Bo'" |> ignore
