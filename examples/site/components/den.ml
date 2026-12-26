let all = [ "Ada"; "Bo"; "Cleo" ]

let like wanted =
  let wanted = String.lowercase_ascii wanted in
  List.filter (fun name -> String.starts_with ~prefix:wanted (String.lowercase_ascii name)) all
