let postEcho request =
  let%lwt body = Dream.body request in
    Dream.respond
      ~headers:["Content-Type", "application/octet-strema"]
      body

let html_to_string elt =
  Format.asprintf "%a" (Tyxml.Html.pp_elt ()) elt

let index request =
  let content = Tyxml.Html.(a ~a:[a_href "ocaml.org"] [txt "Ocaml"]) in
  let body = html_to_string content in
  Dream.html
    body

let postMsg request =
  Dream.html (Dream.param request "msg")

let () =
  Dream.run
  @@ Dream.logger
  @@ Dream.router [
    Dream.get "/" index;
    Dream.post "/echo" postEcho;
    Dream.get "/msg/:msg" postMsg
  ]
