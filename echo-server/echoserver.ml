open Ppx_yojson_conv_lib.Yojson_conv.Primitives

type msg_request = {
  msg : string;
} [@@deriving yojson]

type msg_response = {
  msg : string;
  timestamp: float;
} [@@deriving yojson]

let post_echo request =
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

let get_msg request =
  Dream.html (Dream.param request "msg")

let post_msg request =
  let%lwt body = Dream.body request in
  let request = body |> Yojson.Safe.from_string |> msg_request_of_yojson in
  let response = { msg = request.msg; timestamp = Unix.gettimeofday () } in
  response |> yojson_of_msg_response |> Yojson.Safe.to_string  |> Dream.json

let () =
  Dream.run
  @@ Dream.logger
  @@ Dream.router [
    Dream.get "/" index;
    Dream.post "/echo" post_echo;
    Dream.post "/msg" post_msg;
    Dream.get "/msg/:msg" get_msg
  ]
