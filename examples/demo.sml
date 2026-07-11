(* examples/demo.sml -- a tiny routed app exercised over hand-built requests.

   Demonstrates building a Router, dispatching requests, and capturing path
   params, with no sockets involved. Run with `make example`. *)

val app =
  Router.make
    [ Router.get "/" (fn _ => fn _ => Http.text 200 "Welcome!")
    , Router.get "/hello/:name"
        (fn _ => fn ps =>
           let
             val name =
               case List.find (fn (k, _) => k = "name") ps of
                   SOME (_, v) => v | NONE => "stranger"
           in
             Http.text 200 ("Hello, " ^ name ^ "!")
           end)
    , Router.get "/static/*path"
        (fn _ => fn ps =>
           let
             val p = case List.find (fn (k, _) => k = "path") ps of
                         SOME (_, v) => v | NONE => ""
           in
             Http.text 200 ("would serve: " ^ p)
           end) ]

fun notFound _ = Http.text 404 "Not Found"

fun handleReq method target =
  let
    val req = valOf (Http.parseRequest (method ^ " " ^ target ^ " HTTP/1.1\r\n\r\n"))
    val res = Router.dispatch app notFound req
  in
    print (Int.toString (#status res) ^ " " ^ method ^ " " ^ target
           ^ " -> " ^ #body res ^ "\n")
  end

val () =
  ( handleReq "GET" "/"
  ; handleReq "GET" "/hello/world"
  ; handleReq "GET" "/static/css/app.css"
  ; handleReq "GET" "/nope" )
