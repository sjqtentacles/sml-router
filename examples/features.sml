(* examples/features.sml -- the standard dispatcher, route groups, options and
   URL building, again over hand-built requests. Runs after demo.sml. *)

val () = print "\n-- standard dispatch --\n"

(* a layer in the shape sml-middleware uses *)
fun stamp next (req : Http.request) =
  let val res = next req
  in
    { version = #version res, status = #status res, reason = #reason res
    , headers = Headers.set (#headers res) "X-Api" "v1", body = #body res }
  end

val api =
  Router.prefix "/api/v1"
    (Router.wrap stamp
       [ Router.named "notes" (Router.get "/notes" (fn _ => fn _ => Http.text 200 "all notes"))
       , Router.post "/notes" (fn _ => fn _ => Http.text 201 "note created")
       , Router.named "note"
           (Router.get "/notes/:id"
              (fn _ => fn ps =>
                 case Router.paramInt ps "id" of
                     SOME n => Http.text 200 ("note #" ^ Int.toString n)
                   | NONE => Http.text 400 "the id must be a number"))
       , Router.named "attachment"
           (Router.get "/notes/:id/files/*path"
              (fn _ => fn ps =>
                 Http.text 200 ("file " ^ Router.paramOr ps "path" "")))
       , Router.any "/echo"
           (fn req => fn _ => Http.text 200 ("echo of " ^ #method req)) ])

val site =
  Router.makeWith { trailingSlash = Router.Redirect, caseSensitive = false }
    (Router.get "/" (fn _ => fn _ => Http.text 200 "front page") :: api)

fun missing _ = Http.text 404 "Not Found"

fun show method target =
  let
    val req = valOf (Http.parseRequest (method ^ " " ^ target ^ " HTTP/1.1\r\n\r\n"))
    val res = Router.dispatchStd site missing req
    fun extra name =
      case Headers.get (#headers res) name of
          SOME v => "  [" ^ name ^ ": " ^ v ^ "]"
        | NONE => ""
  in
    print (Int.toString (#status res) ^ " " ^ method ^ " " ^ target ^ " -> "
           ^ (if #body res = "" then "(no body)" else #body res)
           ^ extra "Allow" ^ extra "Location" ^ extra "X-Api" ^ "\n")
  end

val () =
  ( show "GET" "/api/v1/notes"
  ; show "GET" "/API/V1/Notes/12"
  ; show "GET" "/api/v1/notes/twelve"
  ; show "HEAD" "/api/v1/notes/12"
  ; show "DELETE" "/api/v1/notes/12"
  ; show "OPTIONS" "/api/v1/notes"
  ; show "GET" "/api/v1/notes/?page=2"
  ; show "GET" "/api/v1/notes/12/files/a/../../../../../secret"
  ; show "GET" "/api/v1/notes/12/files/img/logo%20v2.png"
  ; show "PURGE" "/api/v1/echo"
  ; show "GET" "/nowhere" )

val () = print "\n-- route table --\n"
val () = print (Router.toString site)

val () = print "\n-- building URLs --\n"
fun url name ps =
  print (name ^ " -> "
         ^ (case Router.urlFor site name ps of SOME u => u | NONE => "(cannot build)")
         ^ "\n")
val () =
  ( url "notes" []
  ; url "note" [("id", "12")]
  ; url "attachment" [("id", "12"), ("path", "img/logo v2.png")]
  ; url "attachment" [("id", "12"), ("path", "../secret")]
  ; url "note" [] )

val () = print "\n-- other helpers --\n"
val () =
  List.app
    (fn p => print (p ^ " -> " ^ Router.toOpenApiPath p ^ "\n"))
    ["/api/v1/notes/:id", "/api/v1/notes/:id/files/*path"]
val () =
  List.app
    (fn p => print ("checkPattern " ^ p ^ " -> "
                    ^ (case Router.checkPattern p of NONE => "ok" | SOME why => why) ^ "\n"))
    ["/notes/:id", "/notes/:id/tags/:id", "/files/*path/raw"]
val () =
  List.app
    (fn p => print ("normalizePath " ^ p ^ " -> " ^ Router.normalizePath p ^ "\n"))
    ["/a/b/../c", "/a/%2e%2e/%2E%2E/%2e%2e/etc"]
