(* Tests for sml-router. *)

structure RouterTests =
struct
  open Harness

  fun lookup ps k = Option.map #2 (List.find (fn (a, _) => a = k) ps)

  fun reqOf method target =
    valOf (Http.parseRequest (method ^ " " ^ target ^ " HTTP/1.1\r\n\r\n"))

  fun run () =
    let
      val () = section "pattern matching"
      val () = checkBool "literal match"
                 (true, Router.matchPattern "/users" "/users" = SOME [])
      val () = checkBool "literal mismatch"
                 (true, Router.matchPattern "/users" "/posts" = NONE)
      val () = checkBool "param capture"
                 (true, Router.matchPattern "/users/:id" "/users/42" = SOME [("id","42")])
      val () = checkBool "param rejects short path"
                 (true, Router.matchPattern "/users/:id" "/users" = NONE)
      val () = checkBool "multi param"
                 (true, Router.matchPattern "/users/:id/posts/:pid" "/users/7/posts/9"
                        = SOME [("id","7"),("pid","9")])
      val () = checkBool "trailing slash normalized"
                 (true, Router.matchPattern "/users/:id" "/users/42/" = SOME [("id","42")])
      val () = checkBool "root matches root"
                 (true, Router.matchPattern "/" "/" = SOME [])
      val () = checkBool "too many segments rejected"
                 (true, Router.matchPattern "/users/:id" "/users/42/extra" = NONE)

      val () = section "wildcard"
      val () = checkBool "wildcard captures rest"
                 (true, Router.matchPattern "/static/*path" "/static/css/app.css"
                        = SOME [("path","css/app.css")])
      val () = checkBool "wildcard empty"
                 (true, Router.matchPattern "/static/*path" "/static"
                        = SOME [("path","")])

      val () = section "dispatch"
      val r =
        Router.make
          [ Router.get "/" (fn _ => fn _ => Http.text 200 "home")
          , Router.get "/users/:id"
              (fn _ => fn ps => Http.text 200 ("user " ^ valOf (lookup ps "id")))
          , Router.post "/users" (fn _ => fn _ => Http.text 201 "created") ]
      fun notFound _ = Http.text 404 "nope"

      val res1 = Router.dispatch r notFound (reqOf "GET" "/")
      val () = checkInt "home status" (200, #status res1)
      val () = checkString "home body" ("home", #body res1)

      val res2 = Router.dispatch r notFound (reqOf "GET" "/users/42")
      val () = checkString "user body" ("user 42", #body res2)

      val res3 = Router.dispatch r notFound (reqOf "POST" "/users")
      val () = checkInt "created status" (201, #status res3)

      val () = section "misses"
      val res4 = Router.dispatch r notFound (reqOf "GET" "/missing")
      val () = checkInt "unknown path -> 404" (404, #status res4)
      (* method mismatch: GET /users not defined, only POST *)
      val res5 = Router.dispatch r notFound (reqOf "GET" "/users")
      val () = checkInt "wrong method -> 404" (404, #status res5)

      val () = section "query string ignored by routing"
      val res6 = Router.dispatch r notFound (reqOf "GET" "/users/7?tab=posts")
      val () = checkString "path matched despite query" ("user 7", #body res6)

      val () = section "first match wins"
      val r2 =
        Router.make
          [ Router.get "/a/:x" (fn _ => fn _ => Http.text 200 "param")
          , Router.get "/a/b" (fn _ => fn _ => Http.text 200 "literal") ]
      val res7 = Router.dispatch r2 notFound (reqOf "GET" "/a/b")
      val () = checkString "ordered first wins" ("param", #body res7)
    in
      ()
    end
end
