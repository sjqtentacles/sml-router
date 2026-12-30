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
      fun building f = (ignore (f ()); "built") handle Router.Pattern p => p
      fun h _ _ = Http.text 200 ""
      val () = checkString "non-final wildcard rejected by get"
                 ("/a/*rest/b", building (fn () => Router.get "/a/*rest/b" h))
      val () = checkString "non-final wildcard rejected by route"
                 ("*x/*y", building (fn () => Router.route "PATCH" "*x/*y" h))
      val () = checkString "final wildcard accepted"
                 ("built", building (fn () => Router.get "/a/*rest" h))
      val () = checkString "final wildcard with trailing slash accepted"
                 ("built", building (fn () => Router.get "/a/*rest/" h))
      val () = checkString "star inside a literal accepted"
                 ("built", building (fn () => Router.get "/a*/b" h))

      val () = section "percent-encoded paths"
      fun one pat path =
        case Router.matchPattern pat path of
            NONE => "no match" | SOME [(_, v)] => v
          | SOME _ => "no single capture"
      val () = checkBool "escaped unreserved character matches literal"
                 (true, Router.matchPattern "/~me" "/%7Eme" = SOME [])
      val () = checkString "capture is decoded"
                 ("John Doe", one "/hello/:name" "/hello/John%20Doe")
      val () = checkString "%2F stays inside a segment" ("a/b", one "/:x" "/a%2Fb")
      val () = checkBool "%2F does not split a literal path"
                 (true, Router.matchPattern "/a/b" "/a%2Fb" = NONE)
      val () = checkString "wildcard segments are decoded"
                 ("a b/c d", one "/s/*path" "/s/a%20b/c%20d")
      val () = checkString "decoded once only" ("%20", one "/:x" "/%2520")
      val () = checkString "malformed escape left alone" ("100%", one "/:x" "/100%")
      val () = checkBool "escaped literal pattern still matches itself"
                 (true, Router.matchPattern "/a%20b" "/a%20b" = SOME [])
      val () = checkString "escaped colon in a path is only text"
                 (":id", one "/:x" "/%3Aid")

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

      val () = section "target starting with //"
      val r3 =
        Router.make
          [ Router.get "/" (fn _ => fn _ => Http.text 200 "root")
          , Router.get "/secret" (fn _ => fn _ => Http.text 200 "h1")
          , Router.get "/admin/secret" (fn _ => fn _ => Http.text 200 "h2") ]
      fun bodyOf target = #body (Router.dispatch r3 notFound (reqOf "GET" target))
      val () = checkString "first segment is not dropped" ("h2", bodyOf "//admin/secret")
      val () = checkString "//secret is /secret, not /" ("h1", bodyOf "//secret")
      val () = checkString "query still ignored" ("h1", bodyOf "//secret?x=/admin")
      val () = checkString "fragment still ignored" ("h1", bodyOf "/secret#x")
      val () = checkString "absolute-form target" ("h2", bodyOf "http://host/admin/secret?q")
      val () = checkString "slashes alone are the root" ("root", bodyOf "//")
      val () = checkString "dispatch decodes the path" ("h1", bodyOf "/s%65cret")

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
