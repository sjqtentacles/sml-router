(* Tests for the additions to sml-router: behaviour pins for the original
   functions, method helpers, checkPattern, parameter accessors,
   normalizePath, resolve, dispatchStd, makeWith, composition, introspection,
   reverse routing, generated cross-checks and large inputs. *)

structure RouterFeatureTests =
struct
  open Harness

  fun req method target : Http.request =
    { method = method, target = target, version = "HTTP/1.1"
    , headers = Headers.empty, body = "" }

  fun say s = fn (_ : Http.request) => fn (_ : Router.params) => Http.text 200 s

  fun showParams ps =
    String.concatWith "&" (List.map (fn (k, v) => k ^ "=" ^ v) ps)

  (* handler that reports its tag and captures *)
  fun echo tag = fn (_ : Http.request) => fn ps =>
    Http.text 200 (tag ^ "[" ^ showParams ps ^ "]")

  fun miss (_ : Http.request) = Http.text 404 "miss"

  fun showOpt NONE = "NONE"
    | showOpt (SOME s) = "SOME " ^ s

  fun showMatch NONE = "NONE"
    | showMatch (SOME ps) = "SOME " ^ showParams ps

  fun showOutcome r (Router.Found (h, ps)) = "Found " ^ #body (h r ps)
    | showOutcome _ (Router.MethodNotAllowed ms) =
        "405 " ^ String.concatWith "," ms
    | showOutcome _ Router.NotFound = "404"

  fun header (res : Http.response) name =
    case Headers.get (#headers res) name of SOME v => v | NONE => "<none>"

  fun showRes (res : Http.response) =
    Int.toString (#status res) ^ " " ^ #body res

  (* inline generator: 32-bit linear congruential, high bits used *)
  val seed = ref (0wx2545F491 : Word32.word)
  fun next n =
    ( seed := !seed * 0w1103515245 + 0w12345
    ; Word32.toInt (Word32.mod (Word32.>> (!seed, 0w16), Word32.fromInt n)) )
  fun pick xs = List.nth (xs, next (List.length xs))

  (* RFC 3986 5.2.4 written out on strings exactly as the five rules read,
     as an independent reference for normalizePath (no escaped dots). *)
  fun rfcRemoveDots input =
    let
      fun pre p s = String.isPrefix p s
      fun drop n s = String.extract (s, n, NONE)
      fun dropLast out =
        let
          val ss = Substring.full out
          val kept = Substring.dropr (fn c => c <> #"/") ss
        in
          if Substring.isEmpty kept then ""
          else Substring.string (Substring.trimr 1 kept)
        end
      fun firstSeg s =
        let
          val body = if pre "/" s then drop 1 s else s
          val seg = Substring.string
                      (Substring.takel (fn c => c <> #"/") (Substring.full body))
          val n = String.size seg + (if pre "/" s then 1 else 0)
        in
          (String.substring (s, 0, n), drop n s)
        end
      fun loop ("", out) = out
        | loop (inp, out) =
            if pre "../" inp then loop (drop 3 inp, out)
            else if pre "./" inp then loop (drop 2 inp, out)
            else if pre "/./" inp then loop (drop 2 inp, out)
            else if inp = "/." then loop ("/", out)
            else if pre "/../" inp then loop (drop 3 inp, dropLast out)
            else if inp = "/.." then loop ("/", dropLast out)
            else if inp = "." orelse inp = ".." then loop ("", out)
            else
              let val (seg, rest) = firstSeg inp
              in loop (rest, out ^ seg) end
    in
      loop (input, "")
    end

  fun pins () =
    let
      val () = section "pins: original functions"
      val r =
        Router.make
          [ Router.route "get" "/r" (say "route")
          , Router.put "/p/:id" (echo "put")
          , Router.del "/p/:id" (echo "del")
          , Router.get "/x/:a/:b" (echo "first")
          , Router.get "/x/:a/:b/:c" (echo "second") ]
      fun m method path =
        case Router.match r { method = method, path = path } of
            NONE => "NONE"
          | SOME (h, ps) => #body (h (req method path) ps)
      val () = checkString "route upper-cases its method" ("route", m "GET" "/r")
      val () = checkString "request method is case-folded" ("route", m "gEt" "/r")
      val () = checkString "put" ("put[id=7]", m "PUT" "/p/7")
      val () = checkString "del" ("del[id=7]", m "DELETE" "/p/7")
      val () = checkString "match misses on method" ("NONE", m "POST" "/p/7")
      val () = checkString "match misses on path" ("NONE", m "GET" "/nope")
      val () = checkString "later route reached after a same-method miss"
                 ("second[a=1&b=2&c=3]", m "GET" "/x/1/2/3")
      val () = checkString "captures come in pattern order"
                 ("SOME z=1&a=2&m=3",
                  showMatch (Router.matchPattern "/:z/:a/:m" "/1/2/3"))
      val () = checkString "pattern without a leading slash"
                 ("SOME id=5", showMatch (Router.matchPattern "users/:id" "/users/5"))
      val () = checkString "root wildcard on the root"
                 ("SOME rest=", showMatch (Router.matchPattern "/*rest" "/"))
      val () = checkString "root wildcard takes everything"
                 ("SOME rest=a/b", showMatch (Router.matchPattern "/*rest" "/a/b"))
      val () = checkString "repeated slashes collapse"
                 ("SOME id=5", showMatch (Router.matchPattern "/users/:id" "//users///5"))
      val () = checkString "wildcard capture collapses repeated slashes"
                 ("SOME p=a/b", showMatch (Router.matchPattern "/s/*p" "/s/a//b/"))
      val () = checkString "a param does not match an empty segment"
                 ("NONE", showMatch (Router.matchPattern "/a/:x/b" "/a//b"))
      val () = checkString "match does not strip a query"
                 ("SOME id=7?tab=posts",
                  showMatch (Router.matchPattern "/users/:id" "/users/7?tab=posts"))
      val () = checkString "dot segments are not resolved by matchPattern"
                 ("SOME p=../../etc",
                  showMatch (Router.matchPattern "/s/*p" "/s/../../etc"))
      val () = checkString "a capture name may repeat"
                 ("SOME id=1&id=2", showMatch (Router.matchPattern "/:id/:id" "/1/2"))
      fun d target = showRes (Router.dispatch r miss (req "GET" target))
      val () = checkString "dispatch: absolute-form target"
                 ("200 first[a=1&b=2]", d "http://example.test/x/1/2?q=1")
      val () = checkString "dispatch: fragment stripped" ("200 route", d "/r#frag")
      val () = checkString "dispatch: dot segments reach the matcher as text"
                 ("200 first[a=..&b=r]", d "/x/../r")
      val () = checkString "dispatch: miss" ("404 miss", d "/nope")
    in
      ()
    end

  fun helpers () =
    let
      val () = section "method helpers"
      val r =
        Router.make
          ([ Router.patch "/a" (say "patch")
           , Router.head "/a" (say "head")
           , Router.options "/a" (say "options") ]
           @ Router.methods ["get", "POST"] "/m/:x" (echo "m")
           @ [ Router.any "/any/:x" (echo "any")
             , Router.get "/any/late" (say "late") ])
      fun m method path =
        case Router.match r { method = method, path = path } of
            NONE => "NONE"
          | SOME (h, ps) => #body (h (req method path) ps)
      val () = checkString "patch" ("patch", m "PATCH" "/a")
      val () = checkString "head" ("head", m "HEAD" "/a")
      val () = checkString "options" ("options", m "OPTIONS" "/a")
      val () = checkString "patch route ignores GET" ("NONE", m "GET" "/a")
      val () = checkString "methods: first" ("m[x=1]", m "GET" "/m/1")
      val () = checkString "methods: second" ("m[x=1]", m "POST" "/m/1")
      val () = checkString "methods: not a third" ("NONE", m "PUT" "/m/1")
      val () = checkInt "methods: one route each" (2, List.length (Router.methods ["A", "B"] "/" (say "")))
      val () = checkString "any matches GET" ("any[x=1]", m "GET" "/any/1")
      val () = checkString "any matches an unusual method" ("any[x=1]", m "BREW" "/any/1")
      val () = checkString "any still obeys first-match-wins" ("any[x=late]", m "GET" "/any/late")
      val () = checkString "any does not match another path" ("NONE", m "GET" "/other/1")
      val () = checkString "any with resolve"
                 ("Found any[x=1]",
                  showOutcome (req "PUT" "/any/1")
                    (Router.resolve r { method = "PUT", path = "/any/1" }))
      val () = checkString "a route for method \"*\" is not an any route"
                 ("NONE",
                  case Router.match (Router.make [Router.route "*" "/s" (say "star")])
                         { method = "GET", path = "/s" } of
                      NONE => "NONE" | SOME _ => "SOME")
      val () = checkBool "any rejects a non-final wildcard"
                 (true, (ignore (Router.any "/*a/b" (say "")); false)
                        handle Router.Pattern p => p = "/*a/b")

      val () = section "checkPattern"
      fun cp p = showOpt (Router.checkPattern p)
      val () = checkString "plain pattern" ("NONE", cp "/users/:id/files/*path")
      val () = checkString "root" ("NONE", cp "/")
      val () = checkString "empty" ("NONE", cp "")
      val () = checkString "non-final wildcard"
                 ("SOME a *wildcard is not the last segment", cp "/a/*rest/b")
      val () = checkString "empty param name" ("SOME a capture has no name", cp "/a/:/b")
      val () = checkString "empty wildcard name" ("SOME a capture has no name", cp "/a/*")
      val () = checkString "name used twice"
                 ("SOME capture name used twice: id", cp "/a/:id/b/:id")
      val () = checkString "param and wildcard share a name"
                 ("SOME capture name used twice: x", cp "/:x/:y/*x")
      val () = checkString "names that only share a prefix" ("NONE", cp "/:a/:a!/:ab/:a0")
      val () = checkString "star inside a literal is fine" ("NONE", cp "/a*/b:c")

      val () = section "parameter accessors"
      val ps = [("id", "42"), ("name", "Ada"), ("id", "43"), ("neg", "-7"),
                ("til", "~8"), ("empty", "")]
      val () = checkString "param present" ("SOME 42", showOpt (Router.param ps "id"))
      val () = checkString "param absent" ("NONE", showOpt (Router.param ps "nope"))
      val () = checkString "param empty value" ("SOME ", showOpt (Router.param ps "empty"))
      val () = checkString "paramOr present" ("Ada", Router.paramOr ps "name" "x")
      val () = checkString "paramOr absent" ("x", Router.paramOr ps "nope" "x")
      fun pint v =
        case Router.paramInt [("k", v)] "k" of
            NONE => "NONE"
          | SOME i => (if i < 0 then "-" ^ Int.toString (~(i + 1)) ^ "-1"
                       else Int.toString i)
      val () = checkString "paramInt first pair wins" ("42", case Router.paramInt ps "id" of SOME i => Int.toString i | NONE => "NONE")
      val () = checkBool "paramInt absent" (true, Router.paramInt ps "nope" = NONE)
      val () = checkBool "paramInt minus" (true, Router.paramInt ps "neg" = SOME (~7))
      val () = checkBool "paramInt tilde" (true, Router.paramInt ps "til" = SOME (~8))
      val () = checkString "paramInt zero" ("0", pint "0")
      val () = checkString "paramInt minus zero" ("0", pint "-0")
      val () = checkString "paramInt leading zeros" ("12", pint "00012")
      val () = checkString "paramInt many leading zeros" ("5", pint "00000000000000000005")
      val () = checkString "paramInt largest" ("2147483647", pint "2147483647")
      val () = checkString "paramInt one past largest" ("NONE", pint "2147483648")
      val () = checkString "paramInt smallest" ("-2147483647-1", pint "-2147483648")
      val () = checkString "paramInt one past smallest" ("NONE", pint "-2147483649")
      val () = checkString "paramInt eleven digits" ("NONE", pint "10000000000")
      val () = checkString "paramInt ten digits above" ("NONE", pint "9999999999")
      val () = checkString "paramInt ten digits below" ("1999999999", pint "1999999999")
      val () = checkString "paramInt empty" ("NONE", pint "")
      val () = checkString "paramInt sign only" ("NONE", pint "-")
      val () = checkString "paramInt plus sign" ("NONE", pint "+5")
      val () = checkString "paramInt two signs" ("NONE", pint "--5")
      val () = checkString "paramInt trailing text" ("NONE", pint "12a")
      val () = checkString "paramInt leading space" ("NONE", pint " 12")
      val () = checkString "paramInt hex" ("NONE", pint "0x10")
      val () = checkString "paramInt decimal point" ("NONE", pint "1.0")
      val () = checkString "paramInt huge"
                 ("NONE", pint (CharVector.tabulate (100000, fn _ => #"9")))
    in
      ()
    end

  fun normalize () =
    let
      val () = section "normalizePath"
      fun n (input, expected) = checkString ("\"" ^ input ^ "\"") (expected, Router.normalizePath input)
      val () = List.app n
        [ ("/", "/"), ("", ""), ("/a/b/c", "/a/b/c")
        , ("/a/b/../c", "/a/c"), ("/a/./b", "/a/b"), ("/a/..", "/"), ("/a/.", "/a/")
        , ("/..", "/"), ("/../x", "/x"), ("/../../../x", "/x"), ("/.", "/")
        , ("/a/b/../../../c", "/c"), ("/a/b/../../..", "/")
        , ("/static/../../etc/hosts", "/etc/hosts")
        , ("/a//b", "/a//b"), ("/a//..", "/a/"), ("//", "//"), ("/a/b/", "/a/b/")
        , ("/a/../", "/"), ("/a/b/./", "/a/b/")
        , ("/a/%2e%2e/b", "/b"), ("/a/%2E%2E/b", "/b"), ("/a/.%2e/b", "/b")
        , ("/a/%2e./b", "/b"), ("/a/%2e/b", "/a/b"), ("/a/%2E", "/a/")
        , ("/a/%252e%252e/b", "/a/%252e%252e/b")
        , ("/a/.../b", "/a/.../b"), ("/a/..b/c", "/a/..b/c"), ("/a/b../c", "/a/b../c")
        , ("/a/.b", "/a/.b"), ("/a/%2e%2e%2e", "/a/%2e%2e%2e"), ("/a/%2", "/a/%2")
        , ("/a%2F../b", "/a%2F../b"), ("/%7Eme/x/..", "/%7Eme/")
        , ("..", ""), (".", ""), ("../a", "a"), ("./a", "a"), ("a/..", "/")
        , ("a/../b", "/b"), ("a/b/../c", "a/c"), ("a/./b", "a/b"), ("../../a/b", "a/b")
        , ("a", "a"), ("a/", "a/"), ("./", ""), ("../", "") ]

      val () = section "normalizePath: generated"
      val pieces = ["a", "bc", ".", "..", "", "...", ".x", "d.e", "..f"]
      fun genPath () =
        let
          val k = next 9
          val body = String.concatWith "/" (List.tabulate (k, fn _ => pick pieces))
        in
          (if next 4 = 0 then "" else "/") ^ body ^ (if next 3 = 0 then "/" else "")
        end
      val paths = List.tabulate (4000, fn _ => genPath ())
      val () = checkInt "equals the RFC rules written out on strings"
                 (0, List.length (List.filter
                        (fn p => Router.normalizePath p <> rfcRemoveDots p) paths))
      val () = checkInt "idempotent"
                 (0, List.length (List.filter
                        (fn p => let val q = Router.normalizePath p
                                 in Router.normalizePath q <> q end) paths))
      fun hasDot p =
        List.exists (fn s => s = "." orelse s = "..")
          (String.fields (fn c => c = #"/") p)
      val () = checkInt "no dot segment survives"
                 (0, List.length (List.filter (hasDot o Router.normalizePath) paths))
      val () = checkBool "the generator does produce dot segments"
                 (true, List.length (List.filter hasDot paths) > 1000)
      fun escapeDots p =
        String.translate (fn #"." => if next 2 = 0 then "%2e" else "%2E" | c => str c) p
      (* the generated paths hold no other escapes, so decoding the result
         for an escaped path must give the result for the plain one *)
      val () = checkInt "escaped dots are treated like dots"
                 (0, List.length (List.filter
                        (fn p => Percent.decode (Router.normalizePath (escapeDots p))
                                 <> Router.normalizePath p)
                        paths))
    in
      ()
    end

  fun resolving () =
    let
      val () = section "resolve"
      val r =
        Router.make
          [ Router.get "/users" (say "list")
          , Router.post "/users" (say "create")
          , Router.get "/users/:id" (echo "show")
          , Router.put "/users/:id" (echo "update")
          , Router.del "/users/:id" (echo "destroy")
          , Router.put "/users/:id" (echo "shadowed")
          , Router.any "/health" (say "ok")
          , Router.post "/health" (say "never")
          , Router.route "zap" "/static/*path" (echo "zap") ]
      fun res method path =
        showOutcome (req method path) (Router.resolve r { method = method, path = path })
      val () = checkString "found" ("Found list", res "GET" "/users")
      val () = checkString "found with capture" ("Found show[id=9]", res "GET" "/users/9")
      val () = checkString "first of two same-method routes" ("Found update[id=9]", res "PUT" "/users/9")
      val () = checkString "method folded" ("Found create", res "post" "/users")
      val () = checkString "wrong method lists the others" ("405 GET,POST", res "DELETE" "/users")
      val () = checkString "methods sorted and distinct" ("405 DELETE,GET,PUT", res "PATCH" "/users/9")
      val () = checkString "trailing slash ignored as in match" ("Found show[id=9]", res "GET" "/users/9/")
      val () = checkString "unknown path" ("404", res "GET" "/nope")
      val () = checkString "deeper path" ("404", res "GET" "/users/9/x")
      val () = checkString "any route is found for every method" ("Found ok", res "DELETE" "/health")
      val () = checkString "wildcard under another method" ("405 ZAP", res "GET" "/static/a/b")
      val () = checkString "decoding as in match" ("Found show[id=a/b c]", res "GET" "/users/a%2Fb%20c")
      val () = checkString "dot segments are not removed by resolve" ("Found show[id=..]", res "GET" "/users/..")
      val () = checkString "empty router" ("404",
                 showOutcome (req "GET" "/") (Router.resolve (Router.make []) { method = "GET", path = "/" }))

      val () = section "allowedMethods"
      fun al path = String.concatWith "," (Router.allowedMethods r path)
      val () = checkString "GET brings HEAD; OPTIONS always" ("GET,HEAD,OPTIONS,POST", al "/users")
      val () = checkString "each method once" ("DELETE,GET,HEAD,OPTIONS,PUT", al "/users/1")
      val () = checkString "no GET, no HEAD" ("OPTIONS,ZAP", al "/static/x")
      val () = checkString "no route" ("", al "/nope")
      val () = checkString "any routes are left out" ("OPTIONS,POST", al "/health")

      val () = section "resolve agrees with match (generated)"
      val lits = ["a", "b", "users", "x%20y", "~", "%7E"]
      val meths = ["GET", "POST", "PUT"]
      fun genPattern () =
        let
          val k = next 4
          val segs = List.tabulate (k, fn i =>
                       case next 4 of
                           0 => ":p" ^ Int.toString i
                         | _ => pick lits)
          val segs = if next 5 = 0 then segs @ ["*w"] else segs
        in
          (if next 6 = 0 then "" else "/") ^ String.concatWith "/" segs
          ^ (if next 6 = 0 then "/" else "")
        end
      fun genRoutePath () =
        let val k = next 5
        in
          "/" ^ String.concatWith "/"
                  (List.tabulate (k, fn _ => pick ("" :: "q" :: "A" :: lits)))
          ^ (if next 4 = 0 then "/" else "")
        end
      fun trial () =
        let
          val n = 1 + next 8
          val rs = List.tabulate (n, fn i =>
                     let val tag = Int.toString i
                     in
                       if next 9 = 0 then Router.any (genPattern ()) (echo tag)
                       else Router.route (pick meths) (genPattern ()) (echo tag)
                     end)
          val router = Router.make rs
          val method = pick ("DELETE" :: meths)
          val path = genRoutePath ()
          val rq = req method path
          val viaMatch =
            case Router.match router { method = method, path = path } of
                SOME (h, ps) => SOME (#body (h rq ps))
              | NONE => NONE
          val viaResolve =
            case Router.resolve router { method = method, path = path } of
                Router.Found (h, ps) => SOME (#body (h rq ps))
              | _ => NONE
          val viaMakeWith =
            case Router.match
                   (Router.makeWith { trailingSlash = Router.Ignore, caseSensitive = true } rs)
                   { method = method, path = path } of
                SOME (h, ps) => SOME (#body (h rq ps))
              | NONE => NONE
        in
          (viaMatch = viaResolve andalso viaMatch = viaMakeWith, isSome viaMatch)
        end
      val results = List.tabulate (6000, fn _ => trial ())
      val () = checkInt "disagreements in 6000 trials"
                 (0, List.length (List.filter (fn (same, _) => not same) results))
      val hits = List.length (List.filter #2 results)
      val () = checkBool "the trials include both hits and misses"
                 (true, hits > 500 andalso hits < 5500)
    in
      ()
    end

  fun standard () =
    let
      val () = section "dispatchStd"
      val r =
        Router.make
          [ Router.get "/" (say "home")
          , Router.get "/users/:id"
              (fn _ => fn ps =>
                 Http.response 200
                   (Headers.fromList [("Content-Length", "6"), ("X-Kind", "user")])
                   ("user " ^ Router.paramOr ps "id" "?"))
          , Router.post "/users" (say "created")
          , Router.head "/probe" (fn _ => fn _ => Http.response 200 (Headers.fromList [("X-Probe", "1")]) "")
          , Router.get "/probe" (say "probe-get")
          , Router.options "/custom" (say "custom-options")
          , Router.get "/custom" (say "custom")
          , Router.get "/files/*path" (echo "files")
          , Router.any "/hook" (fn rq => fn _ => Http.text 200 ("hook " ^ #method rq)) ]
      fun run method target = Router.dispatchStd r miss (req method target)
      fun d method target = showRes (run method target)
      val () = checkString "GET found" ("200 home", d "GET" "/")
      val () = checkString "query ignored" ("200 user 7", d "GET" "/users/7?tab=1")
      val () = checkString "miss handler" ("404 miss", d "GET" "/nope")
      val () = checkString "miss handler for POST" ("404 miss", d "POST" "/nope")

      val res405 = run "DELETE" "/users/7"
      val () = checkInt "405 status" (405, #status res405)
      val () = checkString "405 reason" ("Method Not Allowed", #reason res405)
      val () = checkString "405 Allow" ("GET, HEAD, OPTIONS", header res405 "Allow")
      val () = checkString "405 body empty" ("", #body res405)
      val () = checkString "405 Content-Length" ("0", header res405 "Content-Length")
      val () = checkString "405 without GET has no HEAD"
                 ("OPTIONS, POST", header (run "GET" "/users") "Allow")
      val () = checkInt "405 for HEAD where only POST exists" (405, #status (run "HEAD" "/users"))
      val () = checkBool "405 response is well-formed"
                 (true, Http.checkResponse res405)

      val head = run "HEAD" "/users/7"
      val () = checkInt "HEAD from GET: status" (200, #status head)
      val () = checkString "HEAD from GET: body emptied" ("", #body head)
      val () = checkString "HEAD from GET: Content-Length kept" ("6", header head "Content-Length")
      val () = checkString "HEAD from GET: other headers kept" ("user", header head "X-Kind")
      val () = checkString "explicit HEAD route wins" ("1", header (run "HEAD" "/probe") "X-Probe")
      val () = checkString "HEAD miss" ("404 miss", d "HEAD" "/nope")
      val () = checkString "HEAD reaches an any route, body emptied" ("200 ", d "HEAD" "/hook")

      val opt = run "OPTIONS" "/users/7"
      val () = checkInt "OPTIONS status" (204, #status opt)
      val () = checkString "OPTIONS Allow" ("GET, HEAD, OPTIONS", header opt "Allow")
      val () = checkString "OPTIONS body" ("", #body opt)
      val () = checkString "OPTIONS has no Content-Length" ("<none>", header opt "Content-Length")
      val () = checkString "explicit OPTIONS route wins" ("200 custom-options", d "OPTIONS" "/custom")
      val () = checkString "OPTIONS on an unknown path" ("404 miss", d "OPTIONS" "/nope")
      val star = run "OPTIONS" "*"
      val () = checkInt "OPTIONS * status" (204, #status star)
      val () = checkString "OPTIONS * lists the whole router"
                 ("GET, HEAD, OPTIONS, POST", header star "Allow")
      val () = checkString "GET * is a miss" ("404 miss", d "GET" "*")
      val () = checkString "any route takes OPTIONS itself" ("200 hook OPTIONS", d "OPTIONS" "/hook")

      val () = section "dispatchStd: dot segments"
      val () = checkString "parent segment resolved before matching"
                 ("200 home", d "GET" "/users/..")
      val () = checkString "wildcard cannot climb out"
                 ("404 miss", d "GET" "/files/../../etc/hosts")
      val () = checkString "wildcard stays inside its prefix"
                 ("200 files[path=b]", d "GET" "/files/a/../b")
      val () = checkString "escaped dots too"
                 ("404 miss", d "GET" "/files/%2e%2e/%2E%2E/etc/hosts")
      val () = checkString "dot segment kept out of a capture"
                 ("200 user 7", d "GET" "/users/x/../7")
      val () = checkString "plain dispatch is unchanged"
                 ("200 files[path=../../etc/hosts]",
                  showRes (Router.dispatch r miss (req "GET" "/files/../../etc/hosts")))
      val () = checkString "an escaped slash still hides dots inside one segment"
                 ("200 files[path=a/../b]", d "GET" "/files/a%2F..%2Fb")
      val () = checkString "absolute-form target" ("200 user 7", d "GET" "http://example.test/users/x/../7?q")
      val () = checkString "target starting with //" ("200 user 7", d "GET" "//users/7")

      val () = section "dispatchStd: hostile requests"
      fun safe method target =
        (ignore (Router.dispatchStd r miss (req method target)); true) handle _ => false
      val () = checkBool "empty target" (true, safe "GET" "")
      val () = checkBool "empty method" (true, safe "" "/")
      val () = checkBool "only a query" (true, safe "GET" "?")
      val () = checkBool "stray percent" (true, safe "GET" "/%/%zz/%2")
      val () = checkBool "control bytes" (true, safe "GET" "/a\r\n\000b")
      val () = checkBool "long run of parents"
                 (true, safe "GET" (String.concat (List.tabulate (20000, fn _ => "/.."))))
    in
      ()
    end

  fun withOptions () =
    let
      val () = section "makeWith: Strict"
      val rs =
        [ Router.get "/" (say "root")
        , Router.get "/a" (say "a")
        , Router.get "/b/" (say "b/")
        , Router.get "/c/:id" (echo "c")
        , Router.get "/d/:id/" (echo "d/")
        , Router.get "/w/*rest" (echo "w")
        , Router.post "/a/" (say "post a/") ]
      val strict = Router.makeWith { trailingSlash = Router.Strict, caseSensitive = true } rs
      fun st method path =
        showOutcome (req method path) (Router.resolve strict { method = method, path = path })
      val () = checkString "exact" ("Found a", st "GET" "/a")
      val () = checkString "extra slash is another path (405 from POST /a/)" ("405 POST", st "GET" "/a/")
      val () = checkString "pattern with slash needs it" ("404", st "GET" "/b")
      val () = checkString "pattern with slash matches it" ("Found b/", st "GET" "/b/")
      val () = checkString "param, no slash" ("Found c[id=1]", st "GET" "/c/1")
      val () = checkString "param, unwanted slash" ("404", st "GET" "/c/1/")
      val () = checkString "param, wanted slash" ("Found d/[id=1]", st "GET" "/d/1/")
      val () = checkString "param, missing slash" ("404", st "GET" "/d/1")
      val () = checkString "root" ("Found root", st "GET" "/")
      val () = checkString "root with many slashes" ("Found root", st "GET" "///")
      val () = checkString "an empty pattern is the root too" ("Found e",
                 showOutcome (req "GET" "/")
                   (Router.resolve
                      (Router.makeWith { trailingSlash = Router.Strict, caseSensitive = true }
                         [Router.get "" (say "e")])
                      { method = "GET", path = "/" }))
      val () = checkString "repeated slashes still collapse" ("Found c[id=1]", st "GET" "//c//1")
      val () = checkString "several trailing slashes count as one" ("Found b/", st "GET" "/b//")
      val () = checkString "wildcard keeps the trailing slash" ("Found w[rest=x/y/]", st "GET" "/w/x/y/")
      val () = checkString "wildcard without one" ("Found w[rest=x/y]", st "GET" "/w/x/y")
      val () = checkString "empty wildcard, no slash" ("Found w[rest=]", st "GET" "/w")
      val () = checkString "empty wildcard, slash" ("Found w[rest=]", st "GET" "/w/")
      val () = checkString "an escaped slash is not a trailing slash" ("Found c[id=1/]", st "GET" "/c/1%2F")
      val () = checkString "match honours Strict"
                 ("NONE", case Router.match strict { method = "GET", path = "/a/" } of
                              NONE => "NONE" | SOME _ => "SOME")
      val () = checkString "dispatch honours Strict"
                 ("404 miss", showRes (Router.dispatch strict miss (req "GET" "/c/1/")))
      val () = checkString "make ignores the slash"
                 ("Found c[id=1]",
                  showOutcome (req "GET" "/c/1/")
                    (Router.resolve (Router.make rs) { method = "GET", path = "/c/1/" }))
      val () = checkString "allowedMethods honours Strict"
                 ("OPTIONS,POST", String.concatWith "," (Router.allowedMethods strict "/a/"))

      val () = section "makeWith: caseSensitive = false"
      val ci =
        Router.makeWith { trailingSlash = Router.Ignore, caseSensitive = false }
          [ Router.get "/Users/:Id" (echo "u"), Router.get "/caf%C3%A9/x%41" (say "cafe") ]
      fun cr path = showOutcome (req "GET" path) (Router.resolve ci { method = "GET", path = path })
      val () = checkString "literal folds" ("Found u[Id=AbC]", cr "/uSERS/AbC")
      val () = checkString "capture keeps its case" ("Found u[Id=Z]", cr "/users/Z")
      val () = checkString "escaped letter folds after decoding" ("Found cafe", cr "/CAF%C3%A9/XA")
      val () = checkString "only ASCII folds" ("404", cr "/caf%C3%89/xa")
      val () = checkString "match honours the option"
                 ("SOME", case Router.match ci { method = "GET", path = "/USERS/1" } of
                              NONE => "NONE" | SOME _ => "SOME")
      val () = checkString "sensitive by default" ("404",
                 showOutcome (req "GET" "/users/1")
                   (Router.resolve (Router.make [Router.get "/Users/:Id" (echo "u")])
                      { method = "GET", path = "/users/1" }))

      val () = section "makeWith: Redirect"
      val red = Router.makeWith { trailingSlash = Router.Redirect, caseSensitive = true } rs
      fun run method target = Router.dispatchStd red miss (req method target)
      fun loc method target =
        let val res = run method target
        in Int.toString (#status res) ^ " " ^ header res "Location" end
      val () = checkString "exact path is served" ("200 a", showRes (run "GET" "/a"))
      val () = checkString "remove a slash" ("308 /c/1", loc "GET" "/c/1/")
      val () = checkString "add a slash" ("308 /b/", loc "GET" "/b")
      val () = checkString "query kept" ("308 /d/1/?x=1&y=2", loc "GET" "/d/1?x=1&y=2")
      val () = checkString "fragment dropped" ("308 /b/?q", loc "GET" "/b?q#frag")
      val () = checkString "HEAD redirected through the GET route" ("308 /b/", loc "HEAD" "/b")
      val () = checkString "several slashes removed at once" ("308 /c/1", loc "GET" "/c/1///")
      val () = checkString "dot segments resolved first" ("308 /b/", loc "GET" "/x/../b")
      val () = checkString "a route for this method wins over a redirect"
                 ("200 post a/", showRes (run "POST" "/a/"))
      val () = checkString "redirect wins over 405" ("308 /a", loc "GET" "/a/")
      val () = checkString "no redirect when the other form has another method only"
                 ("405 OPTIONS, POST",
                  let val res = run "PUT" "/a/" in Int.toString (#status res) ^ " " ^ header res "Allow" end)
      val () = checkString "no redirect to nowhere" ("404 miss", showRes (run "GET" "/zzz/"))
      val () = checkString "root is never redirected" ("200 root", showRes (run "GET" "//"))
      val () = checkString "escapes are kept as sent" ("308 /c/a%2Fb%20c", loc "GET" "/c/a%2Fb%20c/")
      val hostile = Router.dispatchStd red miss
                      { method = "GET", target = "/c/x\r\nSet-Cookie: a=b/?q\r\nX: y"
                      , version = "HTTP/1.1", headers = Headers.empty, body = "" }
      val () = checkString "CR and LF cannot reach Location"
                 ("/c/x%0D%0ASet-Cookie:%20a=b?q%0D%0AX:%20y", header hostile "Location")
      val () = checkBool "redirect response is well-formed" (true, Http.checkResponse hostile)
      val () = checkString "Ignore never redirects" ("200 c[id=1]",
                 showRes (Router.dispatchStd (Router.make rs) miss (req "GET" "/c/1/")))
      val () = checkString "Strict never redirects" ("404 miss",
                 showRes (Router.dispatchStd strict miss (req "GET" "/c/1/")))
    in
      ()
    end

  fun composing () =
    let
      val () = section "prefix"
      val api =
        Router.prefix "/api/v1"
          [ Router.get "/" (say "index")
          , Router.named "user" (Router.get "/users/:id" (echo "user"))
          , Router.any "files/*p" (echo "files") ]
      val r = Router.make api
      fun pats rt = String.concatWith " " (List.map (fn { method, pattern } => method ^ ":" ^ pattern) (Router.routes rt))
      val () = checkString "patterns"
                 ("GET:/api/v1 GET:/api/v1/users/:id *:/api/v1/files/*p", pats r)
      fun d method target = showRes (Router.dispatchStd r miss (req method target))
      val () = checkString "root of the group" ("200 index", d "GET" "/api/v1")
      val () = checkString "inside the group" ("200 user[id=3]", d "GET" "/api/v1/users/3")
      val () = checkString "any survives prefix" ("200 files[p=a/b]", d "BREW" "/api/v1/files/a/b")
      val () = checkString "unprefixed path misses" ("404 miss", d "GET" "/users/3")
      val () = checkString "name survives prefix"
                 ("SOME /api/v1/users/3", showOpt (Router.urlFor r "user" [("id", "3")]))
      val () = checkString "prefix with captures"
                 ("GET:/t/:tenant/x",
                  pats (Router.make (Router.prefix "/t/:tenant/" [Router.get "//x" (say "")])))
      val () = checkString "empty prefix, root"
                 ("GET:/", pats (Router.make (Router.prefix "" [Router.get "" (say "")])))
      val () = checkString "slash prefix"
                 ("GET:/x/", pats (Router.make (Router.prefix "/" [Router.get "x/" (say "")])))
      val () = checkBool "wildcard prefix before a segment is refused"
                 (true, (ignore (Router.prefix "/*all" [Router.get "/x" (say "")]); false)
                        handle Router.Pattern p => p = "/*all/x")
      val () = checkString "wildcard prefix before the root is fine"
                 ("GET:/*all", pats (Router.make (Router.prefix "/*all" [Router.get "/" (say "")])))
      val () = checkInt "prefix of nothing" (0, List.length (Router.prefix "/x" []))

      val () = section "wrap"
      fun tag t next (rq : Http.request) =
        let val res = next rq
        in Http.text (#status res) (t ^ "(" ^ #body res ^ ")") end
      fun deny _ (_ : Http.request) = Http.text 403 "denied"
      fun retarget next ({ method, version, headers, body, ... } : Http.request) =
        next { method = method, target = "/seen", version = version, headers = headers, body = body }
      val wrapped =
        Router.make
          (Router.wrap (tag "outer") (Router.wrap (tag "inner")
             [ Router.get "/w/:x" (echo "h")
             , Router.named "n" (Router.any "/n" (say "n")) ])
           @ Router.wrap deny [Router.get "/secret" (say "secret")]
           @ Router.wrap retarget
               [Router.get "/t" (fn rq => fn _ => Http.text 200 (#target rq))])
      fun w method target = showRes (Router.dispatchStd wrapped miss (req method target))
      val () = checkString "layers nest, params bound" ("200 outer(inner(h[x=5]))", w "GET" "/w/5")
      val () = checkString "a layer can answer by itself" ("403 denied", w "GET" "/secret")
      val () = checkString "a layer can change the request" ("200 /seen", w "GET" "/t")
      val () = checkString "any survives wrap" ("200 outer(inner(n))", w "PUT" "/n")
      val () = checkString "name survives wrap" ("SOME /n", showOpt (Router.urlFor wrapped "n" []))
      val () = checkString "routes outside the wrap are untouched" ("404 miss", w "GET" "/nope")

      val () = section "append"
      val a = Router.makeWith { trailingSlash = Router.Strict, caseSensitive = true }
                [Router.get "/a" (say "a1"), Router.get "/both" (say "first")]
      val b = Router.make [Router.get "/b" (say "b1"), Router.get "/both" (say "second")]
      val ab = Router.append a b
      fun q rt path = showOutcome (req "GET" path) (Router.resolve rt { method = "GET", path = path })
      val () = checkString "routes of the first" ("Found a1", q ab "/a")
      val () = checkString "routes of the second" ("Found b1", q ab "/b")
      val () = checkString "first router wins a tie" ("Found first", q ab "/both")
      val () = checkString "options of the first (Strict)" ("404", q ab "/b/")
      val () = checkString "the other way round (Ignore)" ("Found a1", q (Router.append b a) "/a/")
      val () = checkString "the arguments are left as they were" ("404", q a "/b")
      val () = checkInt "route count" (4, List.length (Router.routes ab))

      val () = section "introspection"
      val t =
        Router.make
          [ Router.get "/" (say ""), Router.route "patch" "/x/:id" (say "")
          , Router.any "/h/*r" (say "") ]
      val () = checkString "toString" ("GET /\nPATCH /x/:id\nany /h/*r\n", Router.toString t)
      val () = checkString "toString of an empty router" ("", Router.toString (Router.make []))
      val () = checkInt "routes of an empty router" (0, List.length (Router.routes (Router.make [])))
      fun oa (p, e) = checkString ("toOpenApiPath " ^ p) (e, Router.toOpenApiPath p)
      val () = List.app oa
        [ ("/users/:id", "/users/{id}"), ("/users/:id/files/*path", "/users/{id}/files/{path}")
        , ("/", "/"), ("", ""), ("/plain/path/", "/plain/path/"), ("/a:b/c*d", "/a:b/c*d")
        , (":a/:b", "{a}/{b}") ]
    in
      ()
    end

  fun reverse () =
    let
      val () = section "build"
      fun b pat ps = showOpt (Router.build pat ps)
      val () = checkString "literal only" ("SOME /users", b "/users" [])
      val () = checkString "root" ("SOME /", b "/" [])
      val () = checkString "empty pattern" ("SOME /", b "" [])
      val () = checkString "one capture" ("SOME /users/42", b "/users/:id" [("id", "42")])
      val () = checkString "extra pairs ignored; first pair wins"
                 ("SOME /users/1", b "/users/:id" [("x", "9"), ("id", "1"), ("id", "2")])
      val () = checkString "missing capture" ("NONE", b "/users/:id" [("name", "x")])
      val () = checkString "reserved characters escaped"
                 ("SOME /q/a%20b%2Fc%3Fd%23e%25f", b "/q/:v" [("v", "a b/c?d#e%f")])
      val () = checkString "everything but unreserved characters is escaped"
                 ("SOME /q/%3A%40%21%24%26%27%28%29%2A%2B%2C%3B%3D-._~",
                  b "/q/:v" [("v", ":@!$&'()*+,;=-._~")])
      val () = checkString "wildcard keeps its slashes"
                 ("SOME /s/css/app%20v2.css", b "/s/*p" [("p", "css/app v2.css")])
      val () = checkString "empty wildcard" ("SOME /s", b "/s/*p" [("p", "")])
      val () = checkString "root wildcard, empty" ("SOME /", b "/*p" [("p", "")])
      val () = checkString "missing wildcard" ("NONE", b "/s/*p" [])
      val () = checkString "empty param value" ("NONE", b "/u/:id" [("id", "")])
      val () = checkString "dot value" ("NONE", b "/u/:id" [("id", ".")])
      val () = checkString "dot-dot value" ("NONE", b "/u/:id" [("id", "..")])
      val () = checkString "three dots are fine" ("SOME /u/...", b "/u/:id" [("id", "...")])
      val () = checkString "dot-dot inside a wildcard" ("NONE", b "/s/*p" [("p", "a/../b")])
      val () = checkString "doubled slash in a wildcard" ("NONE", b "/s/*p" [("p", "a//b")])
      val () = checkString "leading slash in a wildcard" ("NONE", b "/s/*p" [("p", "/a")])
      val () = checkString "trailing slash in a wildcard" ("NONE", b "/s/*p" [("p", "a/")])
      val () = checkString "non-final wildcard" ("NONE", b "/*p/x" [("p", "a")])
      val () = checkString "pattern's trailing slash kept" ("SOME /d/7/", b "/d/:id/" [("id", "7")])
      val () = checkString "no trailing slash after a wildcard" ("SOME /s/a", b "/s/*p/" [("p", "a")])
      val () = checkString "literal copied as written" ("SOME /a%20b/x", b "a%20b//x" [])
      val () = checkString "control and high bytes"
                 ("SOME /u/%0D%0A%00%FF", b "/u/:id" [("id", "\r\n\000\255")])

      val () = section "named / urlFor"
      val r =
        Router.make
          [ Router.named "home" (Router.get "/" (say ""))
          , Router.named "user" (Router.get "/users/:id" (say ""))
          , Router.named "user" (Router.get "/people/:id" (say ""))
          , Router.get "/plain" (say "") ]
      fun u n ps = showOpt (Router.urlFor r n ps)
      val () = checkString "home" ("SOME /", u "home" [])
      val () = checkString "first route with the name" ("SOME /users/a%2Fb", u "user" [("id", "a/b")])
      val () = checkString "unknown name" ("NONE", u "nope" [])
      val () = checkString "missing value" ("NONE", u "user" [])
      val () = checkString "routeName of a named route"
                 ("SOME x", showOpt (Router.routeName (Router.named "x" (Router.get "/" (say "")))))
      val () = checkString "routeName of a plain route"
                 ("NONE", showOpt (Router.routeName (Router.get "/" (say ""))))
      val () = checkString "renaming replaces the name"
                 ("SOME b", showOpt (Router.routeName (Router.named "b" (Router.named "a" (Router.get "/" (say ""))))))
      val () = checkString "a named route still matches"
                 ("Found ", showOutcome (req "GET" "/users/1") (Router.resolve r { method = "GET", path = "/users/1" }))

      val () = section "build round trip (generated)"
      val alphabet = "ab/ %?#.~:*+&=\000\n\255Z9"
      fun genValue allowSlash =
        let
          val n = next 7
          val s = CharVector.tabulate (n, fn _ => String.sub (alphabet, next (String.size alphabet)))
        in
          if allowSlash then s else String.translate (fn #"/" => "_" | c => str c) s
        end
      fun genCase () =
        let
          val k = next 4
          val segs = List.tabulate (k, fn i => if next 2 = 0 then ":p" ^ Int.toString i else "lit" ^ Int.toString i)
          val wild = next 3 = 0
          val pat = "/" ^ String.concatWith "/" (segs @ (if wild then ["*w"] else []))
                    ^ (if next 4 = 0 then "/" else "")
          val ps = List.mapPartial
                     (fn s => if String.isPrefix ":" s
                              then SOME (String.extract (s, 1, NONE), genValue false) else NONE) segs
                   @ (if wild then [("w", genValue true)] else [])
        in
          (pat, ps)
        end
      val cases = List.tabulate (6000, fn _ => genCase ())
      val built = List.map (fn (pat, ps) => (pat, ps, Router.build pat ps)) cases
      val bad =
        List.filter
          (fn (pat, ps, SOME u) => Router.matchPattern pat u <> SOME ps
                                   orelse Router.normalizePath u <> u
            | _ => false) built
      val () = checkInt "matchPattern gives the values back, and the URL has no dot segments"
                 (0, List.length bad)
      val some = List.length (List.filter (fn (_, _, u) => isSome u) built)
      val () = checkBool "both SOME and NONE occur" (true, some > 1500 andalso some < 5900)
      (* NONE must be for a stated reason, never for a usable set of values *)
      fun usable (pat, ps) =
        List.all
          (fn (k, v) =>
             if k = "w"
             then v = "" orelse List.all (fn f => f <> "" andalso f <> "." andalso f <> "..")
                                  (String.fields (fn c => c = #"/") v)
             else v <> "" andalso v <> "." andalso v <> "..") ps
      val () = checkInt "NONE exactly when a value is unusable"
                 (0, List.length (List.filter
                        (fn (pat, ps, u) => isSome u <> usable (pat, ps)) built))
    in
      ()
    end

  fun large () =
    let
      val () = section "large inputs"
      val n = 100000
      val big =
        List.tabulate (n, fn i =>
          Router.route (if i mod 2 = 0 then "GET" else "M" ^ Int.toString i)
            ("/r/" ^ Int.toString i ^ "/:x") (echo (Int.toString i)))
      val router = Router.make (big @ [Router.post "/r/:any/:x" (say "post")])
      fun q method path = showOutcome (req method path) (Router.resolve router { method = method, path = path })
      val () = checkString "last of 100000 routes" ("Found 99998[x=z]", q "GET" "/r/99998/z")
      val () = checkString "miss over 100000 routes" ("404", q "GET" "/q")
      val () = checkString "405 over 100000 routes" ("405 M99999,POST", q "GET" "/r/99999/z")
      val () = checkString "match over 100000 routes" ("SOME",
                 case Router.match router { method = "GET", path = "/r/99998/z" } of NONE => "NONE" | SOME _ => "SOME")
      val () = checkInt "routes" (n + 1, List.length (Router.routes router))
      val () = checkInt "toString size" (1733351, String.size (Router.toString router))
      val wideRoutes = List.tabulate (n, fn i => Router.route ("M" ^ Int.toString i) "/same" (say ""))
      val wide = Router.make wideRoutes
      val allowed = Router.allowedMethods wide "/same"
      val () = checkInt "100000 distinct methods in Allow (plus OPTIONS)" (n + 1, List.length allowed)
      val () = checkBool "sorted" (true,
                 let fun ok (a :: (t as b :: _)) = a < b andalso ok t | ok _ = true in ok allowed end)
      val () = checkInt "prefix + wrap + append over 100000 routes" (2 * n,
                 List.length (Router.routes (Router.append wide
                   (Router.make (Router.prefix "/p" (Router.wrap (fn h => h) wideRoutes))))))

      val deep = String.concat (List.tabulate (n, fn i => "/s" ^ Int.toString i))
      val () = checkString "normalizePath: 100000 plain segments" (deep, Router.normalizePath deep)
      val upDown = String.concat (List.tabulate (n, fn _ => "/a/b/../.."))
      val () = checkString "normalizePath: 100000 climbs" ("/", Router.normalizePath upDown)
      val () = checkString "normalizePath: 400000 parents" ("/", Router.normalizePath (String.concat (List.tabulate (4 * n, fn _ => "/.."))))

      val manyPat = String.concat (List.tabulate (n, fn i => "/:p" ^ Int.toString i))
      val manyPs = List.tabulate (n, fn i => ("p" ^ Int.toString i, "v" ^ Int.toString i))
      val manyUrl = Router.build manyPat (List.rev manyPs)
      val () = checkInt "build: 100000 captures"
                 (688890, case manyUrl of SOME u => String.size u | NONE => ~1)
      val () = checkBool "and back through matchPattern"
                 (true, Router.matchPattern manyPat (valOf manyUrl) = SOME manyPs)
      val () = checkString "checkPattern: 100000 distinct names" ("NONE", showOpt (Router.checkPattern manyPat))
      val () = checkString "checkPattern: 100000 names, one repeated"
                 ("SOME capture name used twice: p777", showOpt (Router.checkPattern (manyPat ^ "/:p777")))
      val wildValue = String.concatWith "/" (List.tabulate (n, fn i => "f " ^ Int.toString i))
      val () = checkBool "build: wildcard value of 100000 segments"
                 (true, case Router.build "/w/*p" [("p", wildValue)] of
                            SOME u => Router.matchPattern "/w/*p" u = SOME [("p", wildValue)]
                          | NONE => false)
      val () = checkInt "toOpenApiPath: 100000 captures"
                 (888890, String.size (Router.toOpenApiPath manyPat))
      val deepReq = Router.dispatchStd
                      (Router.makeWith { trailingSlash = Router.Redirect, caseSensitive = false }
                         [Router.get "/w/*p" (fn _ => fn ps => Http.text 200 (Int.toString (String.size (Router.paramOr ps "p" ""))))])
                      miss (req "GET" ("/W" ^ deep ^ "/"))
      val () = checkString "dispatchStd: path of 100000 segments" ("200 688890", showRes deepReq)
    in
      ()
    end

  (* Regression tests for the review of round 3. *)
  fun review () =
    let
      fun by tag = fn (rq : Http.request) => fn ps =>
        Http.response 200 (Headers.fromList [("X-By", tag), ("X-Method", #method rq)])
          (tag ^ "[" ^ showParams ps ^ "]")
      fun status (res : Http.response) = Int.toString (#status res)

      val () = section "review: redirect target stays on this site"
      val red =
        Router.makeWith { trailingSlash = Router.Redirect, caseSensitive = true }
          [ Router.get "/:user/:repo" (by "repo"), Router.get "/:name" (by "name")
          , Router.get "/d/e/f/" (by "def") ]
      fun loc method target =
        let val res = Router.dispatchStd red miss (req method target)
        in status res ^ " " ^ header res "Location" end
      val () = checkString "two leading slashes, slash removed" ("308 /evil.test/x", loc "GET" "//evil.test/x/")
      val () = checkString "two leading slashes, one segment" ("308 /evil.test", loc "GET" "//evil.test/")
      val () = checkString "three leading slashes" ("308 /evil.test/x", loc "GET" "///evil.test/x/")
      val () = checkString "backslash is escaped" ("308 /%5Cevil.test", loc "GET" "/\\evil.test/")
      val () = checkString "slash, backslash, slash" ("308 /%5C/evil.test", loc "GET" "/\\/evil.test/")
      val () = checkString "backslash inside a later segment" ("308 /a/b%5Cc", loc "GET" "/a/b\\c/")
      val () = checkString "absolute-form with an empty first segment"
                 ("308 /evil.test/x", loc "GET" "http://h.test//evil.test/x/")
      val () = checkString "HEAD too" ("308 /evil.test/x", loc "HEAD" "//evil.test/x/")
      val () = checkString "slash added after collapsing" ("308 /d/e/f/", loc "GET" "//d/e//f")
      val () = checkString "inner empty segments collapse" ("308 /a/b", loc "GET" "/a//b/")
      val () = checkString "dot segment between the slashes" ("308 /evil.test/x", loc "GET" "/.//evil.test/x/")
      val () = checkString "query keeps its backslash and slashes"
                 ("308 /a/b?u=//x\\y", loc "GET" "/a/b/?u=//x\\y")
      val () = checkString "an already escaped backslash is left alone"
                 ("308 /%5Cevil.test", loc "GET" "/%5Cevil.test/")
      (* generated: whatever the path, Location is "/" + a byte that is
         neither "/" nor "\", and holds no raw backslash before the query *)
      val alphabet = ["/", "/", "/", "\\", "a", "b.c", ".", "..", "%5C", "%2F", "\t", " ", "d", "e", "f", "//", "/\\"]
      fun genPath () = String.concat (List.tabulate (1 + next 7, fn _ => pick alphabet))
      fun sameSite l =
        String.size l >= 2 andalso String.sub (l, 0) = #"/"
        andalso String.sub (l, 1) <> #"/"
        andalso not (CharVector.exists (fn c => c = #"\\" orelse Char.ord c <= 32 orelse Char.ord c >= 127) l)
      fun trial (0, redirects, bad) = (redirects, bad)
        | trial (k, redirects, bad) =
            let
              val target = "/" ^ genPath ()
              val res = Router.dispatchStd red miss (req "GET" target)
            in
              if #status res = 308
              then trial (k - 1, redirects + 1,
                          if sameSite (header res "Location") then bad else bad + 1)
              else trial (k - 1, redirects, bad)
            end
      val (redirects, bad) = trial (6000, 0, 0)
      val () = checkBool "generated paths do produce redirects" (true, redirects > 500)
      val () = checkInt "generated: no redirect leaves the site" (0, bad)

      val () = section "review: asterisk-form and authority-form targets"
      fun std rt method target = Router.dispatchStd rt miss (req method target)
      val withOpt =
        Router.make [ Router.get "/a" (by "a"), Router.post "/b" (by "b")
                    , Router.options "/:x" (by "opt") ]
      val star = std withOpt "OPTIONS" "*"
      val () = checkString "OPTIONS * is not given to an OPTIONS capture route"
                 ("204 GET, HEAD, OPTIONS, POST", status star ^ " " ^ header star "Allow")
      val () = checkString "and that route still answers a real path"
                 ("200 opt[x=zz]", showRes (std withOpt "OPTIONS" "/zz"))
      val catchAll = Router.make [Router.get "/a" (by "a"), Router.any "/*rest" (by "fallback")]
      val star2 = std catchAll "OPTIONS" "*"
      val () = checkString "OPTIONS * is not given to an any catch-all"
                 ("204 GET, HEAD, OPTIONS", status star2 ^ " " ^ header star2 "Allow")
      val () = checkString "GET * is a miss with a catch-all" ("404 miss", showRes (std catchAll "GET" "*"))
      val capture =
        Router.make [Router.get "/a" (by "a"), Router.post "/b" (by "b"), Router.get "/:x" (by "x")]
      val () = checkString "GET * is a miss with a one-segment capture" ("404 miss", showRes (std capture "GET" "*"))
      val () = checkString "POST * is a miss, not 405" ("404 miss", showRes (std capture "POST" "*"))
      val () = checkString "HEAD * is a miss" ("404 miss", showRes (std capture "HEAD" "*"))
      val () = checkString "the path /* is still a path" ("200 x[x=*]", showRes (std capture "GET" "/*"))
      val () = checkString "CONNECT host:port is a miss, not 405" ("404 miss", showRes (std capture "CONNECT" "h.test:80"))
      val () = checkString "CONNECT host:port is a miss with a catch-all" ("404 miss", showRes (std catchAll "CONNECT" "h.test:80"))
      val () = checkString "CONNECT with a path is routed like any method" ("405", status (std capture "CONNECT" "/a"))
      val () = checkString "OPTIONS * with only any routes goes to the miss handler"
                 ("404 miss", showRes (std (Router.make [Router.any "/*r" (by "r")]) "OPTIONS" "*"))
      val () = checkString "OPTIONS * on an empty router" ("404 miss", showRes (std (Router.make []) "OPTIONS" "*"))
      val () = checkString "OPTIONS * under Redirect"
                 ("204", status (std red "OPTIONS" "*"))

      val () = section "review: every HEAD answer has an empty body"
      val getThenAny = Router.make [Router.get "/a/:x" (by "get"), Router.any "/a/b" (by "any")]
      val h1 = std getThenAny "HEAD" "/a/b"
      val () = checkString "HEAD runs the route GET runs" ("200 get", status h1 ^ " " ^ header h1 "X-By")
      val () = checkString "GET on the same path" ("get", header (std getThenAny "GET" "/a/b") "X-By")
      val () = checkString "its body is emptied" ("", #body h1)
      val () = checkString "the handler saw HEAD" ("HEAD", header h1 "X-Method")
      val anyThenGet = Router.make [Router.any "/a/b" (by "any"), Router.get "/a/:x" (by "get")]
      val h2 = std anyThenGet "HEAD" "/a/b"
      val () = checkString "an any route first: HEAD and GET agree" ("any any", header h2 "X-By" ^ " " ^ header (std anyThenGet "GET" "/a/b") "X-By")
      val () = checkString "HEAD through an any route: body emptied" ("", #body h2)
      val () = checkString "GET through an any route keeps its body" ("any[]", #body (std anyThenGet "GET" "/a/b"))
      val headFirst = Router.make [Router.head "/hd" (by "head"), Router.get "/hd" (by "get")]
      val h3 = std headFirst "HEAD" "/hd"
      val () = checkString "explicit HEAD route: runs, body emptied" ("head|", header h3 "X-By" ^ "|" ^ #body h3)
      val headLast = Router.make [Router.any "/hd" (by "any"), Router.get "/hd" (by "get"), Router.head "/hd" (by "head")]
      val () = checkString "explicit HEAD route wins wherever it is listed"
                 ("head", header (std headLast "HEAD" "/hd") "X-By")
      val () = checkString "POST through an any route keeps its body" ("any[]", #body (std headLast "POST" "/hd"))
      val () = checkString "resolve is not changed by this (HEAD finds the any route)"
                 ("Found any[]", showOutcome (req "HEAD" "/a/b")
                    (Router.resolve getThenAny { method = "HEAD", path = "/a/b" }))

      val () = section "review: dispatchStd compares methods exactly"
      val cased =
        Router.make [ Router.get "/u/:id" (by "u"), Router.route "purge" "/cache" (by "purge")
                    , Router.any "/hook" (by "hook") ]
      fun st method target =
        let val res = std cased method target
        in status res ^ " " ^ header res "Allow" end
      val () = checkString "GET" ("200 <none>", st "GET" "/u/1")
      val () = checkString "get is another method: 405" ("405 GET, HEAD, OPTIONS", st "get" "/u/1")
      val () = checkString "Get likewise" ("405 GET, HEAD, OPTIONS", st "Get" "/u/1")
      val () = checkString "head is not HEAD" ("405 GET, HEAD, OPTIONS", st "head" "/u/1")
      val () = checkString "options is not OPTIONS" ("405 GET, HEAD, OPTIONS", st "options" "/u/1")
      val () = checkString "options * is a miss" ("404 miss", showRes (std cased "options" "*"))
      val () = checkString "a lower-case method on an unknown path" ("404 miss", showRes (std cased "get" "/nope"))
      val () = checkString "route upper-cases, so PURGE matches" ("200 <none>", st "PURGE" "/cache")
      val () = checkString "and purge does not" ("405 OPTIONS, PURGE", st "purge" "/cache")
      val () = checkString "an any route takes every spelling" ("hook get", let val res = std cased "get" "/hook" in header res "X-By" ^ " " ^ header res "X-Method" end)
      val () = checkString "dispatch still folds the case"
                 ("200 u[id=1]", showRes (Router.dispatch cased miss (req "get" "/u/1")))
      val () = checkString "resolve still folds the case"
                 ("Found u[id=1]", showOutcome (req "get" "/u/1") (Router.resolve cased { method = "get", path = "/u/1" }))

      val () = section "review: match and dispatch on appended routers"
      fun m rt path =
        case Router.match rt { method = "GET", path = path } of
            SOME (h, ps) => #body (h (req "GET" path) ps)
          | NONE => "NONE"
      fun dsp rt path = showRes (Router.dispatch rt miss (req "GET" path))
      val strictA = Router.makeWith { trailingSlash = Router.Strict, caseSensitive = true } [Router.get "/a" (say "a")]
      val plainB = Router.make [Router.get "/b" (say "b")]
      val foldC = Router.makeWith { trailingSlash = Router.Ignore, caseSensitive = false } [Router.get "/Cc" (say "c")]
      val sb = Router.append strictA plainB
      val bs = Router.append plainB strictA
      val cb = Router.append foldC plainB
      val bc = Router.append plainB foldC
      val () = checkString "Strict + plain: match is strict for the second's routes" ("NONE", m sb "/b/")
      val () = checkString "Strict + plain: exact path" ("b", m sb "/b")
      val () = checkString "Strict + plain: dispatch" ("404 miss", dsp sb "/a/")
      val () = checkString "plain + Strict: match ignores the slash" ("a", m bs "/a/")
      val () = checkString "plain + Strict: dispatch" ("200 a", dsp bs "/a/")
      val () = checkString "folding + plain: match folds the second's routes" ("b", m cb "/B")
      val () = checkString "folding + plain: dispatch" ("200 c", dsp cb "/cC")
      val () = checkString "plain + folding: match is case-sensitive" ("NONE", m bc "/cc")
      val () = checkString "plain + folding: dispatch" ("404 miss", dsp bc "/B")
      val () = checkString "plain + folding: exact case" ("c", m bc "/Cc")
      val redAB = Router.append red plainB
      val res = Router.dispatchStd redAB miss (req "GET" "/x/y/")
      val () = checkString "Redirect + plain: dispatchStd redirects" ("308 /x/y", status res ^ " " ^ header res "Location")
      val () = checkString "plain + Redirect: no redirect" ("200", status (Router.dispatchStd (Router.append plainB red) miss (req "GET" "/x/y/")))

      val () = section "review: documented limits, pinned"
      val site = Router.make [Router.get "/static/*path" (by "static"), Router.get "/admin/:x" (by "admin")]
      fun body target = showRes (std site "GET" target)
      val () = checkString "a parent segment removes an empty segment (RFC 3986 order)"
                 ("200 admin[x=x]", body "/admin//../x")
      val () = checkString "so this is not /admin/x" ("404 miss", body "/public//../admin/x")
      val () = checkString "normalizePath keeps the empty segment" ("/admin/x", Router.normalizePath "/admin//../x")
      val () = checkString "escaped slashes carry parents into a capture"
                 ("200 static[path=a/../../admin/x]", body "/static/a/..%2f..%2fadmin/x")
      val () = checkString "normalizePath on the second one" ("/public/admin/x", Router.normalizePath "/public//../admin/x")
      val () = checkString "a segment that is only escaped parents"
                 ("200 static[path=../../admin]", body "/static/..%2f..%2fadmin")
      val () = checkString "normalizePath leaves such a segment as written"
                 ("/s/..%2f..%2fx", Router.normalizePath "/s/..%2f..%2fx")
      val () = checkString "parents and a NUL, nothing after"
                 ("static[path=..\\^@]", String.toString (#body (std site "GET" "/static/%2e%2e%00")))
      val () = checkString "a backslash is an ordinary byte" ("200 static[path=..\\admin]", body "/static/..\\admin")
      val () = checkString "dots followed by NUL are not a dot segment"
                 ("static[path=..\\^@/x]", String.toString (#body (std site "GET" "/static/%2e%2e%00/x")))

      val () = section "review: listings"
      val listed = Router.make [Router.any "/star" (say ""), Router.route "*" "/star" (say ""), Router.get "/g" (say "")]
      val () = checkString "toString tells an any route from a route for the method *"
                 ("any /star\n* /star\nGET /g\n", Router.toString listed)
      val () = checkString "routes gives both the method *"
                 ("*,*,GET", String.concatWith "," (List.map #method (Router.routes listed)))
      val () = checkStringList "allowedMethods lists the method * of a route \"*\" route"
                 (["*", "OPTIONS"], Router.allowedMethods listed "/star")
      val () = checkString "toOpenApiPath of a capture with no name" ("/{}/{}", Router.toOpenApiPath "/:/*")
      val () = checkString "build copies literal dot segments as written"
                 ("SOME /f/../x", showOpt (Router.build "/f/../:a" [("a", "x")]))
    in
      ()
    end

  fun run () =
    ( pins (); helpers (); normalize (); resolving (); standard ()
    ; withOptions (); composing (); reverse (); large (); review () )
end
