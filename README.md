# sml-router

[![CI](https://github.com/sjqtentacles/sml-router/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-router/actions/workflows/ci.yml)

A pure HTTP router for Standard ML: match a request's method + path against
ordered route patterns, capture path parameters, and dispatch to a pure
`request -> response` handler. No sockets - the whole router is deterministic
and testable over hand-built requests.

Builds and tests identically under **MLton** and **Poly/ML**. Vendors
[`sml-http`](https://github.com/sjqtentacles/sml-http) (which vendors
[`sml-uri`](https://github.com/sjqtentacles/sml-uri)).

## Pattern syntax

`"/"`-separated segments:

- a **literal** segment matches itself (`/users`)
- **`:name`** captures one segment as a parameter (`/users/:id`)
- **`*name`** (last segment only) captures the rest of the path, including
  slashes (`/static/*path`)

A literal segment cannot begin with `:` or `*`, since that makes it a capture.

Trailing slashes are normalized away (except the root `/`) and repeated slashes
collapse, inside a wildcard capture too: `/static/*path` on `/static/a//b/`
captures `a/b`. The first matching route wins. `dispatch` and `dispatchStd`
ignore the query string; `match`, `resolve` and `matchPattern` take a path
with no query (`matchPattern "/users/:id" "/users/7?tab=posts"` captures
`7?tab=posts`).

Request paths are split on `/` and then percent-decoded segment by segment:
`/%7Eme` matches `/~me`, and `/hello/John%20Doe` captures `John Doe`. An escaped
slash (`%2F`) stays inside its segment, so a captured value can contain `/`.
`match`, `resolve`, `matchPattern` and `dispatch` do not resolve `..` segments;
`dispatchStd` does (see below). Either way, check a capture before using it as
a file name: only a whole segment counts as `..`, so an escaped slash carries
it inside one segment (`/static/..%2f..%2fadmin` captures `../../admin`), and
a backslash or a trailing NUL keeps it from being one (`/static/..\admin`
captures `..\admin`, `/static/%2e%2e%00` captures `..` followed by NUL).

A capture can hold any byte, including CR, LF and NUL (`%0D%0A`, `%00`), and
`Http.serializeResponse` does not check header values, so encode a capture with
`Percent.encode` before putting it in a header such as `Location`. Code that
guards a path by looking at the raw `#target` sees it before decoding
(`/%61dmin` reaches the `/admin` route); put such checks in the handler.

Building a route whose `*name` is not the last segment raises `Router.Pattern`.
`checkPattern` reports that and two things `route` lets through: a capture with
no name, and a capture name used twice.

## Standard dispatch

`dispatch` sends every miss to one handler. `dispatchStd` gives the answers
RFC 9110 asks for:

- the path has its dot segments removed first (RFC 3986 section 5.2.4, escaped
  dots such as `%2e%2e` included), so `/static/../../etc/hosts` is matched as
  `/etc/hosts` and cannot reach a `/static/*path` route;
- `HEAD` runs a `HEAD` route if one matches, otherwise the route `GET` would
  run; every answer to `HEAD` has its body emptied and its headers kept;
- `OPTIONS` with no `OPTIONS` route gets `204` with an `Allow` header;
- `OPTIONS *` gets `204` with the methods of the whole router, and `*` is never
  matched against a pattern (nor is the `host:port` target of `CONNECT`);
- a path that exists only under other methods gets `405` with `Allow`;
- everything else goes to the miss handler.

`dispatchStd` compares the method exactly as sent, as RFC 9110 section 9.1
says: `get /users/7` is not `GET` and gets `405`. `dispatch`, `match` and
`resolve` fold the case.

Dot removal follows the RFC to the letter, which keeps empty segments: in
`/admin//../x` the `..` removes the empty segment and the route for `/admin/x`
runs. A proxy that merges repeated slashes before removing dots (a common
default) reads that path as `/x`, and reads `/public//../admin/x` as
`/admin/x` where `dispatchStd` finds no route. So do not rely on a path-prefix
rule that is enforced only in front of the application.

`resolve` is the same decision without a request: `Found`, `MethodNotAllowed`
with the sorted methods, or `NotFound`. It splits and decodes each pattern once
per router and the path once per call, where `match` does both again for every
route it tries.

## Options

`makeWith { trailingSlash, caseSensitive }` builds a router with other matching
rules (`make` is `Ignore` and `true`):

- `Ignore`: `/a` and `/a/` are the same path.
- `Strict`: they differ; a path matches a pattern only when both end in a slash
  or neither does. A final wildcard matches either way and keeps the slash in
  its capture.
- `Redirect`: as `Strict`, and `dispatchStd` answers a path that matches only
  with its trailing slash added or removed with `308` and a `Location` header
  (query kept). The `Location` path is rebuilt from the non-empty segments and
  a backslash in it is escaped, so it always points at the same site:
  `//other.example/x/` redirects to `/other.example/x`.
- `caseSensitive = false` folds ASCII case in literal segments. Captures keep
  the case of the request.

## Route groups

```sml
val api =
  Router.prefix "/api/v1"
    (Router.wrap requireLogin
       [ Router.named "note" (Router.get "/notes/:id" showNote)
       , Router.post "/notes" createNote ])

val site = Router.make (Router.get "/" home :: api)
val url  = Router.urlFor site "note" [("id", "12")]   (* SOME "/api/v1/notes/12" *)
```

`prefix` puts segments in front of each pattern, `wrap` puts a
`(request -> response) -> request -> response` layer around each handler (the
shape `sml-middleware` uses), and `append` joins two routers. `build` and
`urlFor` fill a pattern's captures and percent-encode them; they return `NONE`
rather than a path that would not match the pattern again with the same values
(a missing or empty value, a `.` or `..` value, an empty segment inside a
wildcard value).

## API sketch

```sml
type params  = (string * string) list
type handler = Http.request -> params -> Http.response

exception Pattern of string   (* a wildcard that is not the last segment *)

val route : string -> string -> handler -> route   (* method pattern handler *)
val get   : string -> handler -> route
val post  : string -> handler -> route
val put   : string -> handler -> route
val del   : string -> handler -> route
val patch   : string -> handler -> route
val head    : string -> handler -> route
val options : string -> handler -> route
val any     : string -> handler -> route            (* every method; toString prints "any" *)
val methods : string list -> string -> handler -> route list

val make     : route list -> router
val match    : router -> { method : string, path : string } -> (handler * params) option
val dispatch : router -> (Http.request -> Http.response) -> Http.request -> Http.response
val matchPattern : string -> string -> params option

(* 404 versus 405, HEAD, OPTIONS *)
datatype outcome = Found of handler * params | MethodNotAllowed of string list | NotFound
val resolve        : router -> { method : string, path : string } -> outcome
val allowedMethods : router -> string -> string list
val dispatchStd    : router -> (Http.request -> Http.response) -> Http.request -> Http.response
val normalizePath  : string -> string               (* RFC 3986 5.2.4 *)

(* options *)
datatype slashPolicy = Ignore | Strict | Redirect
val makeWith : { trailingSlash : slashPolicy, caseSensitive : bool } -> route list -> router

(* captured parameters (first pair per name) *)
val param    : params -> string -> string option
val paramOr  : params -> string -> string -> string  (* params name default *)
val paramInt : params -> string -> int option        (* 32-bit range, never raises *)

(* route groups *)
val prefix : string -> route list -> route list
val wrap   : ((Http.request -> Http.response) -> Http.request -> Http.response)
             -> route list -> route list
val append : router -> router -> router

(* looking inside *)
val checkPattern  : string -> string option          (* SOME reason, or NONE *)
val routes        : router -> { method : string, pattern : string } list
val toString      : router -> string                 (* "METHOD pattern" lines *)
val toOpenApiPath : string -> string                 (* "/users/:id" -> "/users/{id}" *)

(* URL building *)
val build     : string -> params -> string option    (* pattern params *)
val named     : string -> route -> route
val routeName : route -> string option
val urlFor    : router -> string -> params -> string option
```

The comments in `router.sig` give the exact rules for each.

## Example

```sml
val app =
  Router.make
    [ Router.get "/" (fn _ => fn _ => Http.text 200 "home")
    , Router.get "/users/:id"
        (fn _ => fn ps => Http.text 200 ("user " ^ Router.paramOr ps "id" ""))
    , Router.get "/static/*path"
        (fn _ => fn ps => Http.text 200 ("serve " ^ Router.paramOr ps "path" "")) ]

fun notFound _ = Http.text 404 "Not Found"
val res = Router.dispatch app notFound someRequest
val std = Router.dispatchStd app notFound someRequest   (* adds 405, HEAD, OPTIONS *)
```

See [`examples/demo.sml`](examples/demo.sml) (run `make example`):

```
200 GET / -> Welcome!
200 GET /hello/world -> Hello, world!
200 GET /static/css/app.css -> would serve: css/app.css
404 GET /nope -> Not Found
```

[`examples/features.sml`](examples/features.sml) runs after it and shows
`dispatchStd` on a case-insensitive `Redirect` router built from a prefixed,
wrapped group, then the route table and URL building. Its first part prints:

```
-- standard dispatch --
200 GET /api/v1/notes -> all notes  [X-Api: v1]
200 GET /API/V1/Notes/12 -> note #12  [X-Api: v1]
400 GET /api/v1/notes/twelve -> the id must be a number  [X-Api: v1]
200 HEAD /api/v1/notes/12 -> (no body)  [X-Api: v1]
405 DELETE /api/v1/notes/12 -> (no body)  [Allow: GET, HEAD, OPTIONS]
204 OPTIONS /api/v1/notes -> (no body)  [Allow: GET, HEAD, OPTIONS, POST]
308 GET /api/v1/notes/?page=2 -> (no body)  [Location: /api/v1/notes?page=2]
404 GET /api/v1/notes/12/files/a/../../../../../secret -> Not Found
200 GET /api/v1/notes/12/files/img/logo%20v2.png -> file img/logo v2.png  [X-Api: v1]
200 PURGE /api/v1/echo -> echo of PURGE  [X-Api: v1]
404 GET /nowhere -> Not Found
```

## Build

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make example     # build + run the examples
```

**447 deterministic checks**, green under both compilers with byte-identical
output (`make verify-identical`).

## Installation

```
require {
  github.com/sjqtentacles/sml-router
}
```

then `smlpkg sync`, or vendor under `lib/github.com/sjqtentacles/sml-router/`
and reference `sml-router.mlb`.

## Layout

```
lib/github.com/sjqtentacles/
  sml-router/
    router.{sig,sml}   pattern matching + method dispatch
    sources.mlb sml-router.mlb
  sml-http/ sml-uri/   vendored dependencies (committed)
examples/demo.sml      routed app over hand-built requests
examples/features.sml  dispatchStd, groups, options, URL building
test/                  Harness suite (447 checks): test.sml, features.sml
```

## License

MIT. See [LICENSE](LICENSE).
