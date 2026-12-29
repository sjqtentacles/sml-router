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

Trailing slashes are normalized away (except the root `/`). The first matching
route wins. The query string is ignored for routing.

Request paths are split on `/` and then percent-decoded segment by segment:
`/%7Eme` matches `/~me`, and `/hello/John%20Doe` captures `John Doe`. An escaped
slash (`%2F`) stays inside its segment, so a captured value can contain `/`.
`..` segments are not resolved; check a capture before using it as a file name.

A capture can hold any byte, including CR, LF and NUL (`%0D%0A`, `%00`), and
`Http.serializeResponse` does not check header values, so encode a capture with
`Percent.encode` before putting it in a header such as `Location`. Code that
guards a path by looking at the raw `#target` sees it before decoding
(`/%61dmin` reaches the `/admin` route); put such checks in the handler.

Building a route whose `*name` is not the last segment raises `Router.Pattern`.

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

val make     : route list -> router
val match    : router -> { method : string, path : string } -> (handler * params) option
val dispatch : router -> (Http.request -> Http.response) -> Http.request -> Http.response
val matchPattern : string -> string -> params option
```

## Example

```sml
val app =
  Router.make
    [ Router.get "/" (fn _ => fn _ => Http.text 200 "home")
    , Router.get "/users/:id"
        (fn _ => fn ps => Http.text 200 ("user " ^ valOf (lookup ps "id")))
    , Router.get "/static/*path"
        (fn _ => fn ps => Http.text 200 ("serve " ^ valOf (lookup ps "path"))) ]

fun notFound _ = Http.text 404 "Not Found"
val res = Router.dispatch app notFound someRequest
```

See [`examples/app.sml`](examples/app.sml) (run `make example`):

```
200 GET / -> Welcome!
200 GET /hello/world -> Hello, world!
200 GET /static/css/app.css -> would serve: css/app.css
404 GET /nope -> Not Found
```

## Build

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make example     # build + run examples/app
```

**39 deterministic checks**, green under both compilers.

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
examples/app.sml       routed app over hand-built requests
test/                  Harness suite (39 checks)
```

## License

MIT. See [LICENSE](LICENSE).
