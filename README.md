# yuka-traggo

A clone of [Traggo](https://traggo.net) 0.8.3, the tag-based time tracker, in
OCaml on [Yuka](https://github.com/davesnx/yuka) and its built-in server,
yuka-server. One binary serves a web UI with Traggo's Material look,
server-rendered with Yuka islands, on Traggo's SQLite schema: it opens a
database of Traggo 0.8.3 as is.

Features:

- **Timesheet list**: the tracker, running timers with stop and continue,
  span cards that save on each change, the tag input with suggestions and
  Create Tag, notes, and paging.
- **Calendar**: week, 5 day and day views, drag to create, move and resize,
  and the span popup at its event.
- **Dashboards**: ranges, entries with tag filters, pie, bar, stacked bar and
  line charts as SVG, tables, and the grid layout with edit mode.
- **Tags, Devices, Users and Settings**: create, edit and delete; device
  expiry; the four themes, date locales, first day of the week, and the
  Native or Fancy date input.

Every page and form also works without JavaScript.

Not implemented: the GraphQL API, MySQL and Postgres, and live sync between
devices.

## Requirements

- [opam](https://opam.ocaml.org) 2.x
- Node.js and npm (for esbuild, which bundles the client)
- Docker, only for `make reference`

## Setup

```bash
git clone https://github.com/zakybilfagih/yuka-traggo
cd yuka-traggo
make init YUKA=/path/to/yuka
```

`make init` creates a local opam switch in `_opam` with OCaml 5.5.2, pins
`yuka` and `yuka-server` to `YUKA`, installs the dependencies of
`yuka-traggo.opam`, and runs `npm install`. The first run builds the compiler
and every dependency, so it takes a while.

The app needs Yuka's `main` with the open pull requests
[#79](https://github.com/davesnx/yuka/pull/79) (`Browser.navigate
~transition`, `data-yuka-transition`) and
[#90](https://github.com/davesnx/yuka/pull/90) (`Yuka.Remote` fixes). Point
`YUKA` at a checkout with both merged. The Makefile's default is a branch on
the author's machine; once the pull requests are merged, use
`git+https://github.com/davesnx/yuka.git#main`.
[scripts/patch-yuka-opam.sh](scripts/patch-yuka-opam.sh) edits Yuka's opam
files during the pin so that it builds as a pinned package.

## Build and run

The server needs a secret of at least 32 bytes, which signs the session
cookie and the CSRF tokens:

```bash
export YUKA_SECRET="$(openssl rand -hex 32)"
make serve
```

Open http://localhost:3030 and sign in as `admin` / `admin`.

| Target | What it does |
|---|---|
| `make init` | Create the switch and install the dependencies |
| `make build` | Build the server and the client |
| `make test` | Run the tests |
| `make bundle` | Bundle the client and minify the stylesheet with esbuild into `dist/` |
| `make serve` | Bundle, then serve on `PORT` (default 3030) |
| `make serve-modules` | Serve the unbundled module tree |
| `make dev` | Rebuild, restart and reload on change |
| `make reference` | Run Traggo 0.8.3 in Docker on port 3031, with its data in `reference/` |
| `make clean` | Remove the build and the bundle |

### Configuration

As Traggo, the server reads `TRAGGO_*` environment variables, which a `.env`
file in the working directory may set:

| Variable | Default |
|---|---|
| `TRAGGO_PORT` | `3030` |
| `TRAGGO_LOG_LEVEL` | `info` |
| `TRAGGO_DEFAULT_USER_NAME` | `admin` |
| `TRAGGO_DEFAULT_USER_PASS` | `admin` |
| `TRAGGO_PASS_STRENGTH` | `10` |
| `TRAGGO_DATABASE_DIALECT` | `sqlite3`, the only one supported |
| `TRAGGO_DATABASE_CONNECTION` | `data/traggo.db` |

The default user is created when the database has no user. Yuka's variables:

- `YUKA_SECRET`: required, at least 32 bytes.
- `YUKA_SECURE=1`: secure cookies, for a site behind HTTPS. Browsers accept
  those over plain HTTP only on `localhost`.
- `YUKA_ROOT`: the directory that holds `_build/`, `dist/` and `static/`
  (default the working directory).

### Caching

With `dist/` from `make bundle`, the server serves the esbuild bundle: its
chunks have a hash in their names and are cached for a year (`immutable`),
and the entry `main.js` is `no-cache`. The stylesheet, `dist/style.css`
minified (else `static/style.css`), is served at
`/_yuka/css/style-HASH.css`, with a hash of its text, also cached for a
year. Pages are `no-store`. yuka-server does not compress responses. In dev
(`YUKA_DEV=1`) the stylesheet is `/static/style.css`, read on each
request, so an edit shows without a restart.

## Deploy

[deploy/](deploy) has the Docker image that runs on Railway. It does not
build anything: it takes the server built here, so build on a machine with
glibc 2.43 or later. Put the build next to the two files:

```bash
make bundle
out=$(mktemp -d) && mkdir -p $out/app/_build/default/server $out/app/_build/default/client
cp deploy/Dockerfile deploy/entrypoint.sh $out/
cp _build/default/server/main.exe $out/app/_build/default/server/
cp _build/default/client/yuka_islands.json $out/app/_build/default/client/
cp -r dist static $out/app/
cd $out && railway up --service yuka-traggo --no-gitignore --ci
```

Attach a volume at `/data` (or set `DATA` to its path): the database is
`$DATA/traggo.db`, and an empty volume starts with only the default user. Set
`YUKA_SECRET` on the service, and `TRAGGO_DEFAULT_USER_PASS` before the first
start. The server listens on Railway's `PORT` and sets `YUKA_SECURE=1`.

## Layout

- `core/`: configuration, the SQLite store, and the ported time, statistics
  and calendar logic
- `server/`: the pages, form handlers, loaders and charts
- `shared/`: islands and code that runs on both the server and in the browser
- `client/`: the browser entry point
- `Routes.ml`: the routes
- `test/`: the tests
- `deploy/`: the Docker image for Railway
- `PLAN.md`: the decisions and stages of the port

## License

GPL-3.0, as Traggo, see [LICENSE](LICENSE).
