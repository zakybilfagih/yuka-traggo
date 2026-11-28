# yuka-traggo plan

A clone of [Traggo](https://github.com/traggo/server) **v0.8.3**, the tag-based
time tracker, in OCaml on [Yuka](https://github.com/davesnx/yuka) and
yuka-server. The project setup follows `~/yuka-gotify`.

Traggo v0.8.3 is the spec. Where this plan and Traggo disagree, Traggo wins,
except where a decision below says otherwise.

## Decisions

### Project

- Lives in `~/yuka-traggo`, package `yuka-traggo`, a local git repo with one
  commit per stage. The GitHub repo `zakybilfagih/yuka-traggo` is created and
  pushed only when asked.
- Copies yuka-gotify's setup: `Makefile` (`init`, `build`, `test`, `bundle`,
  `serve`, `serve-modules`, `dev`, `clean`), `dune-project` with the mlx
  dialect and Melange, `yuka-traggo.opam.template` with its pin-depends (Dave's
  dune and Melange, ache), `scripts/patch-yuka-opam.sh`, OCaml 5.5.2, and
  `YUKA` to build against a local Yuka checkout.
- Same layout as yuka-gotify:
  - `core/`: DB, auth, domain logic (no HTTP views)
  - `server/`: `main.ml`, handlers, loaders, pages
  - `shared/`: islands and components (`.mlx`), compiled for server and client
  - `client/`: the Melange entry point bundled by esbuild into `dist/`
  - `test/`: alcotest suites
- Only the domain code changes; yuka-server sessions and CSRF stay as in
  yuka-gotify.

### Data

- SQLite only. MySQL and Postgres are not supported.
- On startup, create the tables with `CREATE TABLE IF NOT EXISTS`, using the
  same DDL gorm writes for SQLite (table and column names, types, foreign keys
  with `ON DELETE CASCADE`, unique indexes). An existing `traggo.db` opens
  unchanged, and a database made by this clone opens in Traggo.
- Tables (from `model/`): `users`, `devices`, `tag_definitions`, `time_spans`,
  `time_span_tags`, `user_settings`, `dashboards`, `dashboard_entries`,
  `dashboard_tag_filters`, `dashboard_ranges`.
- Passwords are bcrypt with cost `TRAGGO_PASS_STRENGTH`, as Traggo's
  `user/password`.
- The default admin user is created when there are no users, as `main.go`
  does.

### API

- No public API, and no GraphQL. The UI uses Yuka loaders and server actions.
  A small JSON API for scripts (for example start and stop a timer) may come
  later and is out of scope now.

### Configuration

- Read Traggo's environment variables, and a `.env` file, with the same
  defaults:

  | Variable | Default |
  |---|---|
  | `TRAGGO_PORT` | `3030` |
  | `TRAGGO_LOG_LEVEL` | `info` |
  | `TRAGGO_DEFAULT_USER_NAME` | `admin` |
  | `TRAGGO_DEFAULT_USER_PASS` | `admin` |
  | `TRAGGO_PASS_STRENGTH` | `10` |
  | `TRAGGO_DATABASE_CONNECTION` | `data/traggo.db` |

- `TRAGGO_DATABASE_DIALECT` is accepted only as `sqlite3`.
- `YUKA_SECRET` (at least 32 bytes) signs the session and CSRF cookies, as in
  yuka-gotify. No CLI flags replace these variables.

### Auth and devices

- Signing in creates a `devices` row, as in Traggo. "Remember me" picks the
  type: `ShortExpiry` (1 hour), `LongExpiry` (30 days), or `NoExpiry` (365
  days, as `DeviceType.Seconds`). The devices table is the source of truth for
  expiry, `active_at`, and revoking.
- A cookie named `traggo`, signed with `YUKA_SECRET`, carries the device
  token; yuka-server's Origin check protects the forms. Traggo sets the
  cookie's max-age to the device type's seconds and moves it on with
  `active_at`; a Yuka loader cannot set a cookie, so this cookie lasts 400
  days and the device's `active_at` alone decides the expiry (checked on
  every request, and the device is then deleted).
- Expired devices are cleaned up as in `auth/cleanup.go`.
- Admin-only pages and actions check `users.admin`, as `auth/hasrole.go`.

### Time zones

- Time spans store `start_utc`, `end_utc`, `start_user_time`,
  `end_user_time`, and `offset_utc`, as in Traggo.
- The offset comes from the browser: a small script stores its time zone in a
  cookie, and forms send a hidden offset field. Without either, use the
  server's time zone.

### UI

- A close copy of Traggo's Material-UI look and its themes: `GruvboxDark`,
  `GruvboxLight`, `MaterialDark`, `MaterialLight`.
- Every page and form works without JavaScript; islands add the rest.
- Forms that change data are Yuka.Form actions (`shared/actions.ml`, the
  `Post_form` island): without JavaScript they post and get a 303, or the
  page again with its errors (422); with it they submit with no page load
  and show errors in place. Sign-in and sign-out stay plain posts, since
  they set and drop the session cookie, and the drags of the calendar and
  the dashboard post in the background.
- **Timer**: several timers may run at once, ticking at the top of the list,
  with continue (a new span with the same tags) and stop. The ticking is an
  island; the server stores only start and stop. No live sync between tabs or
  devices: a reload or navigation picks up changes.
- **Tag input**: `key:value` with suggestions of keys, then of values already
  used for that key, and an offer to create the definition for an unknown key,
  as an island. Without JS it is a plain text field; the server parses
  `key:value key2:value2` and redirects to create any unknown key.
- **List view**: paged by cursor as Traggo's `timeSpans` query, with infinite
  scroll as an island and a "more" link without JS.
- **Calendar**: our own week, day, and month grid in mlx, rendered on the
  server (no FullCalendar). Drag to create, move, and resize is an island.
  Without JS the calendar is read-only, with links to edit spans.
- **Dashboards**: charts are SVG drawn in OCaml on the server (no recharts):
  pie, bar, stacked bar, line, horizontal table, vertical table. Tooltips and
  legend toggling are islands. The layout keeps the `desktop_position` and
  `mobile_position` JSON in react-grid-layout's shape and renders it with CSS
  grid; drag and resize in edit mode are an island.
- **Settings**: all four user settings work: theme, date locale (`German`,
  `American`, `American24h`, `British`, `Australian`), first day of the week,
  and date input style. `Native` is `<input type="datetime-local">`; `Fancy`
  is a picker island that becomes the native input without JS.

### Correctness

- Port Traggo's `time` (`parse.go`, `range.go`, `interval.go`),
  `statistics` (`summary.go`, `summary2.go`), and `dashboard` logic exactly:
  relative ranges such as `now-7d`, `now/w`, `now/M`; interval bucketing
  (`hourly`, `daily`, `weekly`, `monthly`, `yearly`, `single`); tag include and
  exclude filters; first day of the week.
- Port their Go unit tests one for one as alcotest cases.

### Tests

- Core unit tests: the ported Go tests, and the DB layer against the schema.
- A schema test compares our DDL with a database made by Traggo v0.8.3.
- HTTP tests drive pages and actions (sign-in, devices, the timer, CRUD,
  permissions), in the style of yuka-gotify's `test/api_test.ml`.

### Reference

- `make reference` runs `traggo/server:0.8.3` in Docker next to the clone. It
  is the oracle for the schema, side-by-side UI screenshots, and statistics
  output on the same data.

### Deployment

- Copy yuka-gotify's Railway setup (`deploy/Dockerfile`, `entrypoint.sh`, a
  volume for `data/`), set up in the last stage.

## Stages

Each stage is one commit, and ends with `make build` and `make test` passing
and its pages checked in a browser against the reference.

1. [x] **Scaffold**: copy the yuka-gotify setup, rename to yuka-traggo, config
   from `TRAGGO_*` and `.env`, schema creation, default admin, an empty signed-in
   shell with Traggo's layout, `make reference`, the schema test.
2. [x] **Auth and devices**: sign-in with remember me, sign-out, device
   expiry, `active_at`, cleanup, the Devices page with revoke.
3. [x] **Users**: admin user management (create, edit, delete, admin flag).
   Traggo has no page to change one's own password, so neither does this.
4. [x] **Tags**: tag definitions with colors and usage counts, create, edit,
   delete.
5. [x] **Time spans and timer**: the list view with cursor paging, create,
   edit, delete, the tag input, running timers with continue and stop, the
   time zone cookie and offset field.
6. [x] **Calendar**: week, 5 day, and day grids (Traggo has no month view),
   drag to create, move, and resize. Event colors and labels are ported from
   color-hash 1.0.3, pretty-ms 5, and Material UI's getContrastText. As in
   Traggo, running timers cannot be dragged, and the START event starts an
   untagged timer. Without JS, the calendar is read-only except for START,
   STOP, and the span card, and it opens at midnight rather than 6:30.
7. [x] **Settings and themes**: the four themes, date locale, first day of the
   week, date input style. The date locales are moment 2.30.1's data
   (`shared/locale.ml`, tested against moment) and apply where Traggo uses
   moment: list headings, calendar labels, Devices' relative times. As in
   Traggo, the calendar title stays English. Fancy is our own picker island
   (a text field in the locale's format, a month grid, an hour and minute
   dial), close to Material UI pickers but not a copy; without JS it is the
   native input. Redirect query values are now percent-encoded, fixing
   `?back=` values that contain `&`.
8. [x] **Dashboards and statistics**: the ported `time`, `statistics`, and
   `dashboard` logic and tests, dashboards and ranges CRUD, entries with tag
   filters, the SVG charts and tables, the grid layout and edit mode.
9. [x] **Deploy**: the Railway image and volume, README. The image takes
   the server built on the host (glibc 2.43+) and keeps the database on the
   volume at `/data`; `YUKA_SECURE=1` makes the cookies secure behind HTTPS.

## Out of scope

- GraphQL and any public API.
- MySQL and Postgres.
- Live sync between devices.
