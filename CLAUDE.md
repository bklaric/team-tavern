# TeamTavern

A team-finding site for gamers. One PureScript codebase produces both the
browser SPA and the Node API server; both compile with a single `spago build`
and share their HTTP contract as PureScript types.

## Layout

```
src/TeamTavern/
  Routes/         the HTTP contract, shared by client and server
  Server/         Node API (Jarilo handlers over Postgres)
  Client/         Halogen SPA, its styles and static assets
  Shared/         static data both sides need (languages, timezones)
  Database/       SQL schema and seed data
stacks/           docker compose files, Caddyfiles, the local env file and the seed
test-playwright/  the Playwright suite and the stack boot it runs first
test/             a stub; nothing runs it
```

`bundle.ps1`, `up.ps1`, `down.ps1` and `deploy.ps1` at the root build, run and
ship it.

Generated, never edited, all git-ignored: `output/` (compiled PureScript),
`dist/` (one build per environment: `dist/local/` is what the local stack runs,
`dist/production/` and `dist/staging/` what a deploy ships), `.spago/`,
Playwright's `playwright-report/` and `test-results/`, and
`test-playwright/screenshots/`.

## Environment

- **Node and npm** are pinned by mise in `mise.toml`; with mise activated
  the right versions are picked up automatically. The `tt-node` service in
  both compose files under `stacks/`, and the local stack's `tt-discord`,
  `tt-mail`, `tt-steam` and `tt-google` services, pin the same Node version for
  their containers, and nothing enforces agreement, so change all six
  together.
- **purs, spago, sass, esbuild, sharp and Playwright** come from `devDependencies`, so
  setup is `npm install` plus, for the browser Playwright drives,
  `./node_modules/.bin/playwright install chromium`, which downloads Chromium
  into a per-user cache outside the repo. No global installs.
- **Windows PowerShell** runs the build, stack and deploy scripts, from the
  repo root. It reads a `.ps1` without a byte order mark in the ANSI code page,
  so they stay ASCII. Deploying takes `ssh`, `scp`, `tar` and `curl.exe`, which
  Windows ships.
- **Git Bash** runs the bash scripts that don't run in a container or on a
  server, under `redesign/` and `.claude/skills/`.
- **Docker Desktop** (WSL2 backend on Windows) for the local stack.
- **Cloud sessions (Linux):** the environment's setup script provides the
  sibling checkouts, PowerShell 7, mise's Node and npm, the Chromium build
  Playwright expects and the local stack's images. Docker's daemon is not
  running at the start of a session: start it with `dockerd &`. Run the scripts
  as `pwsh ./bundle.ps1 ...`.

## Build and verify

```powershell
mise install                      # once, the pinned Node and npm
npm install                       # once
spago build                       # compile everything into output/
.\bundle.ps1 -environment local   # spago build, then the client and the server, into dist/local/
.\up.ps1                          # bring the local stack up from dist/local/, at http://localhost:8020
.\down.ps1                        # take it down
npm test                          # boot the local stack afresh and run the Playwright suite
npm run typecheck                 # tsc over test-playwright/ and playwright.config.ts
.\deploy.ps1 -server user@host    # build production, ship it as a new release and check it answers
```

Bare `spago` and `purs` are the project's own copies: `mise.toml` puts
`node_modules/.bin` on PATH inside the repo, and `bundle.ps1` puts it there
itself, so a build never runs a spago or purs installed globally. Run plain
`spago build`, never `npx spago`, which dies with `spawn EINVAL` on Windows.

`npm test` is Playwright, configured in `playwright.config.ts`.
`test-playwright/stack.setup.ts` takes the local stack down, brings it back up,
builds the site's database anew from the seed and waits for `/api/games` to
answer, and the specs in `test-playwright/integration/` then run against it.
The stack runs `dist/local/`, so `.\bundle.ps1 -environment local` has to have
run first; the setup says so rather than letting the wait time out.

A spec drives the site through the browser, as a player would: it sets up what it
needs through the pages and asserts on what they show, never by calling the API
or the database. What the API answers can be right while the page shows the wrong
thing, and only the page is what players see.

An in-app link writes the URL at once and draws the page a tick later, so a spec
waits for the page, not the URL, before acting on it: `expectPage` in
`test-playwright/pages.ts` waits for the path the router marks on the page it has
drawn. `toHaveURL` is for where the URL itself is what's under test.

Nothing typechecks the suite on the way to running it, since Playwright strips
the types without reading them, so `npm run typecheck` is a separate step.

A change is verified when `spago build` reports no errors, the specs that cover
what it touches pass, and the affected page or endpoint behaves in the running
stack. Name those specs, `npm test -- feed.spec.ts post-page.spec.ts`; the stack
setup still runs first. The full suite takes a long while, so run it only when a
change reaches across the site, such as the router, the header or the shared
styles, and no handful of specs covers it.

`test-playwright/screenshots.mjs` shoots every screen of the site at 375 px and
1280 px against the running local stack, into `test-playwright/screenshots/`, for
checking a change by eye; `--only=<text>` picks scenes by name. It makes what
the seed lacks, a conversation or a block, through the pages, so run it on a
stack the next `npm test` reseeds.
`phone.spec.ts` holds every page and overlay to a 375 px window with the
longest names a player can give.

`.\bundle.ps1 -environment <local|staging|production> [-target client,server]`
builds into `dist/<environment>/`, each environment into its own directory, so
a production build leaves the local one alone. Both targets are built unless
`-target` names one. It runs `spago build` first and stops at the first
failure, checking the exit code of every native tool it runs. Each bundle's
entry point is a stub on stdin that imports the module's `main` and calls it.

- **`client`** compiles Sass and bundles the client into `client/`, under file
  names hashed anew on every build, which it writes into both index files. It
  empties the directory rather than removing it, since a running Caddy has it
  mounted, so a rebuilt client shows on the next page load.
- **`server`** is everything else. It bundles the server into
  `server/server.js` with `bcrypt`, `pg` and `@aws-sdk/client-sesv2` left
  external, beside the root `package.json` and lockfile, which the container
  installs with `--omit=dev`, so the build toolchain never enters the image.
  It puts `base.Caddyfile` and the environment's Caddyfile, as `Caddyfile`, at
  the root with the stack's compose file. For `local` that is
  `stacks/local.docker-compose.yml`, with `stacks/local.env` as `.env` and the
  four stand-ins, each `<Name>Stub/Main.purs` bundled into
  `<name>-stub/main.js`. For a server it is `stacks/server.docker-compose.yml`
  and `backup-database.sh`, with no `.env`. Both compose files name their
  project `teamtavern`, so the stack has the same name whichever directory it
  runs from.

## Running the stack

One local stack, which the tests and local development share:
`dist/local/docker-compose.yml`, project `teamtavern`, at
<http://localhost:8020>. 8020 rather than 80, so it runs beside other
projects' local stacks.

```powershell
.\up.ps1           # recreate every container, so a new build is picked up
.\up.ps1 -reseed   # and build the site's database anew from the seed
.\down.ps1
```

A rebuilt client shows on the next page load; a rebuilt server takes `.\up.ps1`.

Caddy listens on 80 inside the compose network, where the site also answers to
`http://tt-caddy`, the render origin passed to `base.Caddyfile`. Renderready's
browser has to fetch the site itself, and inside that container `localhost` is
renderready. Neither compose file pulls a renderready image: the service is
built from the upstream git tag, so the first `up` on a machine builds it, and
that takes a while.

`ENVIRONMENT` names the stack: `local`, `staging` or `production`.
`bundle.ps1` takes the same names and gives each build its Caddyfile, and the
server reads it for what differs between stacks, in
`Server/Infrastructure/Environment.purs`. The local stack serves plain HTTP.
The session cookie drops `Secure` in `local`, and browsers treat
`http://localhost` as a secure context, so nothing on the site needs HTTPS
locally.

`stacks/local.env` is committed. Every value in it is throwaway: Postgres is
reachable only from inside the compose network, and everything else the server
calls is a stand-in. The real keys live in each server's `.env` and are not in
the repo.

### The local database

Postgres keeps its cluster in `../postgres-docker`, a host directory beside the
repo, so it survives a `down`. The site's database is `team_tavern_local`,
`PGDATABASE` in `stacks/local.env`. The cluster's other databases belong to the
scripts that make and read them, and nothing in the stack touches them:
`team_tavern` holds the production dump, which
`.claude/skills/game-seed/scripts/count-terms.sh` reads, and `redesign_import`
is what `redesign/import/import.sh` builds. `POSTGRES_USER` in the same file is
the cluster's superuser, which the first boot of an empty directory creates.

`stacks/test-seed/seed.sh`, run inside `tt-postgres`, builds the site's
database. `.\up.ps1` runs it, and it leaves a database that is already there
alone. `test-playwright/stack.setup.ts` runs it with `--fresh` on every test
run, so `npm test` throws away whatever local development left there. It
builds under another name and renames the result once complete, so a seed that
fails leaves the database as it was. The compose file mounts
`src/TeamTavern/Database/` and `stacks/test-seed/` from the repo, so a seed
change needs no rebuild.

The seed applies `TablesCurrent.sql`, then `Seed/Regions.sql`,
`Seed/Countries.sql` and `Seed/Games/`, then `stacks/test-seed/players.sql`.
That last one gives every
seeded game one account with a player post, so the feed has a row to assert
on; the nickname is the handle title-cased with its hyphens dropped and
`Tester` after it, so `apex-legends` gets `ApexLegendsTester`, the email is
`apex-legends@example.com`, and the password is
`tester-password`. Valorant also gets `GroupTester` (`group@example.com`) with a
group post and a community post, `ExpiredTester` (`expired@example.com`) with a
player post past its 30 days, and `NewTester` (`new@example.com`) with no post, and Counter-Strike 2 gets
`LeaderlessTester` (`leaderless@example.com`) with a group post that wants an
in-game leader. `OwnerTester` (`owner@example.com`) has a post in each state
for the home page: an active group in Dota 2, an expired player post in Heroes
of the Storm and one in its last week in Valheim, whose unread expiry
notification gives the bell's list an expiry row. Team Fortress 2's tester
would rather be added off-site, and `CommunityTester` (`community@example.com`)
runs a community there joined through its website, so every contact preference
has a post. `RenewTester` (`renew@example.com`) has expired player posts in
Rainbow Six Siege and Overwatch. `MailTester` (`mail@example.com`) has an active
player post in Counter-Strike 2 and an expired one in Overwatch, and
`QuietTester` (`quiet@example.com`) a post in Counter-Strike 2, one in Team
Fortress 2 in its last week, and message and renewal emails switched off, for
the email spec. For the worker's email, `FitsTester` (`fits@example.com`) has an
expired Apex Legends post that fits ApexLegendsTester's once renewed, and
`ExpiringTester` (`expiring@example.com`) a player post and the community Night
Shift in Team Fortress 2, both in their last week. `Ads1Tester` to
`Ads5Tester` (`ads1@example.com` to `ads5@example.com`) have a player post
there each, so that feed's ten posts reach the ads after its fifth and tenth
cards. All share the password, and all are confirmed. `Seed/Games/` carries every production game, so every
game handle the site serves has a page with content. A cold boot answers on the
API within a few seconds.

### The stand-ins

The local stack has no Discord. Signing in with Discord is OAuth's
authorization code flow: Discord sends the browser back to the sign-in page
with a code, and the server swaps it at Discord's token endpoint, with the
app's `DISCORD_CLIENT_SECRET`, for a token it asks Discord's user endpoint
about. Discord swaps a code only for the app it gave it to, so what another
site with a Discord sign-in got signs nobody in here, and only once, so the
ticket a player new to the site registers with lives in `sign_in_ticket`, with
the address Discord gave and the account's tag. The local stack's `tt-discord`
service runs `dist/local/discord-stub/main.js`, and `DISCORD_API_URL` in
`stacks/local.env` points the server at it. The stub takes the code for the
user itself, the JSON of that user with the app and redirect URI it was given
for, and swaps each once, for that app and URI and the secret the server has,
as Discord does, so a spec can sign up and sign in with Discord as anyone,
verified email or not. The browser half of the flow never reaches Discord
either: a spec answers the pages' redirect to Discord's authorize URL itself,
sending the browser straight back with such a code and the `state` the page
sent, and checks the scope and redirect URI the page asked for
(`test-playwright/discord.ts`). The client ID is public and lives in
`Shared/Discord.purs`, which the pages and the server both read.

The local stack has no SES either. Its `tt-mail` service runs
`dist/local/mail-stub/main.js`, and `AWS_ENDPOINT_URL_SESV2` in
`stacks/local.env` points the server's SES client at it, so the server sends as
production does. The stub keeps every email and shows an address's mail at
`http://localhost:8020/mail?to=<address>`, which `local.Caddyfile` routes on
the site's origin, newest first, each email in a frame. A spec reads its
player's email there and clicks the links in it, which are relative outside
staging and production and so open the local site.

The local stack has no Steam either. A Steam contact is kept as the SteamID64,
which every Steam tracker takes and the profile's link is built from, so the
server turns a profile's link into one and asks the Steam Web API's
ResolveVanityURL for the ID behind a custom `/id/<name>` address. The local
stack's `tt-steam` service runs `dist/local/steam-stub/main.js`, and
`STEAM_API_URL` in `stacks/local.env` points the server at it. The stub knows
one custom address, `gabelogannewell`, fails on `steam-is-down` as Steam does
when it's down, and no profile has any other name.

Signing in with Steam is OpenID 2.0: Steam sends the browser back to the
sign-in page with a signed answer, and the server asks Steam's OpenID provider
whether it signed it, which Steam answers once per sign-in. The server takes an
answer only within five minutes of its nonce's time, and only once, by the
nonces it keeps in `steam_nonce`. `STEAM_OPENID_URL`
in `stacks/local.env` points that check at the same `tt-steam` stub, which passes any
answer once, and its GetPlayerSummaries gives the profile name the nickname
prompt offers. As with Discord, a spec plays Steam's sign-in page itself
(`test-playwright/steam.ts`). Steam gives no address, so a player registering
with it types one in, and the ticket it is registered with lives in
`sign_in_ticket` for the hour between Steam's answer and the nickname.

The local stack has no Google either. Signing in with Google is OAuth's
authorization code flow: Google sends the browser back to the sign-in page with
a code, and the server swaps it at Google's token endpoint, with the OAuth
client's `GOOGLE_CLIENT_SECRET`, for an ID token that names the account, its
address and its name. Google swaps a code once, so the ticket a player new to
the site registers with lives in `sign_in_ticket`, as Discord's and Steam's
do, with the address Google gave. The local stack's `tt-google` service
runs `dist/local/google-stub/main.js`, and `GOOGLE_TOKEN_URL` in
`stacks/local.env` points the server at it. The stub takes the code for the account itself, the JSON of
the claims its ID token carries and the redirect URI it was given for, and
swaps each once, for that URI and the client and secret the server has, as
Google does. As with Discord, a spec
plays Google's sign-in page itself (`test-playwright/google.ts`). The client ID
is public and lives in `Shared/Google.purs`, which the pages and the server
both read.

Every Discord button sends the browser back to `/signin`, the one redirect URI
registered on the Discord app for each origin, and what the player was doing
rides along in session storage. The sign-in page signs in a player Discord
knows, and asks one it doesn't for a nickname, which finishes registering them.
A trip from the account page's Continue with Discord signs nobody in: the
sign-in page hands its code back to the account page, which moves the account
from its password to that Discord. Steam's and Google's buttons go the same
way, though Steam takes any return address, while Google, like Discord, takes
only the `/signin` registered on its OAuth client for each origin. Discord and
Google both come back with a `code` and the `state`, so the trip that came back
is the one whose state it is. An account signs in with one of a password, a
Discord account, a Steam account or a Google account, and the account page
moves it between them.

What no test reaches is the real services: the redirect URIs registered on the
Discord app and on the Google OAuth client, Discord's token and user endpoints,
Steam's OpenID provider and Google's token endpoint. Before a deploy that
touches sign-in, check them by hand against the local stack pointed at them. In
`dist/local/.env`, delete `DISCORD_API_URL`, `STEAM_API_URL`,
`STEAM_OPENID_URL` and `GOOGLE_TOKEN_URL`, put the Discord app's and the Google
client's real secrets in place of the placeholders, and `.\up.ps1`. The next
`.\bundle.ps1 -environment local` puts the stand-ins back, and the secrets
never reach the repo. `http://localhost:8020/signin` has to be a registered
redirect URI on both the Discord app and the Google client.

1. With a real Discord account, at <http://localhost:8020/signup>, Continue
   with Discord. The sign-in page asks for a nickname, prefilled with the
   Discord username, and Continue lands on the home page signed in.
2. Sign out, Continue with Discord at <http://localhost:8020/signin>, and land
   signed in without being asked for a nickname.
3. The same twice with a real Steam account: signing up asks for a nickname
   and an email. The nickname comes up empty, since the placeholder Steam key
   gets no profile name, and `docker logs tt-node` says so.
4. The same twice with a real Google account: signing up asks for a nickname,
   prefilled from the Google name.
5. `docker logs tt-node` shows no other errors for any of them.

### A server

A server holds no checkout. Everything lives under `~/team-tavern`:

| Path                              | Contents |
| --------------------------------- | -------- |
| `.env`                            | the server's own configuration, which no build carries |
| `prod/docker-postgres/postgresql` | Postgres data |
| `prod/docker-postgres/backups`    | database backups |
| `prod/docker-caddy/`              | Caddy's `data` and `config` dirs, its certificates among them |
| `releases/<id>/`                  | one unpacked `dist/<environment>` per deploy, `<date>-<time>-<short sha>` |
| `releases/current`                | a link to the release that is up |
| `backup.log`                      | what each night's backup wrote |
| `logs/<name>/`                    | each container's log, saved by a deploy: `before-<id>` before it recreates the containers, `failed-<id>` when the new release fails |

The `.env` sets every variable `stacks/server.docker-compose.yml` requires,
`${NAME:?}`: the database's name and credentials, the real AWS key pair, Steam
Web API key, Discord client secret and Google client secret, `ADMIN_EMAIL`, and
`ENVIRONMENT=production` or `staging`. Each release links its own `.env` to it,
since compose reads the file from the release's directory. The first line of a
release's `REVISION` names the commit it was built from, and the lines after it
the commit of each sibling checkout `spago.yaml` builds in.

`.\deploy.ps1 -server user@host [-environment staging] [-schemaApplied]`
deploys from this machine, production unless it says staging. There is no CI.
It runs these steps in order and stops at the first that fails:

1. Refuses uncommitted changes in this repo or in any sibling checkout
   `spago.yaml` builds in, because the release is stamped with their commits.
2. Checks the server over ssh. `prod/docker-postgres/postgresql` has to exist,
   because without it Postgres would start on an empty database. The `.env`
   has to set every variable the compose file requires and name the
   environment being deployed. No `tt-*` container may belong to a compose
   project other than `teamtavern`, whose names and ports would block the new
   stack. It also reads the revision that is up.
3. Stops if `TablesCurrent.sql` changed since that revision, unless
   `-schemaApplied` is passed: a migration is applied on the server by hand
   before the deploy that needs it. `-schemaApplied` also goes ahead when the
   revision that is up can't be compared, because it isn't in this checkout.
4. Builds with `bundle.ps1 -environment <environment>` and checks that the
   result holds exactly a server's files, `.env` not among them.
5. Packs it with its `REVISION` into a tarball, uploads it with `scp` and
   unpacks it into a fresh release directory, so files dropped from the build
   are gone from the server too. It links the release's `.env` and copies in
   the script and stylesheet the release that is up names, so a page that
   loaded the old index just before the switch still gets them.
6. Saves every container's log to `logs/before-<id>`, since recreating a
   container deletes its log, and stops there if it can't. Then runs
   `docker compose -f <id>/docker-compose.yml up -d --remove-orphans --force-recreate`.
   The files are bind-mounted, so the containers are recreated to pick them
   up. Compose is given the release's real path rather than `current`, because
   it resolves the `../../prod` mounts against that path.
7. Points `current` at the new release.
8. Waits up to two minutes, since the node container installs its packages on
   every start, for `GET /` and `GET /api/games` to answer 200 through Caddy.
   Then it lets the stack run for 15 seconds and requires every container to
   be running with no restarts. Once the containers are recreated, every
   failure saves their logs to `logs/failed-<id>` and prints the command that
   brings back the release that was up.
9. Prunes the old releases, keeping the newest five and the one that was up
   before. This runs only after a healthy deploy, so a failed one never
   deletes the release it says to roll back to.

To roll back, bring up an earlier release. That recreates the containers and
deletes their logs, so save what explains the failure first, with
`docker logs --timestamps` on each container:

```bash
ssh user@host "cd team-tavern/releases && docker compose -f <id>/docker-compose.yml up -d --remove-orphans --force-recreate && ln -sfn <id> current"
```

The nightly backup is `cron.txt`, run from the crontab of the user that owns
`~/team-tavern`. No release carries it, so a change to it is made in each
server's crontab by hand. The release's `backup-database.sh` mails a gzipped dump
through SES, signing the request with curl's `--aws-sigv4`. It mails one only
once `pg_dump` has finished it, and otherwise mails "Database backup failed"
with the error. Its output goes to `~/team-tavern/backup.log`, which also
holds why a night came without either email. `AWS_ENDPOINT_URL_SESV2` points
it elsewhere than SES, as it does the server.

Email goes out through SES in `eu-central-1`, where `teamtavern.net` is
verified by the Easy DKIM records in its Namecheap DNS. The key pair is the IAM
user `teamtavern-ses`'s, whose one policy lets it send only as
`admin@teamtavern.net`, which every email the server sends is from, and
`backup@teamtavern.net`, which the backup is from. SES keeps its
account-level suppression list on for bounces and complaints, and Virtual
Deliverability Manager shows their rates.

### Expected noise

None of it is a bug to fix:

- **`npm warn install-scripts ... bcrypt`** on node startup: npm skips the
  unapproved install script, and bcrypt does not need it because it ships
  Node-API prebuilds that `node-gyp-build` picks at require time.
- **`$'\r': command not found`**, or a container that cannot reach
  `tt-postgres`: a file has CRLF endings. See the line-ending rule under Code
  style.
- **`NativeCommandError`** around esbuild's or npm's progress lines when a
  `.ps1` script's output is redirected with `2>&1`: Windows PowerShell wraps
  each line a native tool writes to stderr in an error record. The scripts
  check exit codes, not stderr.

### Debugging on the local stack

- **A race or an exhausted pool** is reproduced by holding the row `for
  update` in psql (`docker exec -it tt-postgres psql`) while curl requests
  queue behind it. `pg_terminate_backend` on a waiting backend drops its
  transaction midway. Pass a bcrypt hash to psql through a quoted heredoc on
  stdin, never inside `sh -c "..."`, which expands its `$`.
- **Query timing.** The cluster's `team_tavern` is a production copy in the
  current schema, short only the newest columns, so it times `Feed.sql` and
  `Fits.sql` with `prepare` and `execute` on real volumes.
- **Production facts** come from the nightly backup the user hands over:
  restore it into a scratch database in `tt-postgres`, compare, drop it.
  Ask the user rather than reading production over ssh.
- **Schema dumps.** pg_dump 18 writes random `\restrict` lines, so filter them
  out before diffing two `pg_dump --schema-only` outputs.
- **Configuration.** To unset a variable in `dist/local/.env`, comment its
  line out: `env_file` passes a blank one as an empty string. A container
  that keeps restarting gives its exit codes in
  `docker events --filter event=die`.
- **Limits per client** are off locally. Check one by hand by setting
  `RATE_LIMIT_CLIENTS=on` in `dist/local/.env`, `.\up.ps1`, curling through
  localhost:8020, then setting it back to `off` and `.\up.ps1` again. Limiter
  counts live in node's memory for a whole `npm test` run.
- **A Google code for curl** is the JSON of its claims with `redirect_uri`
  `http://localhost:8020/signin`, sent through Caddy so the origin matches.
  Sent straight to node it is `googleRefused`.
- **Caddy.** `caddy adapt` in a `caddy:2.11.4` container shows the order of a
  Caddyfile's handles. A server's Caddyfile is checked in a throwaway caddy
  container with `local_certs`, curled with `--resolve`.
- **Specs.** A page fulfilled by `page.route` counts as public to Chrome's
  Local Network Access, which blocks it from reaching localhost unless the
  context grants `local-network-access`. A `|` in `npm test -- -g` goes
  through cmd.exe, so name whole spec files instead. The full suite outlasts a
  ten-minute command limit, so run it there as two halves of spec files.
- **Shared working tree.** Several sessions may work in one checkout, and two
  `npm test` runs restart the one stack under each other, so check that no
  other `playwright test` is running first. Commit only your own hunks: write
  a patch and `git apply --cached` it.

## Dependencies

`spago.yaml` pins the package set (`registry: 77.10.0`) and three extra
packages, each resolved from a sibling checkout next to the repo:

| Package          | Checkout                        | Branch                            |
| ---------------- | ------------------------------- | --------------------------------- |
| `bklaric`        | `../purescript-bklaric`         | `main`                            |
| `untagged-union` | `../purescript-untagged-union`  | `recursive-castable`              |
| `yoga-json`      | `../purescript-yoga-json`       | `write-undefined-variant-payload` |

The last two are forks that `bklaric` builds against. A path package's own
workspace does not carry over, so team-tavern names them itself. The build
compiles whatever branch each checkout has out, so a checkout on another
branch builds against different code.

`bklaric` supplies `Async`, `AsyncV`, `Jarilo`, `Data.Validated`, `Bcrypt`,
`Log` and every `JavaScript.*` FFI module (`JavaScript.Npm.Pg`,
`JavaScript.Web.Fetch`, `JavaScript.Node.*`, ...). A missing or stale sibling
checkout is the first thing to suspect when an import from those namespaces
fails. Its own `src/CLAUDE.md` governs changes made there.

The npm side is three runtime packages (`bcrypt`, `pg`, `@aws-sdk/client-sesv2`) that
the server bundle leaves external, plus the build toolchain in devDependencies.

## How a request flows

1. **Route** in `Routes/<Area>/<Name>.purs`: a Jarilo type such as
   `PostJson_ (Literal "players") RequestContent ==> (NoContent ! BadRequestJson BadContent ! ...)`,
   together with the request, success and error payload types. Error payloads
   are `Variant`s. `Routes/All.purs` joins every route into `AllRoutes`, keyed
   by name. `Routes/Shared/` holds payload types reused across routes.
2. **Server handler** in `Server/<Area>/<Name>.purs`, wired by name in the
   record `Server/Main.purs` passes to `serve (Proxy :: _ AllRoutes)`. Adding a
   route means adding it to `AllRoutes` and to that record; the compiler
   rejects a mismatch.
3. **Client call** through `Client/Shared/Fetch.purs` (`fetchBody`,
   `fetchPath`, ...), which takes the route type as a proxy, prefixes `/api`
   and sends cookies. The response comes back as the same `Variant` the route
   declares, so pages `match` / `onMatch` on it.

In the running stack Caddy proxies `/api/*` to the node container, refusing a
body past 64 KB with a 413 since the server reads a body whole, sends bot
user agents to renderready, and serves everything else from the build's `client/` with
an `index.html` fallback for SPA paths. `/sitemap.xml` goes to node as it is,
outside `/api`: the one route that answers with something other than JSON, an
`OkText` whose absolute addresses are built from the origin the request came
in on. Caddy answers `/robots.txt` itself, naming that origin's sitemap, and
redirects the old site's feed paths to the new ones by `legacy.game_map`.
Staging's robots.txt disallows everything instead, and every response there
says `X-Robots-Tag: noindex, nofollow`, so staging stays out of search.

## Server conventions

- A handler runs in `Async (TerrorVar responses)` and is wrapped in
  `sendResponse "<heading>"`, which turns the error into the HTTP response
  variant and logs its lines only when it is `internal`. Every other status is
  an answer the client handles, so a signed-out visitor or a taken nickname
  leaves nothing in the log. `CheckSignedIn.purs` looks the session up by the
  token in the one cookie, `HttpOnly` and `SameSite=Lax`, for a route anyone
  may ask, taking a refused token for none but passing a failed lookup on as
  `internal`; `EnsureSignedIn.purs` answers `notAuthorized` without one.
- Errors are `Terror error (Array String)` from
  `Server/Infrastructure/Error.purs`: the typed error the client sees plus
  free-text lines, which the log gets for an internal error. Validation
  accumulates with `Validated` and `NonEmptyArray` of `Variant`s; see the
  `Terror*` aliases in that module.
- A handler with several steps gets a sibling folder of the same name
  (`Server/Player/Register/AddPlayer.purs`, `.../ValidateRegistration.purs`),
  one step per module. `Server/<Area>/Domain/` holds validated value types
  (`Nickname`, `Password`, `Hash`); `Server/<Area>/Infrastructure/` holds
  helpers shared across that area's handlers.
- SQL is written inline as `Query """ ... """` with positional `$n` parameters
  supplied through `:` and `:|`, and rows are decoded with Yoga.JSON `read`. The
  feed query and the fit query that notifications come from are too big to
  inline: `Server/Feed/Feed.sql` and `Fits.sql` are files of their own, which
  `Feed.js` and `Fits.js` import as text from their place in `src/` and
  `bundle.ps1` bundles with esbuild's text loader. `Fits.sql` is `Feed.sql`
  turned round, so a change to how two posts compare is made in both, and
  `redesign/feed/check-fits.mjs` checks that they agree. node-pg sends parameters
  untyped, so a query Postgres can't type from their first use casts them there.
  Postgres errors are mapped to typed errors by constraint name
  (`player_lower_nickname_key` and friends), so a new unique constraint needs a
  matching branch where it can fire.
- A guide is a Markdown file in `Server/Guide/`, imported as text by `Guides.js`
  the way `Feed.sql` is, and an entry in `Guides.purs` with its slug, titles
  and dates. The server turns each into HTML once as it starts, and
  `Client/Pages/Guide.purs` fetches that and sets it as the page's HTML, so
  the client bundle carries no guide text. That HTML is trusted because it is
  the repo's own; nothing a player writes goes through it. A time of day in a
  guide is written in UTC as `<time>22:00</time>`, and the page shows it in
  the reader's zone; an element whose text names the zone carries the words
  it becomes, as `<span data-local="your time">UTC</span>`, with `{zone}` for
  the zone's name. Crawlers and a browser that
  reports UTC get the UTC text. The slug is the
  guide's URL for good. `updated` orders the guides and dates them in the
  sitemap, so it changes when a fact in the guide does, not for a typo.
- Configuration is environment variables read once in `Server/Main.purs`
  (`PG*`, `AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY`, `ENVIRONMENT`, and
  `ADMIN_EMAIL`, where reports of players are mailed), which the server's
  compose file hands the node container from the server's `.env`, and the
  local one from `stacks/local.env` whole.
  `ENVIRONMENT` decides the cookie's `Secure` and the origin of the links in an
  email. `DISCORD_CLIENT_SECRET` is required, and `DISCORD_API_URL` is optional
  and defaults to Discord's own API; only `stacks/local.env` sets it.
  `STEAM_API_KEY` is required, and `STEAM_API_URL`
  is optional and defaults to Steam's own Web API; only `stacks/local.env` sets
  it, and `STEAM_OPENID_URL`, which defaults to Steam's OpenID provider.
  `GOOGLE_CLIENT_SECRET` is required, and `GOOGLE_TOKEN_URL` is optional and
  defaults to Google's own token endpoint; only `stacks/local.env` sets it.
  `AWS_ENDPOINT_URL_SESV2` is optional too, and the SES client reads it
  itself: without it, the local stack only logs its email; with it, the server
  sends there. Only `stacks/local.env` sets it. `WORKER_PERIOD` is optional as
  well: the seconds between the worker's runs, an hour unless
  `stacks/local.env`'s 2. `RATE_LIMIT_CLIENTS=off`, which only
  `stacks/local.env` sets, turns off the limits kept per client address.
- Abuse is held back by limits kept in memory by
  `Server/Infrastructure/RateLimit.purs`, so a restart starts them afresh.
  A limit is kept by a key, such as the client's address, which Caddy puts
  in `X-Forwarded-For` in place of any the client sent, or for the site as a
  whole. A route refuses with `ensureAdmitted`, which answers 429 with the
  seconds to wait in `Retry-After` and in the body, a `Wait` from
  `Routes/Shared/Wait.purs`, so the page can say when to try again. A route
  whose page has more to say builds its own body with `ensureAdmissionWith`,
  as starting a conversation says whether confirming the email would help. A
  refusal is an answer the client handles, so it isn't logged; each
  limiter logs once a minute how many it refused. Every spec comes from one
  address, so the local stack keeps no limits per client address, and those
  are checked by hand.
- `Server/Worker.purs` runs in the node process on that period. Each run gives
  the posts that have entered their last week their expiry notification,
  sends every owner one email of the fits and expiries not emailed yet,
  grouped by their post, and deletes the sessions that can no longer sign
  anyone in. A notification is pending its email until a run sends it; one
  its owner takes no email for is let go at once, and one whose email keeps
  failing after a day.
- An email is an `Email` of blocks from `Server/Infrastructure/Email.purs`,
  which renders its HTML, in the site's palette, and its text from the same
  blocks. Links are paths, which the `Mailer` puts behind production's origin
  and leaves relative on the local stacks.

## Client conventions

- `Client/Main.purs` mounts `Client/Router.purs` on `#spa-teamtavern`. The
  router maps the pathname to a `State` constructor and renders the page for
  it. In-app links keep an `href` for crawlers and intercept the click with
  `navigateWithEvent_` from `Client/Script/Navigate.purs`, which pushes
  history and re-routes without a reload. A new page is a new `State` case
  plus a `render` and path match.
- `Client/Pages/` are routed pages, `Client/Components/` are reusable pieces,
  `Client/Script/` are browser helpers (each `.js` is the FFI for the `.purs`
  beside it), `Client/Snippets/` are tiny HTML helpers such as `HS.class_`.
- Components run in `Async left` and are written with Halogen Hooks. Child
  slot types come from `Client/Shared/Slot.purs` (`Slot___`, `SlotQ__`,
  `Slot_O_`, ...).
- Who is signed in comes from the server: `fetchMe` in `Client/Shared/Me.purs`
  asks `/api/me`, since the session cookie is out of the page's reach. A page
  that needs it asks from a fork, like any other fetch. The header asks on
  every navigation; a page that changes what it counts, by reading a
  conversation or sending a message, calls `announceUnread` from
  `Client/Script/Unread.purs` and the header asks again.
- The server logs only its own failures, so the client reports the ones it
  didn't expect to `/api/client/errors`, which logs each as a `Client error`
  line, at most 10 a minute from one client and 60 in all.
  `Client/Shared/Fetch.purs` reports a response
  the route doesn't declare, and any `badRequest`, `notAuthorized`,
  `forbidden`, `notFound` or `tooManyRequests` the call doesn't name. A call
  that handles one of
  those by name names it there too, as `fetchBody (expecting [ "badRequest" ]
  (Proxy :: _ UpdateEmail))`, or every time it happens lands in the log.
  Errors the site's own script throws and nothing catches are reported too;
  a lost network is not. A report carries paths only, never a query string,
  which holds the nonces of the links in emails.
- A page forks its fetches from `useLifecycleEffect` rather than awaiting them
  there, and what follows a fetch happens in the fork, not in a tick effect
  watching for its result. Hooks runs effects only after a render that the
  first render, or state changed by an action, query or new input, sets off.
  State set by code that an effect started, a fork included, is drawn but runs
  no effect until an action next changes state, so on a page nobody touches a
  tick effect never sees it.
- A list whose order or contents change while the page is open is keyed by a
  stable id, with `Halogen.HTML.Elements.Keyed`. Unkeyed, Halogen reuses the
  elements by position, and a click aimed at one item lands on whichever took
  its place.
- Ads are Venatus units. `Ads.around` in `Client/Components/Ads.purs` places
  a page's units around its content, on home, the feed, a post's page, the
  guides and each guide; `Ads.spot` puts one among the content, after the
  feed's fifth and tenth cards, around home's games and in a guide's text;
  and `Ads.beside` gives the inbox rails alone. Each placement is asked for
  only where Venatus fills it, in a window wider than 1024 px or in one no
  wider, and `Ads.scss` keeps room by the same widths. Every unit goes
  through the `self.__VM` queue, which `Ads.js` creates when no ad script
  has, since the prerender shell loads none.
- A partner's event or offer is a featured card at the top of one game's
  feed, above the posts, labelled and with its link `rel="sponsored"`. Each
  card is written as Halogen HTML in `Client/Components/Featured.purs` with
  its game and its UTC start and end, so a new card takes a deploy, and each
  shows only between the two, by the browser's clock. Its images
  are in `Client/Static/Images/Featured/`. `feed.spec.ts` sets the browser's
  clock to check a card, and a card that has ended is deleted with its test.
- A list that refetches while the page is open carries `aria-busy`, true from
  a request until the latest one answers, and specs wait for it to settle
  before acting on the list, as `feed.spec.ts` does.
- Every overlay goes through `useOverlay` and `Client/Script/Overlay.js`,
  which holds the page behind a modal one, keeps Tab inside it, and puts the
  focus on the overlay's `[data-autofocus]`, else the first thing in its body,
  once it has one. A region marked `data-overlay-live`, such as the toasts,
  stays live and in reach under a modal. A menu is a disclosure: a group of
  links and buttons that Tab goes through, never `role=menu`, which promises
  arrow keys. Its button carries `aria-expanded` and `aria-controls` with the
  overlay's `overlayId`.
- A control that goes away or would be disabled while it has the focus hands
  the focus on or keeps it: a button waiting on what it started is
  `aria-disabled`, its handler turning a second press away, and a control
  that disappears moves the focus to what took its place. A page's
  confirmation is `pageConfirm`, which Escape cancels. A field's error is tied
  to its control by `Client/Script/Invalid.js`. The router's `main#content`
  takes the focus on every link to another page, and the header's skip link
  leads to it. `accessibility.spec.ts` runs axe over every page kind and
  overlay and checks the keyboard.
- Styles are Sass over plain CSS. `Client/Style/tokens.css` holds the design
  tokens as custom properties, as the prototype in `redesign/prototype/` has
  them, and `base.css` the element defaults. Each section of the prototype's
  `components.css` is a `.scss` beside the `.purs` of the component or page it
  styles. Every stylesheet is registered with
  a `@use` line in `Client/Style/Main.scss`; one not listed there is not in the
  bundle. Classes are plain kebab-case strings, named as the prototype names
  them, applied with `HS.class_`.
- `Client/Static/` (the two index files, the favicon and `logo-512.png`, the
  Inter fonts with their `inter.css`, the game covers, the featured cards'
  images and ads.txt) is
  copied as it is by `bundle.ps1`, the covers through `build-covers.mjs`;
  adding a file or directory there means adding it to that script's list.

## Database

`Database/` is plain SQL. `TablesCurrent.sql` is the schema, and it is what the
local stack's seed builds from. `TablesBase.sql` is the schema production had
before the scripts in `Migrations/`, so
`TablesBase.sql` with those scripts applied in date order gives
`TablesCurrent.sql`. `Seed/` holds the region and country rows and one file per
game, each carrying that game's contacts, fields, field options and trackers.
Only the local stack's seed runs them.

A schema change is a dated script in `Migrations/`, one transaction, and the
same edit to `TablesCurrent.sql`. The script is applied by hand to production,
and to staging where it runs, before the deploy that needs it: `deploy.ps1`
holds back a deploy whose `TablesCurrent.sql` changed until `-schemaApplied`
says the script has run. Before it
goes out, apply `TablesBase.sql` and the scripts to one scratch database and
`TablesCurrent.sql` to another, and `pg_dump --schema-only` both: the dumps
must not differ. A data fix SQL alone can't make, such as one that asks Steam,
is a dated `.js` beside them that runs in the `tt-node` container, as its
header says, and goes the same way once it has run everywhere. Once a script has run everywhere, `TablesBase.sql` is replaced
with `TablesCurrent.sql` and the script is deleted. A migration kept past that
point rots: it may address rows by ids only production has, so nothing can
replay it and nothing catches it going stale.

`Seed/Games/` is the production game catalogue, so it is checked against the
production data in the local cluster's `team_tavern` rather than written
freehand.

A game is its seed file plus one cover, a 600x900 WebP at
`Client/Static/Images/Games/<handle>.webp`, served as `/images/games/<handle>.webp`.
The cover is the only per-game asset: every cover grid shows it, and nothing
shows a game icon. `build-covers.mjs`, run by `bundle.ps1`, fails the
build on a cover of another size and makes the 400x600 copy under
`/images/games/400/` that the site's covers load; `Client/Snippets/Cover.purs`
names both, and only shared links and wide phones take the original. Every
seeded game must have one; nothing generates a stand-in, and `games.spec.ts`
fails on a home page tile whose cover does not load. Steam's
`library_600x900_2x.jpg` is that shape for games on Steam; SteamGridDB carries
the same shape for the rest.

`Shared/Timezones.purs`, the zones a player picks from, is generated by
`redesign/timezones/generate.mjs` from tzdb's `zone.tab`, with CLDR's English
city names and the country names of `Seed/Countries.sql`; it fails on a country
it can't name and on a zone the Postgres image in the compose files doesn't
know. The picker names a zone by its country, and by country and city where the
country has several. Browsers name zones as CLDR does, by old names such as
`Africa/Asmera` that Postgres doesn't know, so the module also carries CLDR's
other names for each place: `listedTimezone` gives the list's name for any of
them, which the forms start from and leave empty where the list has none, and
`postgresTimezone` also passes the names outside the list that Postgres knows
(`UTC`, `Etc/GMT-3`), for the feed, which drops any other rather than fail. A
zone the list drops that the old site offered needs a row in
`redesign/import/mapping.sql`'s `timezone_map`, or the import carries it in as
a name the picker doesn't offer.

A game's handle is its common title, without a publisher prefix, lowercased,
apostrophes dropped and every other run of non-alphanumerics a single hyphen:
`counter-strike-2`, `heroes-of-the-storm`. It is the game's URL,
`/games/<handle>`, so it outlives a rebrand; a handle that has to change anyway
takes its cover with it and leaves a redirect from the old one.

## Code style

- PureScript: 4-space indentation, `∀` for `forall`, explicit alphabetised
  import lists, and left-to-right pipelines with `#`, `<#>` and `>>=` rather
  than nested application. No formatter is configured; keep the style of the
  surrounding file.
- JavaScript FFI: one `.js` per `.purs`, `export const` arrow chains, curried
  and thunked for effects, as in `Client/Script/`.
- Every text file is LF, normalized on the way in by `.gitattributes`; a stray
  CR breaks bash and docker compose.
- Commit subjects are imperative and capitalised, without a trailing period;
  the body says why.

## Writing comments and docs in this repo

- **Present tense only.** Comments and docs describe what the code does now. No
  "this previously imported X", no "changed when we upgraded to Y", no "added in
  May 2026", no "used to be a workaround for Z". Version numbers, dates, and the
  reason a line changed belong in the git log, not in the source.
- **Explain the non-obvious present, not the past.** A comment earns its place by
  saying something the code cannot: an invariant, a constraint imposed from
  outside, a reason the obvious approach does not work here. If the sentence only
  makes sense to someone who remembers the previous version, delete it.
- **Don't leave a comment where a name will do.** Prefer renaming the binding or
  extracting the expression over narrating it.
- **Don't document degraded behavior.** If a line only makes sense in conjunction
  with a bug or an upstream layer misbehaving, it is describing a regression to
  fix, not a contract to publish.
- **No changelog sections.** Nothing in this repo needs a "Recent changes" or
  "Migration notes" heading. `git log` is the changelog.
