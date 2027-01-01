# rstmanager

----------------

Generated from [Scala.js + Laminar giter8 template](https://github.com/raquo/scalajs.g8)

name = rstmanager
package = io.gitbub.nicolasfara.rstmanager
dev_server_port = 3333
include_laminar = Y
include_CSS = Y


## Usage

**One-time setup**

`npm install` – install JS dependencies

To run:

**In one terminal session:**

`sbt ~fastLinkJS` – to start incremental Scala.js compilation & linking. Keep it running.

You can also start `sbt`, and then run `~fastLinkJS` inside.

To quit incremental compilation, press `enter`. To then quit sbt, type `exit` and press `enter`.

**In another session:**

`npm run dev` – start [Vite](https://vite.dev/config/) dev server. Keep it running.

To quit vite dev server, press `q` and then press `enter`.

**In the browser:**

Navigate to http://localhost:3333

Open the browser's dev console – this is where logs and exceptions will go.

## Deploy

To deploy the full stack on [Railway](https://railway.com) (managed Postgres +
three services behind a single public frontend domain), see
[`docs/DEPLOY-railway.md`](docs/DEPLOY-railway.md).

### Pre-deploy journal check

Before deploying a release, check that it can read back everything production has stored: every journal row is decoded and replayed into
its aggregate, and every pending outbox row is decoded. The check only reads, and takes the same `RSTMANAGER_DB_*` variables as the
service. Run it from the release about to be deployed, against production or a restored copy of it:

```bash
RSTMANAGER_DB_HOST=… RSTMANAGER_DB_NAME=… RSTMANAGER_DB_USER=… RSTMANAGER_DB_PASSWORD=… \
  sbt "service/runMain io.github.nicolasfara.rstmanager.service.journalcheck.JournalCheck"
# or, from the built image:
docker run --rm -e RSTMANAGER_DB_HOST=… [-e …] --entrypoint java <service image> \
  -cp /app/rstmanager-service.jar io.github.nicolasfara.rstmanager.service.journalcheck.JournalCheck
```

It prints one line per table and the rows it cannot read, and exits with status 1 if there are any (sbt itself does not forward the
status: use the image or `java` for scripts).

### Evolving persisted events

Journal rows are stored as `{"version": N, "event": {"<Case>": {...}}}` and read through one `EventSchema` per journal
(`service/.../codecs/*EventSchema.scala`), which upcasts older versions on every read. Changing the stored shape of an event (renaming a
case or field, changing a unit or format, adding a field that is not optional) means bumping the schema's `currentVersion`, adding the
upcaster from the previous version, and adding golden fixtures under `service/src/test/resources/golden/` (existing fixtures are never
edited): the golden tests fail until then.

## Application with Docker Compose

The full stack can be started with Compose: Postgres, the Scala backend API, and the Scala.js/Vite frontend served by nginx:

```bash
docker compose up --build
```

The app is then available at:

- http://localhost:3333
- http://localhost:3333/api/v1/health
- http://localhost:3333/docs

The backend is still exposed directly for API/debugging:

- http://localhost:8080/api/v1/health
- http://localhost:8080/docs
- http://localhost:8080/docs/docs.yaml

Postgres is exposed on `localhost:5432` by default and uses `rstmanager` as database, user, and password. Override ports or credentials with
environment variables before running Compose, for example:

```bash
RSTMANAGER_FRONTEND_PUBLISHED_PORT=3000 RSTMANAGER_HTTP_PUBLISHED_PORT=8081 RSTMANAGER_DB_PUBLISHED_PORT=5433 docker compose up --build
```

Postgres 18 stores data in a major-version-specific directory inside the `postgres-data` volume. If you previously started this project with
Postgres 17 and Compose reports existing data under `/var/lib/postgresql/data`, reset disposable local data with `docker compose down -v`, or
migrate/restore the old database before starting Postgres 18.

The backend image uses a multi-stage build: the build stage starts from an `sbtscala/scala-sbt` image (JDK 25 + sbt), while the runtime stage
starts from `eclipse-temurin:25-jre` and runs only the assembled service jar. Some dependencies need Java 21+, so the runtime must not be older.

The frontend image also uses a multi-stage build: the build stage starts from `cimg/openjdk:25-node`, which includes JDK, sbt, and Node, and runs
`npm run build`; the runtime stage starts from `nginx:alpine`, serves `dist`, and proxies `/api`, `/docs`, and `/auth` to the backend and Keycloak.

The exact base images are the `ARG` defaults in `Dockerfile.service` and `Dockerfile.frontend`. Override them at build time, e.g.
`docker compose build --build-arg RUNTIME_IMAGE=eclipse-temurin:25-jre-jammy planning-service`.

If a container fails with `UnknownHostException: postgres` (or nginx cannot resolve `planning-service`), it was created on a Compose network that
has since been recreated: run `docker compose up -d --force-recreate` (or `docker compose down` first; the database volume is kept).

To remove the persisted database volume:

```bash
docker compose down -v
```

## Authentication (Keycloak)

Every `/api/v1` endpoint (except `GET /api/v1/health`) requires a Keycloak bearer token. Authorization uses three hierarchical realm roles:

- `viewer` — read-only access (all GETs)
- `operator` — day-to-day operations: order lifecycle, task progress, planning attempts (includes `viewer`)
- `admin` — everything, including registry management (employees, customers, task/manufacturing catalogs) and order deletion (includes `operator`)

Compose starts a Keycloak 26 container that imports the `rstmanager` realm from `keycloak/rstmanager-realm.json` (public client
`rstmanager-frontend`, Authorization Code + PKCE only — no ROPC, no implicit flow). Keycloak is proxied same-origin by nginx under
`http://localhost:3333/auth`, and `KC_HOSTNAME` pins the token issuer to that external URL; the backend fetches the JWKS from the internal
`http://keycloak:8080/auth` address but validates the external issuer string (`RSTMANAGER_KEYCLOAK_ISSUER`). Everything derives from
`RSTMANAGER_PUBLIC_AUTH_URL` (default `http://localhost:3333/auth`) — keep it consistent to avoid blanket 401s.

The production realm export (`keycloak/rstmanager-realm.json`) contains **no users**. Create them in the admin console at http://localhost:3333/auth/admin (bootstrap credentials from
`RSTMANAGER_KC_ADMIN_USER` / `RSTMANAGER_KC_ADMIN_PASSWORD`, default `admin`/`admin` — override them outside local dev) and assign one of the
realm roles above.

The login pages use the `rstmanager` theme in `keycloak/themes/rstmanager/login`. It extends Keycloak's default `keycloak.v2` theme and
only overrides CSS (`resources/css/rstmanager.css`) and the brand message, so it looks like the SPA (Tailwind slate palette, white card,
Italian copy). Compose mounts the theme and the Keycloak image copies it in. `KC_SPI_THEME__DEFAULT=rstmanager` also applies it to realms
imported before the theme existed. To iterate on the CSS without restarting the server, run Keycloak with
`KC_SPI_THEME__CACHE_THEMES=false` and `KC_SPI_THEME__CACHE_TEMPLATES=false`.

Keycloak stores its data in a dedicated `keycloak` database inside the same Postgres instance. On a **fresh** volume the init script in
`docker/postgres-init/` creates it automatically; on an **existing** volume create it manually once:

```bash
docker compose exec postgres psql -U rstmanager -d rstmanager \
  -c "CREATE USER keycloak WITH PASSWORD 'keycloak';" \
  -c "CREATE DATABASE keycloak OWNER keycloak;"
```

For host-mode development (`sbt service/run` + `npm run dev`), start only `postgres` and `keycloak` with Compose: the backend defaults point at
`http://localhost:8081/auth` for JWKS and the vite dev server proxies `/auth` to the same port, so login works identically on
`http://localhost:3333`.

CORS is disabled by default (all browser traffic is same-origin through nginx/vite). To call the API from another origin, set
`RSTMANAGER_CORS_ALLOWED_ORIGINS` (comma-separated) on the backend.

For a local stack with demo users and sample data already in place, see the next section.

## Local environment with sample data

> **Development only.** The dev realm ships well-known passwords and enables the password grant (ROPC) on `rstmanager-frontend`. Never
> deploy `docker-compose.dev.yml` or `keycloak/rstmanager-realm.dev.json`.

`docker-compose.dev.yml` overrides the base Compose file: Keycloak imports `keycloak/rstmanager-realm.dev.json` (the production realm plus
the demo users below and `directAccessGrantsEnabled` on `rstmanager-frontend`), and a one-shot `seed` service (profile `seed`) runs
`scripts/dev-seed.sh` on the Compose network. The override sets the Compose project name to `rstmanager-dev`, so the dev stack has its own
volumes and `down -v` never touches the data of a plain `docker compose up` stack (both publish the same ports: run one at a time).

```bash
docker compose -f docker-compose.yml -f docker-compose.dev.yml down -v            # fresh volumes: the realm is imported only once
docker compose -f docker-compose.yml -f docker-compose.dev.yml up --build -d
docker compose -f docker-compose.yml -f docker-compose.dev.yml --profile seed run --rm seed
```

Then open http://localhost:3333 and log in with one of these users:

| User        | Password        | Realm role |
|-------------|-----------------|------------|
| `admin`     | `admin123!`     | `admin`    |
| `operatore` | `operatore123!` | `operator` |
| `viewer`    | `viewer123!`    | `viewer`   |

The seed logs in as `admin` and creates, through the REST API, 3 customers, 4 employees (full- and part-time), 6 catalog tasks (Taglio,
Cucitura, Saldatura, Montaggio, Rifinitura, Controllo), 2 manufacturing templates with diamond dependencies and 10 orders with 1–3
manufacturings each, task dependencies and some progress. All dates are relative to today: some orders are due in a few days and come out
late, and one order has only a late manufacturing. Finally it computes a planning attempt and prints a summary. It is idempotent: if any
order already exists it does nothing (reset with `down -v`).

Host mode works too: start only `postgres` and `keycloak` with the same override, run the backend and the frontend from sbt/vite, and run
the script from the host. It needs `bash`, `curl`, `jq` and GNU `date` (`nix shell nixpkgs#jq` if `jq` is missing); the defaults target
the published ports, override them with `SEED_API_URL` and `SEED_TOKEN_URL`:

```bash
docker compose -f docker-compose.yml -f docker-compose.dev.yml up -d postgres keycloak
sbt service/run          # backend on http://localhost:8080
sbt ~fastLinkJS          # another terminal
npm run dev              # another terminal: http://localhost:3333
scripts/dev-seed.sh      # SEED_API_URL=http://localhost:8080/api/v1
                         # SEED_TOKEN_URL=http://localhost:8081/auth/realms/rstmanager/protocol/openid-connect/token
```

## IDE config

**Get an IDE or editor that understands Scala and shows you type info, lets you go-to-definition, etc. on day one.** Get into the habit of using those features to understand code and diagnose issues. This will help you understand the code better, be more self-sufficient in diagnosing issues, and overall improve your productivity and learning experience.

If using [IntelliJ](https://www.jetbrains.com/idea/):

- Install the free Scala plugin from the marketplace
- Go to `Preferences` -> `Build, Execution, Deployment` -> `Build tools` -> `sbt`
  - **enable** the **Use separate compiler output paths** setting. This keeps IntelliJ from interfering with sbt tasks like `~compile` and `~fastLinkJS` that you run in an external terminal shell. Without this, you may occasionally see inexplicable errors during incremental compilation.
  - Make sure both **Library sources** and **sbt sources** downloads are **enabled**.

IntelliJ UI, code navigation, and refactoring capabilities are generally very good, but Scala support still has some rough edges. IntelliJ may sometimes misunderstand your Scala code, and show an error or highlight an issue that does not actually exist. If in doubt, double-check that the compiler in your sbt session confirms the error. The compiler is the final authority.

Using [Metals](https://scalameta.org/metals) with editors like [VS Code](https://scalameta.org/metals/docs/editors/vscode/), [Vim](https://scalameta.org/metals/docs/editors/vim), etc. is another popular option. Metals is more faithful to the compiler, but its code navigation and refactoring capabilities are more limited compared to IntelliJ.


## Making changes

`scripts/check.sh` runs the definition of done (lint, format and the tests of the touched modules). The service tests include
`PostgresIntegrationTest`, which starts a throwaway Postgres (`postgres:19`, as in Compose) with Testcontainers: it needs a running Docker, and is
cancelled without one (on CI, where `CI` is set, it fails instead).

If you make any changes to build.sbt or plugins.sbt, run `reload` in the sbt shell to apply the changes.

To add Scala dependencies, add another line to `libraryDependencies` in `build.sbt`.

Make sure to use `%%%` instead of the usual `%%` for dependencies of Scala.js sbt projects. This adds `_sjs1` to the artifact name.

If you change the Scala version, make sure to also quit and re-start the vide dev server.

To install new runtime JS dependency, run `npm i yourDependencyName`.

If you only need the dependency at build time: `npm i --include=dev yourDependencyName`.

Want to add backend, more code examples, etc.? Check out [Laminar full stack demo](https://github.com/raquo/laminar-full-stack-demo).


## Development environment (direnv + Nix flake)

This repository includes a Nix flake and a direnv `.envrc` to provide a reproducible development shell.

Files added:
- `flake.nix` — defines a devShell with OpenJDK 17, sbt, Node.js 22, yarn, and git.
- `.envrc` — loads the flake with `use flake` for direnv.

Supported platform: x86_64-linux (see `flake.nix`).

Requirements on the host:
- direnv (https://direnv.net/)
- nix (with flakes enabled)

Quick setup:

1. Install Nix and direnv following their docs.
2. Enable direnv for your shell (e.g., add `eval "$(direnv hook zsh)"` to your `~/.zshrc`).
3. In the repo root run:

```bash
# Allow direnv to load the flake devShell
direnv allow

# Optional: update or generate flake.lock
nix flake update

# Or enter the dev shell manually
nix develop
```

Verification (success criteria):
- `direnv status` shows this repo's environment as loaded.
- `java -version` prints the OpenJDK provided by the devShell.
- `sbt --version`, `node -v`, and `yarn -v` return versions from the Nix environment.
- `npm run dev` and `sbt ~fastLinkJS` work as described elsewhere in this README.

If you want macOS support or pinned package versions (specific JDK/sbt/node), open an issue or send a PR — I kept the initial flake minimal and focused on x86_64-linux.
