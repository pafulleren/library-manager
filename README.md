# library-manager

A simple ebook library server with minimal setup, meant to work right alongside
your existing local library.

Name is a work in progress, don't mind it. Suggestions are welcome.

## Running

> [!WARNING]
> Authentication hasn't been implemented yet, be careful when binding to 0.0.0.0

### Container

```sh
docker run -d --name library-manager -p 8080:8080 \
  -v library-data:/data \
  -v /path/to/your/books:/library \
  ghcr.io/pafulleren/library-manager:latest
```
> [!NOTE]
> `latest` gets security rebuilds, along with versioned tags, except those with the -rN suffix.

Images are multiarch, which means it can work on your Pi and other ARM machines.

### Binary

Just download the binary from the releases page, should work on any distro.

Yes, I see you, non-gnu linux folks

> [!NOTE]
> Release binaries get replaced with security rebuilds, so checksums will change.

```sh
chmod +x library-manager-linux-amd64
./library-manager-linux-amd64 --host 0.0.0.0 --data-dir ./data --library-dir ~/Books
```

### Configuration

| Flag | Environment variable | Default | |
|---|---|---|---|
| `--host` | `LIBRARY_MANAGER_HOST` | `127.0.0.1` | Address to listen on (`0.0.0.0` in the image) |
| `--port` | `LIBRARY_MANAGER_PORT` | `8080` | Port |
| `--data-dir` | `LIBRARY_MANAGER_DATA_DIR` | `./data` | Database, covers, session secret |
| `--library-dir` | `LIBRARY_MANAGER_LIBRARY_DIR` | `./library` | Your ebook files |

`GET /api/health` returns `{"status":"ok","version":…,"db":"ok"}` (HTTP 503
if the database is unavailable). It works with `HEAD` too.

Curl is not in the image, so it'll have to be checked from outside.

## Development

Everything needed is in the Nix devShell (OCaml, Dune, Gleam, Erlang, Bun,
SQLite):

```sh
nix develop
dune build                 # builds the frontend too, then the server
dune test                  # OCaml tests
(cd frontend && gleam test --target javascript --runtime bun)
dune exec library-manager  # http://localhost:8080
```

| Path | |
|---|---|
| `lib/` | Server library: config, database, migrations, HTTP |
| `server/` | Executable entry point; embeds `frontend/dist` via `ocaml-crunch` |
| `test/` | OCaml tests (alcotest, `Dream.test`) |
| `frontend/` | Lustre single-page app (Gleam → JavaScript), M3E components |
| `scripts/` | Frontend and static release builds |
| `build/builder.Dockerfile` | Alpine image used for static builds |

### Frontend notes

- UI components are [M3E](https://github.com/matraic/m3e) via the
  [`m3e`](https://hex.pm/packages/m3e) Gleam bindings. `@m3e/web` and
  `@m3e/icons` are pinned to the M3E version the bindings were generated
  from; upgrade all three together.
- Components and icons must be imported in `frontend/src/m3e_ffi.mjs`;
  only what's imported is bundled.
- Everything is self-hosted: no CDNs or third-party requests. A strict
  Content-Security-Policy (`script-src 'self'`) is sent with every response.

### Security Note

The CI builds statically link OpenSSL, SQLite, and musl, so there are automated
builds to keep up with security patches.

> [!IMPORTANT]
> Only the latest release tag gets rebuilds

Dependabot keeps the Alpine base of the builder image and the GitHub Actions
up to date.

### Local static build

```sh
nix develop --command scripts/build-frontend.sh      # → frontend/prebuilt/
podman build -t lm-builder -f build/builder.Dockerfile build
podman run --rm -v "$PWD":/src -v lm-opam:/opam \
  -e SOURCE_REV="jj:$(jj log -r @ --no-graph -T 'change_id.short()')" \
  lm-builder scripts/build-static.sh
podman build --platform linux/amd64 -t library-manager .
```

`SOURCE_REV` is recorded in `BUILDINFO`. With jj it has to be passed in,
because in a colocated repo git's `HEAD` is the parent of the working-copy
commit (`@-`), not what you're building.
