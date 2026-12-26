# `maur` Package Maintainer Workflows

This handbook provides copy-pasteable, end-to-end workflows for maintaining Arch Linux packages with `maur` across **Tangled**, **GitHub**, and **AUR (`aurweb`/SSH)** — covering both native `KBUILD.kl` recipes and dual-recipe (`KBUILD.kl` + `PKGBUILD` + `.SRCINFO`) repositories.

> Looking for everyday Arch user usage, `ledger.git` diff review, or `KBUILD.kl` fundamentals? See [PRIMER.md](PRIMER.md) and `man maur`.

---

## Choosing the Right Repository Layout

| Package Archetype | Recipe Files | Upstream Discovery | Remotes |
|---|---|---|---|
| **1. Self-hosted source repo** (you own upstream) | `KBUILD.kl` (in the source repo) | Optional `.nvchecker.toml` or release tags | Tangled `origin` + optional GitHub `github` mirror |
| **2. Foreign-upstream binary (`-bin`)** (AppImage, tarball, prebuilt ELF) | Dual `KBUILD.kl` + `PKGBUILD` + `.SRCINFO` (flat root) | `.nvchecker.toml` (`github` / `tangled` / `git`) | Tangled `origin` + AUR `aur` (`HEAD:master`) |
| **3. Foreign-upstream source (`-src`)** (tarball or `#commit=` pinned) | Dual `KBUILD.kl` + `PKGBUILD` + `.SRCINFO` (flat root) or `KBUILD.kl` | Same `.nvchecker.toml` (`github` / `tangled` / `git`) | Tangled `origin` + AUR `aur` and/or GitHub `github` |
| **4. Migrated existing AUR package** | Existing `PKGBUILD` + `.SRCINFO` + added `KBUILD.kl` + `.nvchecker.toml` | `.nvchecker.toml` (retires custom update scripts) | Tangled `origin` + AUR `aur` |

### Hard `aurweb` Constraints (Whenever Pushing to AUR)

`maur push` enforces these **all-or-nothing** before pushing to *any* remote whenever an `aur` remote is targeted:
- Remote URL uses SSH: `ssh://aur@aur.archlinux.org/<pkgbase>.git` (pushed as `HEAD:master`, never `--tags`).
- Repository root is **strictly flat** (zero subdirectories — do not commit `.github/`, `.tangled/`, `src/`, etc. in AUR-pushed repos).
- Every committed blob is `<= 250 KiB`.
- Root dotfiles are restricted to `.SRCINFO`, `.gitignore`, and `.nvchecker.toml`.
- Both `PKGBUILD` and fresh `.SRCINFO` exist at root, with `.SRCINFO` `pkgbase == <aur-slug>` and zero dual-recipe parity drift against `KBUILD.kl`.

---

## One-Time Maintainer Setup

```sh
# 1. Authenticate with your AT Protocol handle (opens browser OAuth loopback; add --no-browser over SSH):
maur auth login <your-handle>
maur auth status

# 2. Verify AUR SSH access (if publishing to aur.archlinux.org):
ssh -T aur@aur.archlinux.org help

# 3. Optional: GitHub authentication (for `maur init --github` and authenticated code search):
gh auth status
```

Recommended `~/.config/maur/config.kl` additions for maintainers:

```text
meta {
  # Default knot for `maur init` / `maur push --create`
  tangled_knot = "knot1.tangled.sh"

  # Optional: search across all three forges by default
  sources = ["aur", "tangled", "github"]

  # Optional: AI diff triage during `maur review` (install via `maur -S kzhrv.tngl.sh/aur-diff-check`)
  # reviewer = "aur-diff-check --format=json --api-key-file ~/.config/aur-diff-check/openrouter.key --model typesafe/jev-1.14"
}
```

---

## Workflow 1: Self-Hosted Source Package (Tangled Primary + GitHub Mirror)

Use this when **you maintain the upstream source code** and ship a native `KBUILD.kl` right inside the project repository (like `kline`, `maur`, or `aur-diff-check`).

### 1. Author `KBUILD.kl`

Keep online dependency/source fetching in `entry prepare` (or declarative `meta.sources`), compilation in strictly offline `entry build`, offline tests in `entry check`, and staging into `$MAUR_PKGDIR` in `entry package`:

- **First-class `entry package` → synthesized `pack` (recommended):** stage files into `PKGDIR = env.get MAUR_PKGDIR` (reading fetched sources from `SRCDIR = env.get MAUR_SRCDIR default=".kbuild/src"`). `maur` runs `entry package` under `packageSandbox` (`net:none`, `map_root=true`) and automatically synthesizes `entry pack` inside `tidyPackSandbox` — emitting `.PKGINFO` directly from `meta { ... }`, unsetting `LC_ALL` with `LC_CTYPE=C.UTF-8`, generating `.MTREE`, packing root-owned `.pkg.tar.zst`, and writing `.maur-packagelist`. No manual `.PKGINFO` heredoc, `bsdtar`/`zstd`, or `entry packagelist` needed.
- **Single-source-of-truth AUR export (`maur export`):** any `KBUILD.kl` using `entry package` can generate an idiomatic `PKGBUILD` + `.SRCINFO` via `maur export` (and verify freshness via `maur export --check`, enforced automatically by `maur bump` and `maur push`).
- Gate tests that require loopback sockets, nested `unshare(2)`, PTYs, or nested `seccomp_unotify` when `MAUR_STAGE=check`; keep all pure/unit tests running offline.
- Add `/.kbuild/`, `/.home/`, `/.maur.lock`, and `/*.pkg.tar.zst` to `.gitignore`.

### 2. Validate Before Publishing

```sh
kline check --bounded KBUILD.kl
maur inspect .
maur plan . | kline check --bounded -

# Clean-room sandboxed build without touching your personal XDG state:
TMP=$(mktemp -d)
XDG_CONFIG_HOME="$TMP/cfg" XDG_CACHE_HOME="$TMP/cache" XDG_STATE_HOME="$TMP/state" \
  maur build --skip-review .
pacman -Qpi ./*.pkg.tar.zst
bsdtar -tvf ./*.pkg.tar.zst | head -n 40
rm -rf "$TMP" ./*.pkg.tar.zst
```

*(If your toolchain lives outside `/usr`, e.g. `~/.ghcup`, pass `--sandbox-rx=~/.ghcup`.)*

### 3. Publish to Tangled + Optional GitHub Mirror

```sh
# Create the Tangled repository on your knot and wire DID-addressed origin:
maur-tangled repo create --name my-tool --default-branch main --description "Short description"
git remote add origin "https://knot1.tangled.sh/<repo_did>"
maur auth setup-git

# Push initial commit, then create and record the canonical feedback ticket:
maur push
maur feedback setup
git add KBUILD.kl
git commit -m "chore: record canonical Tangled feedback_uri in KBUILD.kl"

# Optional: attach a GitHub mirror (excluded automatically if named `upstream`):
git remote add github "https://github.com/<user>/my-tool.git"

# Verify remote sync state and push both branches and annotated release tags:
git tag -a v0.1.0 -m "v0.1.0"
maur push --status
maur push --tags
```

### 4. Verify Consumer Experience Across Forges

```sh
maur inspect <your-handle>/my-tool
maur inspect gh:<user>/my-tool
maur feedback list <your-handle>/my-tool
maur feedback list gh:<user>/my-tool
maur plan gh:<user>/my-tool | kline check --bounded -
```

---

## Workflow 2: Foreign-Upstream Binary Package (`-bin`, Dual Recipe + AUR + Tangled)

Use this when packaging upstream release binaries (AppImages, prebuilt tarballs, static binaries) for both **Tangled** and **AUR**.

### 1. Scaffold Multi-Forge Flat Repo

```sh
maur init my-app-bin --aur --description "My App (official binary)"
cd my-app-bin
```

This initializes a flat repo with `KBUILD.kl`, `PKGBUILD`, `.SRCINFO`, Tangled `origin` + canonical `feedback_uri` (in both `KBUILD.kl` `meta.feedback_uri` and `PKGBUILD` `xdata`), and `aur` (`ssh://aur@aur.archlinux.org/my-app-bin.git`).

### 2. Add `.nvchecker.toml` (Allowed by `aurweb`)

**GitHub Releases upstream** (multi-target monorepo safe):

```toml
[my-app-bin]
source = "github"
github = "upstream-org/my-app"
use_max_release = true
include_regex = 'desktop-v[0-9]+\.[0-9]+\.[0-9]+'
prefix = "desktop-v"
```

**Tangled Releases upstream** (`org.tangled.repo.artifact` attached to annotated tags):

```toml
[my-app-bin]
source = "tangled"
tangled = "upstream-handle/my-app"
use_annotated_only = true
include_regex = 'v[0-9]+\.[0-9]+\.[0-9]+'
prefix = "v"
```

### 3. Zero-Execution Extraction for AppImages (`entry package` + `maur export`)

Never execute an untrusted upstream AppImage (`--appimage-extract`) when you can extract its SquashFS payload statically. Write **one** `KBUILD.kl` with `makedepends = ["squashfs-tools"]`, `options = ["!debug", "!strip"]`, `noextract = ["my-app-<ver>-x86_64.AppImage"]`, and `entry package` reading `SRCDIR = env.get MAUR_SRCDIR default=".kbuild/src"` and `PKGDIR = env.get MAUR_PKGDIR`:

```text
entry package {
  let {
    NAME     = meta.get name
    VER      = meta.get version
    SRCDIR   = env.get MAUR_SRCDIR default=".kbuild/src"
    PKGDIR   = env.get MAUR_PKGDIR
    APPIMAGE = "$SRCDIR/my-app-${VER}-x86_64.AppImage"
    OFFSET   = capture {
      pipe { readelf -h $APPIMAGE } {
        awk '/Start of section headers:/{o=$5} /Size of section headers:/{s=$5} /Number of section headers:/{n=$5} END{print o + s * n}'
      }
    }
  }
  run test -n $OFFSET
  fs.mkdir "$PKGDIR/opt"
  run unsquashfs -q -n -o $OFFSET -d "$PKGDIR/opt/my-app" $APPIMAGE
  ...
}
```

Then generate `PKGBUILD` + `.SRCINFO` directly from `KBUILD.kl`:

```sh
maur export --stdout   # review the generated PKGBUILD
maur export            # writes validated PKGBUILD + .SRCINFO
maur export --check    # verifies zero drift
```

On future releases, `maur bump` automatically detects the generated `PKGBUILD` header, updates `KBUILD.kl`, and regenerates `PKGBUILD` + `.SRCINFO` in lockstep.

### 4. Releasing a New Upstream Version

```sh
# 1. Check upstream without modifying files:
maur bump --check

# 2. Bump atomically (downloads into $XDG_CACHE_HOME/maur/bump/<pkg>/, verifies GitHub
#    assets[].digest or Tangled CIDv1 SHA-256, updates KBUILD.kl + PKGBUILD + .SRCINFO,
#    and verifies bash -n, pure offline checksums, kline check --bounded, and parity —
#    zero unsandboxed host `makepkg` calls):
maur bump

# 3. Inspect diff and test-build inside maur's offline sandbox (reviews Checkpoint 2 .MTREE & SUID alerts):
git diff -- KBUILD.kl PKGBUILD .SRCINFO
maur build .

# 4. Commit and sync-push identical history to Tangled (`main`) and AUR (`master`):
git commit -m "v<ver>-1" -- KBUILD.kl PKGBUILD .SRCINFO
maur push --status
maur push
```

---

## Workflow 3: Foreign-Upstream Source Package (`-src` / Pinned `#commit=`)

Use this when compiling an upstream project from source (release tarball or immutable Git commit).

### 1. Reuse the Exact Same `.nvchecker.toml`

`.nvchecker.toml` declares *how to discover the upstream version and release/tag*, not whether the package fetches a binary or source code. A `-src` package targeting the same upstream releases uses the **identical** `.nvchecker.toml` (only the `[pkgbase]` section header changes):

```toml
[my-app-src]
source = "github"
github = "upstream-org/my-app"
use_max_release = true
include_regex = 'desktop-v[0-9]+\.[0-9]+\.[0-9]+'
prefix = "desktop-v"
```

- If upstream only pushes raw Git tags (no formal GitHub Releases), switch `use_max_release = true` to `use_max_tag = true`.
- For non-GitHub / non-Tangled Git hosts (GitLab, Codeberg, self-hosted), use `source = "git"` and `git = "https://..."`.

### 2. Choose Source Pinning Strategy

`maur bump` automatically adapts to how `sources` / `source` is declared in your recipe:

- **Source archive tarball** (`my-app-0.52.0.tar.gz::https://github.com/upstream-org/my-app/archive/refs/tags/desktop-v0.52.0.tar.gz`): rewrites tag & filename, downloads to `$XDG_CACHE_HOME/maur/bump/<pkg>/`, computes and updates `sha256sums`.
- **Immutable commit pin (recommended for Git sources):**
  - In `KBUILD.kl`: `"my-app::git+https://github.com/upstream-org/my-app.git#commit=<40-hex-oid>"` with `sha256sums = ["SKIP"]`.
  - In `PKGBUILD`: `_commit='<40-hex-oid>'` and `source=("my-app::git+https://github.com/upstream-org/my-app.git#commit=${_commit}")` with `sha256sums=('SKIP')`.
  - `maur bump` automatically resolves the matched tag's peeled commit OID (zero tarball download), rewrites both `KBUILD.kl` and `PKGBUILD`, regenerates `.SRCINFO`, and keeps `SKIP`.

### 3. Build Offline & Bump Loop

Split dependency downloads (`cargo fetch`, `go mod download`, `npm ci`) into `entry prepare` (online `prepareSandbox`) and run compilation/tests strictly offline in `entry build` / `entry check`:
- **Go:** set `GOFLAGS="-modcacherw"` in `entry prepare` (so `.kbuild/gomodcache` stays removable), respect incoming `GOMODCACHE`, and set `GOPROXY="off"` + `GOSUMDB="off"` in `entry build` / `entry check`.
- **Rust:** respect incoming `CARGO_HOME` / `RUSTUP_HOME`, fetch crates in `entry prepare`, pass `--offline --frozen` in `entry build` / `entry check`.

Then run the exact same release loop:

```sh
maur bump --check
maur bump
git diff -- KBUILD.kl PKGBUILD .SRCINFO
maur build .
git commit -m "v<ver>-1" -- KBUILD.kl PKGBUILD .SRCINFO
maur push
```

---

## Workflow 4: Migrating an Existing AUR Package to Dual-Recipe + Tangled

Use this to modernize an existing `aur.archlinux.org` package without breaking classic AUR consumers (`makepkg`, `yay`, `paru`).

### 1. Rename Remotes and Wire Tangled Primary

```sh
cd my-aur-pkg
git remote rename origin aur
git remote set-url aur ssh://aur@aur.archlinux.org/my-aur-pkg.git

# Ensure local branch is `main` (maur push still maps HEAD:master automatically for AUR):
git branch -M main

# Create Tangled repo, wire `origin`, and configure short-lived JWT credentials:
maur-tangled repo create --name my-aur-pkg --default-branch main --description "Short description"
git remote add origin "https://knot1.tangled.sh/<repo_did>"
maur auth setup-git
```

### 2. Add `KBUILD.kl`, `.nvchecker.toml`, and Canonical Feedback

1. Author a native `KBUILD.kl` at the repo root using `entry package` (with `options`, `depends`, `makedepends`, `optdepends`, `provides`, `conflicts`, `noextract`, `sources`, `sha256sums`, and optional `maintainer`).
2. Add `.nvchecker.toml` (retiring any ad-hoc `justfile` or bash update script).
3. Update `.gitignore` to ignore `/.kbuild/`, `/.home/`, `/.maur.lock`, and `/*.pkg.tar.*`.
4. Run `maur feedback setup` to create (or adopt) the canonical Tangled `package-feedback` ticket and record `feedback_uri` in `KBUILD.kl`.
5. Run `maur export` to generate an idiomatic `PKGBUILD` + `.SRCINFO` directly from `KBUILD.kl` (or keep a hand-written `PKGBUILD` and run `makepkg --printsrcinfo > .SRCINFO` if the package uses exotic Bash-only hooks).

### 3. Verify Parity, Both Build Paths, and `aurweb` Gates

```sh
# 1. Zero-execution parity & static KBUILD verification (must emit zero warnings):
kline check --bounded KBUILD.kl
maur inspect .
maur plan . | kline check --bounded -

# 2. Verify .nvchecker.toml live without modifying files:
maur bump --check

# 3. Clean-room build test of KBUILD.kl path (and PKGBUILD-only path in a temp copy without KBUILD.kl):
TMP=$(mktemp -d)
XDG_CONFIG_HOME="$TMP/cfg" XDG_CACHE_HOME="$TMP/cache" XDG_STATE_HOME="$TMP/state" \
  maur build --skip-review .
rm -rf "$TMP"

# 4. Commit, inspect multi-forge + aurweb gate readiness, and push everywhere together:
git add KBUILD.kl PKGBUILD .SRCINFO .nvchecker.toml .gitignore
git commit -m "feat: add KBUILD.kl, .nvchecker.toml, and Tangled feedback_uri"
maur push --status
maur push --dry-run
maur push
```

Verify both forges live after pushing:

```sh
maur inspect aur/my-aur-pkg
maur inspect <your-handle>/my-aur-pkg
maur feedback list aur/my-aur-pkg
```

---

## Workflow 5: Day-2 Maintenance, Sandbox Recovery & Security Auditing

### Checking a Portfolio of Maintained Packages

```sh
for d in ~/dev/aur/*; do
  [ -f "$d/.nvchecker.toml" ] && (cd "$d" && maur bump --check)
done
```

### Diagnosing Offline Build Denials Without Weakening Global Policy

When a new upstream version introduces a build failure inside the offline `pivot_root` + Landlock + seccomp sandbox:

```sh
# Step interactively through compiled plan.kl steps; on failure, maur prints the
# kernel seccomp_unotify denial report and suggests minimal per-package grants:
maur build --step .

# Or drop directly into the exact build sandbox shell (host shell stays unsandboxed):
maur shell . build
# Inside the REPL: :audit <cmd>, :step --ops, :plan, scope show
```

Per-package overrides are saved statically in `$XDG_STATE_HOME/maur/caps/<pkgbase>.kl` and tracked as capability deltas in `ledger.git` — never disable `pivot_root`, `pid_ns`, Landlock, or seccomp globally in `config.kl`.

### Auditing Package History & Provenance Drift

```sh
# Inspect Checkpoint 1 (review approvals) and Checkpoint 2 (build receipts & .MTREE risk flags):
maur review --history -p --plan <pkg>
maur review --history --builds <pkg>

# Collapsed multi-step net diff (defends against incremental "boiling-frog" supply-chain attacks):
maur review --window 5 <pkg>
maur review --from-anchor <pkg>
maur review --anchor <pkg>          # advance anchor after full re-audit

# Re-verify permanent Tangled DIDs and GitHub numeric repo_id/owner_id across installed packages:
maur sources verify
```

### Checking Multi-Forge Sync & Recovering from Stale `.SRCINFO`

```sh
# Inspect branch sync + aurweb gate readiness across all configured remotes:
maur push --status

# If PKGBUILD was edited manually and .SRCINFO drifted:
maur push --regen-srcinfo           # writes fresh .SRCINFO and refuses to push until committed
git diff .SRCINFO
git add .SRCINFO && git commit -m "chore: regenerate .SRCINFO"
maur push
```
