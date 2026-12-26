# `maur` Maintainer Workflows & Runbooks

Use these runbooks when creating, migrating, bumping, debugging, or publishing packages with `maur` across **Tangled**, **GitHub**, and **AUR (`aurweb`/SSH)**.

---

## 1. Choose Layout & Enforce `aurweb` Constraints

Before editing or pushing, classify the target repo:

- **Self-hosted source repo (Tangled + optional GitHub mirror):** lives alongside upstream source code; ships `KBUILD.kl` (no AUR remote).
- **Flat multi-forge package repo (Tangled + AUR, optional GitHub):** ships `KBUILD.kl` + `PKGBUILD` + `.SRCINFO` + `.nvchecker.toml` at repo root.
  - **Hard `aurweb` rules** (enforced all-or-nothing by `maur push`):
    - AUR remote must use SSH: `ssh://aur@aur.archlinux.org/<pkgbase>.git` (pushed `HEAD:master`, `--tags` skipped automatically).
    - **Strictly flat tree:** zero subdirectories (never add `.github/`, `.tangled/`, `src/`, or nested dirs).
    - Every blob `<= 250 KiB`.
    - Only `.SRCINFO`, `.gitignore`, and `.nvchecker.toml` allowed as root dotfiles.
    - `.SRCINFO` `pkgbase` must equal the AUR slug and match fresh `makepkg --printsrcinfo`.
    - Zero dual-recipe parity drift between `KBUILD.kl` and `PKGBUILD`/`.SRCINFO`.

---

## 2. Runbook: New Self-Hosted Source Package (Tangled + GitHub)

1. Author `KBUILD.kl`:
   - Prefer `entry package` staging into `PKGDIR = env.get MAUR_PKGDIR` (reading sources from `SRCDIR = env.get MAUR_SRCDIR default=".kbuild/src"`): `maur` runs `entry package` inside `packageSandbox` (`map_root=true`, `net:none`) and synthesizes `entry pack` inside `tidyPackSandbox` (`.PKGINFO` from `meta`, `LC_CTYPE=C.UTF-8`, `.MTREE`, root-owned `.pkg.tar.zst`, `.maur-packagelist`).
   - Split online fetch (`entry prepare` or `meta.sources`) from strictly offline `entry build`, `entry check`, and `entry package`.
   - Gate loopback/PTY/nested-`unshare`/`seccomp_unotify` tests under `MAUR_STAGE=check` while keeping unit/pure tests running offline.
   - Add `/.kbuild/`, `/.home/`, `/.maur.lock`, and `/*.pkg.tar.zst` to `.gitignore`.
2. Validate cleanly (zero pollution of user XDG dirs):
   ```sh
   kline check --bounded KBUILD.kl
   maur inspect .
   maur plan . | kline check --bounded -
   TMP=$(mktemp -d)
   XDG_CONFIG_HOME="$TMP/cfg" XDG_CACHE_HOME="$TMP/cache" XDG_STATE_HOME="$TMP/state" \
     maur build --skip-review .
   pacman -Qpi ./*.pkg.tar.zst && bsdtar -tvf ./*.pkg.tar.zst | head -n 40
   rm -rf "$TMP" ./*.pkg.tar.zst
   ```
3. Publish & wire feedback:
   ```sh
   maur-tangled repo create --name <pkg> --default-branch main --description "<desc>"
   git remote add origin "https://knot1.tangled.sh/<repo_did>"
   maur auth setup-git
   maur push
   maur feedback setup
   git add KBUILD.kl && git commit -m "chore: record canonical Tangled feedback_uri in KBUILD.kl"
   # Optional GitHub mirror: git remote add github https://github.com/<user>/<pkg>.git
   maur push --status && maur push --tags
   ```
4. Verify live: `maur inspect <handle>/<pkg>`, `maur inspect gh:<user>/<pkg>`, `maur feedback list <handle>/<pkg>`.

---

## 3. Runbook: Foreign-Upstream Binary (`-bin`) or Source (`-src`) Package

1. Create `.nvchecker.toml` (identical format for `-bin` and `-src`; only `[pkgbase]` changes):
   ```toml
   # GitHub Releases (monorepo-safe; use use_max_tag = true if upstream only pushes git tags)
   [<pkgbase>]
   source = "github"
   github = "<owner>/<repo>"
   use_max_release = true
   include_regex = '<tag-prefix>[0-9]+\.[0-9]+\.[0-9]+'
   prefix = "<tag-prefix>"
   ```
   - Tangled alternative: `source = "tangled"`, `tangled = "<owner>/<slug>"`, `use_annotated_only = true` (verifies `org.tangled.repo.artifact` CIDv1 SHA-256 automatically).
   - Generic Git alternative: `source = "git"`, `git = "https://..."` (resolves peeled `^{}` commit OIDs).
2. Source handling rules:
   - **AppImage (`-bin`):** list in `noextract`, add `squashfs-tools` to `makedepends`, compute Type-2 SquashFS offset via `readelf -h` (`e_shoff + e_shentsize * e_shnum`) and extract offline via `unsquashfs -q -n -o "$OFFSET"` — never execute `--appimage-extract`.
   - **Git source (`-src`):** pin `#commit=<40-hex-oid>` in `KBUILD.kl` `sources` and `_commit='<40-hex-oid>'` in `PKGBUILD` with `sha256sums=('SKIP')`; `maur bump` resolves the tag's peeled commit OID automatically without downloading a tarball.
   - **Archive tarball (`-src`):** `maur bump` rewrites tag/filename, downloads into `$XDG_CACHE_HOME/maur/bump/<pkgbase>/`, and updates `sha256sums`.
3. Release bump sequence:
   ```sh
   maur bump --check
   maur bump                                   # or: maur bump <version> [--force]
   git diff -- KBUILD.kl PKGBUILD .SRCINFO
   maur build .                                # inspect Checkpoint 2 .MTREE & SUID risk flags
   git commit -m "v<ver>-1" -- KBUILD.kl PKGBUILD .SRCINFO
   maur push --status && maur push
   ```
   - Remember: `maur bump` stages edits in `/tmp`, downloads into `$XDG_CACHE_HOME/maur/bump/<pkgbase>/`, fails closed on upstream GitHub/Tangled digest mismatch, runs `bash -n`, pure offline checksum verification (zero `makepkg --verifysource`), `kline check --bounded`, and dual-recipe parity before touching tracked files (zero `makepkg` calls on exported `PKGBUILD`s; read-only `srcinfoSandbox` for hand-written `PKGBUILD`s).

---

## 4. Runbook: Migrating an Existing AUR Package

1. Re-point remotes:
   ```sh
   git remote rename origin aur
   git remote set-url aur ssh://aur@aur.archlinux.org/<pkgbase>.git
   git branch -M main
   maur-tangled repo create --name <pkgbase> --default-branch main --description "<desc>"
   git remote add origin "https://knot1.tangled.sh/<repo_did>"
   maur auth setup-git
   ```
2. Add root `KBUILD.kl` using `entry package` (with `options`, `depends`, `makedepends`, `optdepends`, `provides`, `conflicts`, `noextract`, `sources`, `sha256sums`, and optional `maintainer`), add `.nvchecker.toml`, retire ad-hoc bash/`justfile` update scripts, and update `.gitignore` (`/.kbuild/`, `/.home/`, `/.maur.lock`, `/*.pkg.tar.*`).
3. Run `maur feedback setup` (records `feedback_uri` in `KBUILD.kl`), then run `maur export` to compile `KBUILD.kl` directly into an idiomatic `PKGBUILD` + `.SRCINFO` (verified with `maur export --check`, and kept fresh automatically on every future `maur bump` and `maur push`).
4. Verify zero warnings across ALL checks before committing:
   - `kline check --bounded KBUILD.kl`
   - `maur inspect .` (zero `Warning:` lines)
   - `maur plan . | kline check --bounded -`
   - `maur bump --check`
   - Clean-room `maur build --skip-review .` (verify `KBUILD.kl` path; optionally test `PKGBUILD`-only path in a temp copy without `KBUILD.kl`)
5. Commit (preserving any local AUR git author config) and verify `maur push --status` (`aurweb gates: ok`) → `maur push --dry-run` → `maur push`.
6. Confirm live on both forges: `maur inspect aur/<pkgbase>`, `maur inspect <handle>/<pkgbase>`, `maur feedback list aur/<pkgbase>`.

---

## 5. Runbook: Day-2 Maintenance & Recovery

- **Portfolio update check:** iterate repo dirs containing `.nvchecker.toml` and run `maur bump --check`.
- **Stale `.SRCINFO` recovery:** `maur push --regen-srcinfo` regenerates `.SRCINFO` and refuses to push until committed.
- **Sandbox failure recovery:** run `maur build --step .` (read `seccomp_unotify` denial report and apply minimal per-package grant into `$XDG_STATE_HOME/maur/caps/<pkg>.kl`) or `maur shell . build` (`:audit <cmd>`, `:step --ops`). Never weaken global `config.kl` isolation.
- **Supply-chain & provenance audit:** `maur sources verify`, `maur review --window <N> <pkg>`, `maur review --from-anchor <pkg>`, `maur review --history --builds <pkg>`.
