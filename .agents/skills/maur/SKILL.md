---
name: maur
description: >-
  Operate maur (sandboxed Arch Linux AUR, Tangled & GitHub package orchestrator),
  author and validate KBUILD.kl recipes, audit diffs via ledger.git and
  aur-diff-check, debug rootless pivot_root/Landlock/seccomp build failures, and
  publish/synchronize packages across Tangled, GitHub, and AUR (aurweb/SSH). Use
  whenever working with maur, KBUILD.kl, PKGBUILD/.SRCINFO builds, AUR/Tangled/GitHub
  packages, or maur-tangled.
---

# `maur` — Sandboxed Arch Linux Multi-Forge Package Orchestrator (AUR, Tangled, GitHub)

`maur` compiles both legacy AUR `PKGBUILD`/`.SRCINFO` repos and native `KBUILD.kl` recipes into verifiable, round-trippable multi-entry `kline` assemblies (`plan.kl`), executes builds inside rootless `pivot_root` + PID-1 `/proc` + Landlock + seccomp sandboxes (zero `libalpm`, zero `fakeroot`), and records approve-only 2-checkpoint attestations in `ledger.git`.

## 1. Non-Negotiable Safety Rules

1. **Inspect before executing untrusted packages:** Always start with zero-execution `maur inspect <ref>` and `maur plan <ref> | kline check --bounded -` (and `maur review --window N` / `--from-anchor` for updates).
2. **Never bypass review gates for untrusted installs:** `--noconfirm` deliberately fails closed on unreviewed diffs, TOCTOU mismatches, and capability/artifact drift. Use `--skip-review` **only** for local/clean-room test builds of trusted/authored recipes in isolated XDG directories.
3. **Never weaken the sandbox globally to fix a build error:** Do not disable `pivot_root`, `pid_ns`, `enable_landlock`, or `enable_seccomp` in `config.kl`. Diagnose the `seccomp_unotify` denial and grant minimal per-package capabilities instead.

---

## 2. Target Refs & Anonymous vs. Authenticated Commands

### Target Reference Forms
- `yay` — classic AUR package (or bound Tangled/GitHub package in `$XDG_STATE_HOME/maur/bindings.json`)
- `aur/<pkg>` — explicit classic AUR (supports zero-exec `maur inspect aur/<pkg>` and cross-forge `maur feedback list aur/<pkg>`)
- `owner/slug`, `owner/slug//pkgdir@ref`, `did:plc:...` — decentralized Tangled repo (e.g. `kzhrv.tngl.sh/kline`, `kzhrv.tngl.sh/maur//tangled`)
- `gh:<owner>/<repo>`, `github/<owner>/<repo>`, `https://github.com/<owner>/<repo>[//pkgdir][@ref]` — GitHub repo (zero-exec inspect, permanent `repo_id`/`owner_id` provenance in `bindings.json`, `--github` search)
- `.` or `<local-dir>` — local `KBUILD.kl` or `PKGBUILD` directory

### Anonymous vs. Authenticated Commands
- **Works anonymously (no login needed):**
  ```sh
  maur inspect aur/bb-desktop-bin
  maur inspect kzhrv.tngl.sh/kline
  maur inspect gh:kzhrv/kline
  maur plan    gh:kzhrv/kline | kline check --bounded -
  maur feedback list kzhrv.tngl.sh/kline  # also works on aur/<pkg> and gh:<owner>/<repo>
  maur search --github kline              # repo search anonymously; code search when GH_TOKEN / gh auth is present
  maur build   kzhrv.tngl.sh/kline
  maur -S      kzhrv.tngl.sh/kline        # installs deps via pacman, builds sandboxed, installs via pacman -U
  maur -G      gh:kzhrv/kline             # clone locally without installing
  maur sources list | verify | prune      # verify Tangled DIDs & GitHub permanent repo_id/owner_id
  maur bump [--check|--dry-run] [<ver>]   # discover/bump upstream version from .nvchecker.toml (GitHub/Tangled/Git)
  ```
- **Requires `maur auth login <handle>` (OAuth loopback or `--password`):**
  ```sh
  maur auth login <your-handle>           # add --no-browser over SSH, or --password
  maur auth status                        # verifies stored session live against PDS
  maur search --tangled <query>           # ~1-3s server-side api.tangled.org Zoekt search
  maur vote <ref> / maur unvote <ref>
  maur feedback post <ref> -m "..." / maur feedback setup
  maur init <pkg> [--aur] [--github] / maur push [--status|--dry-run|--tags|--only <r>]
  ```
- **Classic AUR & `pacman` pass-throughs:** `maur` / `-Syu`, `-Sua --devel --dry-run`, `-S`, `-Ss`, `-Si`, `-Qm`, `-Qi`, `-Rns`, `checkupdates --devel`, `clean [--all] [--dry-run]`, `config`.

---

## 3. Debugging Sandbox Build Failures

When an offline build fails, `maur` prints a cold-path `seccomp_unotify` capability denial report (`[kernel] net:none blocked connect/bind/sendto ...` or `seccomp blocked syscall ...`) plus minimal grant suggestions:

1. **Inspect interactively in the exact sandbox:**
   ```sh
   maur shell <pkg|dir> [entry]            # inside pivot_root; supports :verify, :plan --diff, :audit, :step --ops
   maur build --step <pkg|dir>             # step-by-step with [d]ebug, [o]ps, live grant persistence (+cargo/+gomod/+rx/...)
   ```
2. **Unmanaged host toolchains outside `/usr`** (e.g. `~/.ghcup`): pass `--sandbox-rx=~/.ghcup` (or set `sandbox_rx = ["~/.ghcup"]` in `~/.config/maur/config.kl`). Dependency-owned `/opt/<subdir>` paths (ROCm, CUDA, JDKs) are derived automatically via `pacman -Qi`.
3. **Per-package grants** live in `$XDG_STATE_HOME/maur/caps/<pkgbase>.kl` (static `meta { ... }` only: `offline_build`, `pid_ns`, `seccomp_deny`, `sandbox_rx`, `sandbox_ro`, `ccache_dir`, `gomodcache`, `cargo_home`, `rustup_home`).

---

## 4. Authoring & Validating `KBUILD.kl` Recipes

### Recipe Structure
- Put declarative metadata in `meta { name, version, release, description, url, arch, license, depends, optdepends, makedepends, provides, conflicts, replaces, noextract, sources, sha256sums }`.
- Split online fetch (`entry prepare` or synthesized `download` → offline `verify` → offline `extract` when `meta.sources` is set without `entry prepare`) from strictly offline compilation (`entry build` + `entry check`, run in `buildSandbox` with `net:none` + PID-1 private `/proc` + `pivot_root` + Landlock + `SeccompHardened`).
- Use `kline v0.2.0` in-process ops (`fs.mkdir`, `fs.is_dir`, `fs.write ... atomic=true`, parameterized `def`) and read `PACKAGER = env.get PACKAGER default="Unknown Packager"` (never hardcode personal identities).
- Before packing, unset `LC_ALL` and set `LANG=C`, `LC_CTYPE=C.UTF-8`, `LC_COLLATE=C` (so Unicode filenames like `→` archive cleanly), emit `.MTREE` via `bsdtar --format=mtree ... | gzip -c -f -n > "$PKGDIR/.MTREE"` (required for Checkpoint 2 SUID/artifact diffing), pack `.PKGINFO .MTREE <entries...>` root-owned via `bsdtar --uid 0 --gid 0 --uname root --gname root --no-fflags | zstd` (or call `maur pack`), and expose `entry packagelist`.

### Critical `KBUILD.kl` Gotchas
- **Binary / AppImage recipes:** Never execute untrusted upstream `--appimage-extract` stubs at build time when avoidable — compute the Type-2 SquashFS offset via `readelf -h` (`e_shoff + e_shentsize * e_shnum`) and extract directly with `unsquashfs -q -n -o $OFFSET` inside strictly offline `entry build` (`makedepends = ["squashfs-tools"]`).
- **Offline `entry check` sandbox (`MAUR_STAGE=check`):** `entry check` runs under `net:none` + `SeccompHardened` + `pivot_root` (no `/dev/pts`). Gate tests that bind loopback (`httptest.NewServer` in Go, `fd.listen_tcp`), call `unshare(2)`, open PTYs, or install nested `seccomp_unotify` when `MAUR_STAGE=check` — keep all pure/unit/property tests running!
- **Go recipes:** Set `env.set GOFLAGS "-modcacherw"` in `entry prepare` (otherwise Go marks `.kbuild/gomodcache` `0555` read-only and breaks `rm -rf`/`maur clean`), set `GOPROXY "off"` + `GOSUMDB "off"` in `build`/`check`, and build with `-buildvcs=false -trimpath -ldflags="-s -w"`. Respect incoming `GOMODCACHE` via `env.get GOMODCACHE default="$WORK/.kbuild/gomodcache"`.
- **Haskell / Cabal recipes:** Never hardcode `dist-newstyle/...` binary paths in test suites — locate sibling executables via `getExecutablePath`, because `KBUILD.kl` builds with `--builddir="$WORK/.kbuild/dist"`.
- **`.gitignore`:** Ignore `/.kbuild/`, `/.home/`, `/.maur.lock`, and `/*.pkg.tar.zst` so local `maur build .` leaves a clean git tree for `maur push`.

### Pre-Publish Validation Sequence
```sh
kline check --bounded KBUILD.kl
maur inspect .
maur plan . | kline check --bounded -
# Clean-room isolated build test without polluting user XDG dirs:
TMP=$(mktemp -d)
XDG_CONFIG_HOME="$TMP/cfg" XDG_CACHE_HOME="$TMP/cache" XDG_STATE_HOME="$TMP/state" \
  maur build --skip-review .
pacman -Qpi ./*.pkg.tar.zst && bsdtar -tvf ./*.pkg.tar.zst
rm -rf "$TMP"
```

---

## 5. Publishing & Maintaining Packages Across Tangled, GitHub & AUR

- Default knot is `knot1.tangled.sh`; `maur auth setup-git` wires `!maur-tangled git-credential` (with an empty `helper =` reset so global `credential.helper=store` never caches expired 240 s JWTs).
- **`maur push` synchronizes all configured forge remotes by default** (`origin`, plus any `tangled`, `github`, and `aur` remotes, automatically excluding `upstream`). Narrow with `--only <remote>` or `--to <r1,r2>`, inspect with `--status` / `--dry-run`, and sync release tags with `--tags` (skipped on AUR, since `aurweb` rejects `refs/tags/*`).
- **All-or-nothing pre-push gates** run before any remote is pushed: clean committed working tree, `KBUILD.kl` static `Verify` + boundedness, `.SRCINFO` freshness (for `PKGBUILD`), dual-recipe parity (version, arch, depends, makedepends, optdepends, provides, conflicts, sources, sha256sums, feedback_uri), `feedback_uri` Tangled DID authority, and **`aurweb` policy gates** when targeting AUR (SSH transport, `PKGBUILD`+`.SRCINFO`, matching `pkgbase`, flat tree with no subdirectories, blobs <= 250 KiB, allowed dotfiles only; always pushes `HEAD:master`).
- **Automated upstream bumping (`maur bump`):** Add a standard `.nvchecker.toml` (`source = "github"`, `"tangled"`, or `"git"`, with `use_max_release`/`use_max_tag`/`use_annotated_only`, `include_regex`, `exclude_regex`, `prefix` — explicitly allowed by `aurweb`). Run `maur bump --check` to inspect upstream, `maur bump --dry-run` to preview rewrites, or `maur bump [<ver>]` to download into `$XDG_CACHE_HOME/maur/bump/<pkg>/`, verify GitHub `assets[].digest` / Tangled CIDv1 SHA-256 digests, resolve peeled `#commit=` OIDs, rewrite `KBUILD.kl` + `PKGBUILD` + `.SRCINFO` atomically in a staging dir, and enforce `kline check --bounded` + `bash -n` + `makepkg --verifysource` + dual-recipe parity before touching tracked files.
- **Scaffold multi-forge repos:** `maur init <pkg> [--aur] [--github[=<owner>/<repo>]] [--no-tangled] [--local-only]`.
- **Publish an existing repo (Tangled `origin` + optional GitHub `github` mirror):**
  ```sh
  # Optional: squash private dev history to one "initial commit", keeping local backup:
  git branch local-history main
  ROOT=$(git commit-tree "$(git write-tree)" -m "initial commit")
  git reset --hard "$ROOT"

  # Create on knot1.tangled.sh, wire origin + credential helper, push, add canonical feedback ticket:
  maur-tangled repo create --name <pkg> --default-branch main --description "<desc>"
  git remote add origin "https://knot1.tangled.sh/<repo_did>"
  maur auth setup-git
  maur push
  maur feedback setup
  git add KBUILD.kl && git commit -m "chore: record canonical Tangled feedback_uri in KBUILD.kl"
  maur push
  # Optional mirrors (all pushed together by `maur push` / `maur push --tags`):
  # git remote add github https://github.com/<user>/<pkg>.git
  # git remote add aur    ssh://aur@aur.archlinux.org/<pkg>.git   # flat dual-recipe repos only
  maur push --status && maur push --tags
  ```
- Verify live across forges with `maur inspect <handle>/<pkg>`, `maur inspect gh:<user>/<pkg>`, `maur inspect aur/<pkg>`, and `maur feedback list <ref>`.

---

## 6. Review Ledger & Optional `aur-diff-check`

- Audit history & boiling-frog net diffs (works even after `maur clean --all`):
  ```sh
  maur review --history [-p] [--plan] [--builds] <pkg>
  maur review --window 5 <pkg>            # pure unified diff bytes when piped
  maur review --from-anchor <pkg>
  maur review --anchor <pkg>
  ```
- **Optional AI diff triage (`aur-diff-check`):** Install via `maur -S kzhrv.tngl.sh/aur-diff-check`, store an OpenRouter key (`chmod 600 ~/.config/aur-diff-check/openrouter.key`), and add to `~/.config/maur/config.kl`:
  ```text
  meta {
    reviewer = "aur-diff-check --format=json --api-key-file ~/.config/aur-diff-check/openrouter.key --model typesafe/jev-1.14"
  }
  ```
  Without a configured `reviewer`, `maur` runs full hardened review and defaults safely to `[y/N/d]`. If configured but missing from `PATH`, `maur` fails closed to `proceed unchecked`.
- Full reference: `man maur` (`doc/maur.1`) and `PRIMER.md`.
