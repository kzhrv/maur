---
name: maur
description: >-
  Operate maur (sandboxed Arch Linux AUR, Tangled & GitHub package orchestrator),
  author and validate KBUILD.kl recipes, bump upstream versions via .nvchecker.toml,
  audit diffs via ledger.git and aur-diff-check, debug rootless pivot_root/Landlock/seccomp
  build failures, and publish/synchronize packages across Tangled, GitHub, and AUR
  (aurweb/SSH). Use whenever working with maur, KBUILD.kl, PKGBUILD/.SRCINFO builds,
  .nvchecker.toml bumps, AUR/Tangled/GitHub packages, or maur-tangled.
---

# `maur` — Sandboxed Arch Linux Multi-Forge Package Orchestrator (AUR, Tangled, GitHub)

`maur` compiles legacy AUR `PKGBUILD`/`.SRCINFO` repos and native `KBUILD.kl` recipes into verifiable, round-trippable multi-entry `kline` assemblies (`plan.kl`), executes builds inside rootless `pivot_root` + PID-1 `/proc` + Landlock + seccomp sandboxes (zero `libalpm`, zero `fakeroot`), and records approve-only 2-checkpoint attestations in `ledger.git`.

> **Detailed maintainer playbooks (new self-hosted repos, foreign `-bin`/`-src` recipes, `.nvchecker.toml` bumps, migrating existing AUR packages, and day-2 recovery):** read [references/workflows.md](./references/workflows.md) on demand.

## 1. Non-Negotiable Safety Rules

1. **Inspect before executing untrusted packages:** Start with zero-execution `maur inspect <ref>` and `maur plan <ref> | kline check --bounded -` (and `maur review --window N` / `--from-anchor` for updates).
2. **Never bypass review gates for untrusted installs:** `--noconfirm` fails closed on unreviewed diffs, TOCTOU mismatches, and capability/artifact drift. Use `--skip-review` **only** for clean-room test builds of trusted/authored recipes in isolated XDG directories.
3. **Never weaken the sandbox globally to fix a build error:** Do not disable `pivot_root`, `pid_ns`, `enable_landlock`, or `enable_seccomp` in `config.kl`. Diagnose the `seccomp_unotify` denial and grant minimal per-package capabilities in `$XDG_STATE_HOME/maur/caps/<pkgbase>.kl`.

---

## 2. Target Refs & Commands

### Target Reference Forms
- `yay` — classic AUR package (or bound Tangled/GitHub package in `$XDG_STATE_HOME/maur/bindings.json`)
- `aur/<pkg>` — explicit classic AUR (zero-exec `maur inspect aur/<pkg>`, cross-forge `maur feedback list aur/<pkg>`)
- `owner/slug`, `owner/slug//pkgdir@ref`, `did:plc:...` — decentralized Tangled repo (e.g. `kzhrv.tngl.sh/kline`, `kzhrv.tngl.sh/maur//tangled`)
- `gh:<owner>/<repo>`, `github/<owner>/<repo>`, `https://github.com/<owner>/<repo>[//pkgdir][@ref]` — GitHub repo (zero-exec inspect, permanent numeric `repo_id`/`owner_id` provenance in `bindings.json`)
- `.` or `<local-dir>` — local `KBUILD.kl` or `PKGBUILD` directory

### Anonymous vs. Authenticated Commands
- **Works anonymously:**
  ```sh
  maur inspect aur/bb-desktop-bin | kzhrv.tngl.sh/kline | gh:kzhrv/kline
  maur plan    gh:kzhrv/kline | kline check --bounded -
  maur feedback list <ref>                # works across Tangled, aur/<pkg>, and gh:<o>/<r>
  maur search --github <query>            # repo search anonymously; code search with GH_TOKEN/gh
  maur build   <ref|dir>                  # sandboxed build; add --step for interactive recovery
  maur -S      <ref>                      # installs official + AUR/Tangled/GitHub packages
  maur -G      <ref> [dest]               # clone locally without installing
  maur sources list | verify | prune      # verify Tangled DIDs & GitHub permanent repo_id/owner_id
  maur index status | refresh [--tangled] # local zero-network <TAB> completion index (ETag AUR + repos + passive Tangled/GitHub)
  maur bump [--check|--dry-run] [<ver>]   # discover/bump upstream via .nvchecker.toml (GitHub/Tangled/Git)
  maur export [--check|--stdout]          # compile KBUILD.kl (entry package) -> PKGBUILD + .SRCINFO
  ```
- **Requires `maur auth login <handle>` (OAuth loopback or `--password`):**
  ```sh
  maur auth login <handle>                # add --no-browser over SSH, or --password
  maur auth status | setup-git            # verify session live / wire !maur-tangled git-credential
  maur search --tangled <query>           # server-side api.tangled.org Zoekt search
  maur vote <ref> / maur unvote <ref>
  maur feedback post <ref> -m "..." / maur feedback setup
  maur init <pkg> [--aur] [--github] / maur push [--status|--dry-run|--tags|--only <r>]
  ```
- **Classic AUR & `pacman` pass-throughs:** `maur` / `-Syu`, `-Sua --devel --dry-run`, `-S`, `-Ss`, `-Si`, `-Qm`, `-Qi`, `-Rns`, `checkupdates --devel`, `clean [--all] [--dry-run]`, `config`.

---

## 3. Debugging Sandbox Build Failures

When an offline build fails, `maur` prints a cold-path `seccomp_unotify` capability denial report (`net:none` `connect`/`bind`/`sendto` or denied syscall) plus minimal grant suggestions:

1. **Interactive inspection in the exact sandbox:**
   ```sh
   maur shell <pkg|dir> [entry]            # inside pivot_root: :verify, :plan --diff, :audit, :step --ops
   maur build --step <pkg|dir>             # [d]ebug, [o]ps, live grant persistence (+cargo/+gomod/+rx/...)
   ```
2. **Unmanaged host toolchains outside `/usr`** (e.g. `~/.ghcup`): pass `--sandbox-rx=~/.ghcup` or set `sandbox_rx` in `config.kl`. Dependency-owned `/opt/<subdir>` paths are derived automatically via `pacman -Qi`.
3. **Per-package grants:** `$XDG_STATE_HOME/maur/caps/<pkgbase>.kl` (static `meta { ... }` only: `offline_build`, `pid_ns`, `seccomp_deny`, `sandbox_rx`, `sandbox_ro`, `ccache_dir`, `gomodcache`, `cargo_home`, `rustup_home`).

---

## 4. `KBUILD.kl` Authoring Gotchas

- **Prefer `entry package` → synthesized `pack`:** Stage payload files into `PKGDIR = env.get MAUR_PKGDIR` (reading sources from `SRCDIR = env.get MAUR_SRCDIR default=".kbuild/src"`). `maur` runs `entry package` in `packageSandbox` (`map_root=true`, `net:none`) and synthesizes `pack` in `tidyPackSandbox` (`.PKGINFO` from `meta`, `LC_CTYPE=C.UTF-8`, `.MTREE`, root-owned `.pkg.tar.zst`, `.maur-packagelist`). Zero archive boilerplate and enables `maur export` single-source-of-truth `PKGBUILD` + `.SRCINFO` generation.
- **Zero-exec binary extraction:** Never run untrusted `--appimage-extract`; use `readelf -h` (`e_shoff + e_shentsize * e_shnum`) + offline `unsquashfs -q -n -o $OFFSET` (`makedepends = ["squashfs-tools"]`, `options = ["!debug", "!strip"]`).
- **Offline `entry check` (`MAUR_STAGE=check`):** Gate tests that bind loopback sockets, call `unshare(2)`, open PTYs, or install nested `seccomp_unotify`; keep pure/unit tests running offline.
- **Go / Haskell:** In Go `entry prepare`, set `GOFLAGS="-modcacherw"` and respect `GOMODCACHE`; set `GOPROXY="off"` + `GOSUMDB="off"` in `build`/`check`. In Haskell tests, locate sibling binaries via `getExecutablePath`, not hardcoded `dist-newstyle/`.

---

## 5. Multi-Forge Maintainer Lifecycle (Summary)

Full step-by-step runbooks for self-hosted packages, foreign `-bin`/`-src` recipes, AUR migrations, and day-2 maintenance live in [references/workflows.md](./references/workflows.md). Core loop:

```sh
maur export [--check]                   # compile KBUILD.kl -> idiomatic PKGBUILD + .SRCINFO
maur bump --check && maur bump          # .nvchecker.toml -> updates KBUILD.kl + re-exports PKGBUILD/.SRCINFO
git diff -- KBUILD.kl PKGBUILD .SRCINFO
maur build .                            # offline sandbox build + Checkpoint 2 .MTREE/SUID audit
git commit -m "v<ver>-1" -- KBUILD.kl PKGBUILD .SRCINFO
maur push --status && maur push         # all-or-nothing sync across Tangled, GitHub, and AUR (HEAD:master)
```

---

## 6. Review Ledger & Optional `aur-diff-check`

```sh
maur review --history [-p] [--plan] [--builds] <pkg>
maur review --window 5 <pkg>            # pure unified diff bytes when piped
maur review --from-anchor <pkg> && maur review --anchor <pkg>
```

Optional AI triage (`aur-diff-check`): install via `maur -S kzhrv.tngl.sh/aur-diff-check`, store key at `~/.config/aur-diff-check/openrouter.key` (`0600`), and configure `reviewer = "aur-diff-check --format=json --api-key-file ~/.config/aur-diff-check/openrouter.key --model typesafe/jev-1.14"` in `~/.config/maur/config.kl`. Full docs: `man maur`, `PRIMER.md`, and `WORKFLOWS.md`.
