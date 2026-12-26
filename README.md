# maur

**`maur`** is a sandboxed Arch Linux AUR package orchestrator built on top of [`kline`](https://tangled.org/kzhrv.tngl.sh/kline), with verifiable executable `plan.kl` assemblies and an approve-only 2-checkpoint `ledger.git`.

```sh
maur                                 # official pacman -Syu + sandboxed AUR upgrade
maur -Sua --devel --dry-run          # preview AUR + floating *-git updates
maur -S ripgrep yay                  # install official repo + sandboxed AUR packages
maur plan yay | kline check -        # emit & statically verify canonical plan.kl
maur shell yay                       # interactive kline REPL inside yay's pivot_root build sandbox
maur build --step yay                # step through plan.kl with [d]ebug, [o]ps & live cap grants
maur review --history --builds yay   # inspect Checkpoint 2 build receipts & .MTREE risk flags
```

> New to `maur`? Read the **[Primer](PRIMER.md)** for the full rationale, progressive examples (from everyday `pacman`-style upgrades to boiling-frog diff auditing, `seccomp_unotify` capability recovery, op-level sandbox stepping, and native `KBUILD.kl` recipes), and architecture walkthrough.

## Core Ideas

- **Delegates to `pacman`, packs natively:** delegates all system DB queries and transactions to `pacman` and `vercmp` (without linking `libalpm`), with familiar pacman-style flags (`maur`, `-Syu`, `-Sua`, `-S`, `-Ss`, `-Si`, `-Q*`, `-R*`). Produces root-owned `.pkg.tar.zst` archives via unprivileged `map_root=true` + `bsdtar` (without `fakeroot`).
- **Rootless `pivot_root` + PID-1 `/proc` + Landlock + seccomp sandboxing by default:** splits builds across bounded `fetch`, native `download`/`verify`/`extract`, `prepare`, strictly offline `build`/`check` (where host `/home`, `/root`, `/run`, `/dev/dri`, and unrelated `/opt/*` are `ENOENT`, PID-1 private `/proc` atomically reaps orphan build children, and optional `seccomp_deny` stacks extra syscall denies), and offline `package`/`tidy`/`pack` stages.
- **Canonical executable `plan.kl` (`maur.plan/v1`):** compiles both legacy `PKGBUILD` repos and native declarative `KBUILD.kl` recipes into parseable multi-entry `kline` assembly—verifiable with `kline check --bounded -` and `kline verify`, inspectable in `maur shell`, and steppable via `maur build --step` (`[d]ebug`, `[o]ps`, `seccomp_unotify` denial reports, and per-package grants persisted in `caps/<pkg>.kl`).
- **Multi-forge package discovery, provenance, bumping, single-source export & sync (AUR, Tangled, GitHub):** discover (`maur search --tangled`, `--github`), inspect anonymously without cloning or shell execution (`maur inspect aur/bb-desktop-bin`, `maur inspect kzhrv.tngl.sh/kline`, `maur inspect gh:kzhrv/kline`), install (`maur -S`), verify permanent provenance (`did:plc:...` on Tangled, immutable numeric `repo_id`/`owner_id` on GitHub in `bindings.json`), read/post canonical cross-forge feedback (`maur feedback list aur/bb-desktop-bin`), synthesize root-owned archives automatically from `KBUILD.kl` `entry package`, export `KBUILD.kl` directly into idiomatic `PKGBUILD` + `.SRCINFO` (`maur export`), bump upstream versions atomically from `.nvchecker.toml` with GitHub `assets[].digest` & Tangled CIDv1 SHA-256 verification (`maur bump`), and run all-or-nothing multi-forge pushes (`maur init`, `maur push` across Tangled, GitHub, and AUR SSH).
- **Hardened batch review & approve-only 2-checkpoint `ledger.git`:** isolates `git`, hides raw `.SRCINFO` churn while surfacing dependency/PGP and `Kline.Backend.Verify`-backed `plan_delta` changes, enforces SHA-256 TOCTOU checks, supports external diff reviewers (e.g. `aur-diff-check` / Jev), records Checkpoint 1 (`pkg/<pkg>`) + Checkpoint 2 (`builds/<pkg>` with `.PKGINFO`, `.MTREE`, and risk flags), and computes cumulative boiling-frog diffs (`--window <N>`, `--from-anchor`) even after `maur clean --all`.

## Install & Quick Start

Prerequisites on Arch Linux: `git`, `ghc`, `cabal-install`, `gcc`, `libarchive`, `zstd`, `pacman` (plus `rust` / `cargo` and `cmake` for the optional `maur-tangled` companion).

```sh
git clone https://tangled.org/kzhrv.tngl.sh/maur
cd maur

# Build maur (cabal.project fetches pinned kline v0.2.0 from Tangled)
# and install maur + completions + manpage into ~/.local
make install-local

# Build & install the Tangled companion binary into ~/.local/bin/maur-tangled
make install-tangled PREFIX="$HOME/.local"
```
*(Ensure `~/.local/bin` is on `PATH`, or install system-wide with `sudo make install PREFIX=/usr SKIP_BUILD=1` and `sudo make install-tangled PREFIX=/usr`.)*

### Installing Packages from AUR, Tangled & GitHub

```sh
# Zero-execution inspection across all three forges (works anonymously):
maur inspect aur/bb-desktop-bin
maur inspect kzhrv.tngl.sh/kline
maur inspect gh:kzhrv/kline
maur plan    gh:kzhrv/kline | kline check --bounded -
maur -S      kzhrv.tngl.sh/kline        # add --sandbox-rx=~/.ghcup if using ghcup

# Authenticate with your AT Protocol handle for Tangled code search, voting, feedback & pushing:
maur auth login <your-handle>
maur search --tangled kline
maur search --github  kline
```

### Development & Self-Hosting

```sh
cabal build all
cabal test

# Self-host maur from its native KBUILD.kl (add --sandbox-rx=~/.ghcup if using ghcup)
maur inspect .
maur plan  . | kline check --bounded -
maur build .
```

## Documentation

- **[Primer](PRIMER.md):** progressive walkthrough from basic upgrades to `ledger.git` auditing, interactive sandbox debugging, and writing native `KBUILD.kl` recipes.
- **[Maintainer Workflows](WORKFLOWS.md):** copy-pasteable end-to-end playbooks for self-hosted repos, foreign `-bin` / `-src` packages, `.nvchecker.toml` bumps, migrating existing AUR packages, and day-2 maintenance across Tangled, GitHub, and AUR.
- **Manual page:** `man maur` ([doc/maur.1](doc/maur.1)) — complete CLI, flags, sandbox stages, `config.kl` keys, environment variables, and `ledger.git` schema.
- **Examples:** [config.kl.example](config.kl.example) and [KBUILD.kl](KBUILD.kl).

## License

Copyright 2026 Svilen Kozhuharov. Licensed under the [Apache License, Version 2.0](LICENSE).
