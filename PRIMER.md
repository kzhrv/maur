# The `maur` Primer

> *What happens when you stop building monolithic `libalpm` AUR helpers that run untrusted `PKGBUILD` shell scripts directly in your `$HOME`, and instead compile every package workflow into verifiable, rootlessly sandboxed `kline` continuations?*

This primer explains **why `maur` exists**, how it layers cleanly on top of [`kline`](https://tangled.org/kzhrv.tngl.sh/kline) without `libalpm` or `fakeroot`, and walks progressively from everyday `pacman`-style upgrades to inspecting executable `plan.kl` assemblies, boiling-frog diff auditing in `ledger.git`, interactive `pivot_root` + `seccomp_unotify` debugging, and writing native `KBUILD.kl` recipes.

---

## 1. Rationale: Why Another AUR Helper?

Traditional AUR helpers (`yay`, `paru`, `aurutils` wrappers) were built in an era where running `makepkg` directly as your desktop user was the only practical option. That architecture carries four structural weaknesses:

1. **Monolithic `libalpm` coupling:** linking directly against `libalpm` breaks on every `pacman` ABI bump and duplicates transaction/dependency logic that `pacman` and `vercmp` already implement.
2. **Ambient authority during builds:** invoking `makepkg` directly executes untrusted `PKGBUILD` shell functions (`prepare()`, `build()`, `check()`, `package()`) with live network access and full visibility into your `$HOME` (`~/.ssh`, `~/.gnupg`, `~/.aws`, browser profiles, `/run/user/$UID`, hardware `/dev/*`), relying on `LD_PRELOAD` `fakeroot` hacks for root ownership.
3. **Weak, ephemeral diff review:** reviewing diffs straight out of a mutable cache directory leaves a TOCTOU window between review and build, drowns real changes in `.SRCINFO` churn, and discards history—making slow, multi-commit *"boiling-frog"* compromises easy to miss.
4. **Black-box sandbox failures:** when a restricted build fails, you are forced to choose between disabling the sandbox altogether or guessing blindly at which path, cache, or syscall was denied.

### The Layered Architecture (`kline` → `maur`)

`maur` solves all four problems by **not** reinventing a shell, sandbox runtime, or debugger. Instead, it separates concerns cleanly into tiers:

- **Tier 1 — `kline` + Linux kernel primitives:** phase-indexed delimited continuations (`Kline`), static security & FD typestate (`Kline.Typestate`), static capability verification & semantic diffing (`Kline.Backend.Verify`), rootless namespaces (`ns.unshare`, `ns.pivot_root`, `ns.proc`, `ns.remount_ro`), Landlock, composable cBPF seccomp (`profile=hardened` + custom `deny=[...]`), cold-path `seccomp_unotify` auditing, an interactive transactional-scope REPL (`kline repl`), and an op-level continuation stepper (`kline step --ops`).
- **Tier 3 — `maur` (Arch/AUR domain orchestrator):** speaks AUR RPC v5, parses `.SRCINFO`/`PKGBUILD` and native `KBUILD.kl` statically without running shell code, compiles every build into a canonical multi-entry **`plan.kl`** (`maur.plan/v1`), derives step capabilities and `plan_delta` directly from `kline`'s `Verify` backend, enforces 2-checkpoint review/build attestations in **`ledger.git`**, delegates system DB transactions strictly to **`pacman`**, and delegates sandboxing, auditing, interactive shells, and op-level debugging directly to **`kline`**.

---

## 2. Four Core Guarantees

1. **Delegates to `pacman`, packs without `fakeroot`:** `pacman` and `vercmp` own the system package database (no `libalpm` linkage). Root-owned `.pkg.tar.zst` archives are produced natively inside an unprivileged user namespace (`map_root=true`) plus `bsdtar --uid 0 --gid 0`.
2. **Plan-before-Run (`plan.kl`):** every package—whether legacy `PKGBUILD` or native `KBUILD.kl`—lowers into a parseable, round-trippable multi-entry `kline` module (`fetch` → `review` → `download` → `verify` → `extract` → `prepare` → `build` → `check` → `package` → `tidy` → `pack` → `install`) verifiable with `kline check --bounded -` and `kline verify`.
3. **Approve-Only 2-Checkpoint `ledger.git`:** approved source reviews commit to `pkg/<base>` (Checkpoint 1: `review.json`, `plan.kl`, bounded file `snapshot/`, `diff.patch`, external reviewer `attestations/`); completed builds commit to `builds/<base>` (Checkpoint 2: `build.json`, executed `plan.kl`, per-package `.PKGINFO` + `.MTREE`, risk flags). Declined reviews and failed builds never pollute the ledger.
4. **Transparent, Least-Privilege Debugging:** when a strict offline build fails, `seccomp_unotify` captures the exact kernel denial (`connect()` target or blocked syscall), `maur` suggests minimal grants persisted per-package in `$XDG_STATE_HOME/maur/caps/<base>.kl`, and `maur shell` / `--step` (`[d]ebug`, `[o]ps`) let you inspect the exact sandbox live.

---

## 3. Progressive Walkthrough (Simple to Advanced)

Every command and config snippet below reflects real `maur` behavior.

---

### Level 1: Everyday Pacman-Style Usage

Bare `maur` upgrades official repositories (`sudo pacman -Syu`) first—preventing partial upgrades—then checks and builds outdated AUR packages in topological dependency order:

```sh
# Full system + AUR upgrade (same as `maur upgrade` or `maur -Syu`)
maur

# Force sync database refresh + full upgrade
maur -Syyu

# AUR-only upgrade, also probing floating *-git VCS packages
maur -Sua --devel

# Preview what would be upgraded without touching disk or packages
maur -Sua --devel --dry-run

# Install a mix of official repo and AUR packages
maur -S ripgrep yay
maur install --allow-net-build some-go-pkg

# Search & info (concurrent live AUR + Tangled + GitHub; -Ss/-Si also include official repos)
maur -Ss neovim
maur -Si yay
maur search ripgrep

# Dynamic shell tab completion (bash / zsh / fish — <10ms, strictly zero network during <TAB>)
maur completions fish > ~/.config/fish/completions/maur.fish
maur completions zsh  > ~/.zsh/completions/_maur
maur completions bash > ~/.local/share/bash-completion/completions/maur
maur index refresh                       # caches official repos + AUR packages.gz (ETag conditional)
maur index refresh --tangled             # optional bounded Tangled Bobbin seed (default 5 pages)
maur index status                        # inspect live & cached completion index counts/ages

# Read-only and mutating pacman pass-throughs
maur -Qm
maur -Qi yay
maur -Rns old-pkg

# Check updates and clean build artifacts (keeps git clones, caps/, and ledger.git)
maur checkupdates --devel
maur clean --dry-run
maur clean
```

**What happens behind the scenes on `maur -S yay`:**
1. Resolves official vs. AUR dependencies in one pass (`pacman -T` / `pacman -Sp` + AUR RPC v5).
2. Fetches AUR git repos inside the `fetch` sandbox (advisory `flock`, `pidfd` timeout, Landlock writes restricted to `$XDG_CACHE_HOME/maur/packages`).
3. Runs a unified native batch review across all changed AUR repos before installing any dependency or running a single line of `PKGBUILD`.
4. Installs required official repo `makedepends`/`depends` once via `sudo pacman -S`.
5. Compiles and executes each AUR package's `plan.kl` step-by-step in rootless sandboxes, records the Checkpoint 2 build receipt in `ledger.git`, and installs the verified archive via `sudo pacman -U --needed`.

---

### Level 2: Inspecting Before Running (`maur inspect`, `maur plan`, `kline check`)

Before building anything—either an AUR package or a local directory—you can inspect metadata **statically (without running shell code)** and inspect the exact `kline` continuation assembly that will run:

```sh
# Static metadata inspection (local dir, AUR, Tangled, or GitHub — zero execution)
maur inspect .
maur inspect aur/bb-desktop-bin
maur inspect kzhrv.tngl.sh/kline
maur inspect gh:kzhrv/kline

# Emit canonical executable multi-entry plan.kl and statically verify it with kline
maur plan yay | kline check --bounded -
maur plan gh:kzhrv/kline | kline check --bounded -

# Extract a single step's static capability manifest via kline's Verify backend
maur plan yay | kline verify --entry=build -

# List every generated step in exact execution order
maur plan yay | kline entries -

# Extract static plan metadata (step_caps, step_sha256, steps) as JSON
maur plan yay | kline meta -
```

A compiled `plan.kl` (`schema = "maur.plan/v1"`) is not a lossy summary—it **is** the exact executable `kline` module:

```text
meta {
  base        = "hello-demo"
  recipe_kind = "PKGBUILD"
  schema      = "maur.plan/v1"
  step_caps   = {
    build    = ["pivot_root", "net:none", "rx:/usr", "rw:$WORKDIR"]
    download = ["pivot_root", "net:online", "rx:/usr", "rw:$WORKDIR"]
    extract  = ["pivot_root", "net:none", "rx:/usr", "rw:$WORKDIR"]
    pack     = ["pivot_root", "map_root", "net:none", "rx:/usr", "rw:$WORKDIR"]
    package  = ["pivot_root", "map_root", "net:none", "rx:/usr", "rw:$WORKDIR"]
    prepare  = ["pivot_root", "net:online", "rx:/usr", "rw:$WORKDIR"]
    tidy     = ["pivot_root", "map_root", "net:none", "rx:/usr", "rw:$WORKDIR"]
    verify   = ["pivot_root", "net:none", "rx:/usr", "rw:$WORKDIR"]
  }
  steps = ["fetch", "review", "download", "verify", "extract", "prepare", "build", "package", "tidy", "pack"]
  version = "1.0.0-1"
}

entry download { ... }   # native curl/git only (online, no toolchains)
entry verify   { ... }   # native sha256sum via sealed memfd stdin (offline net:none)
entry extract  { ... }   # native bsdtar/git checkout into src/ (offline net:none)
entry build    { ... }   # rootless pivot_root + Landlock net:none + hardened seccomp
entry package  { ... }   # offline map_root=true (native uid=0/gid=0)
entry tidy     { ... }   # libmakepkg tidy_install + lint_package (minimal /usr + workDir)
entry pack     { ... }   # .PKGINFO/.BUILDINFO/.MTREE + root-owned bsdtar archive
```

Because `plan.kl` is pure `kline` assembly—and `step_caps` is derived directly from `kline`'s `Kline.Backend.Verify` backend (including surfacing `host_proc` explicitly if `pid_ns = false` is ever configured)—you can also save, verify, diff, or step through it standalone with `kline`:

```sh
maur plan . > /tmp/pkg-plan.kl
kline check --bounded /tmp/pkg-plan.kl
kline verify --entry=build /tmp/pkg-plan.kl
kline step /tmp/pkg-plan.kl
```

---

### Level 3: Declarative Configuration & Opt-In Shared Build Caches (`config.kl`)

`maur` reads `~/.config/maur/config.kl` (or `$XDG_CONFIG_HOME/maur/config.kl`). The file accepts **only static `meta { ... }` blocks**—any executable statement is statically rejected at parse time!

```text
# ~/.config/maur/config.kl
meta {
  sudo            = "sudo"
  pager           = "less -RX"
  color           = "auto"        # "auto" | "always" | "never"
  devel           = false
  run_check       = true
  import_pgp_keys = false
  clean_build     = false

  # Pre-install artifact review gate after `pack`:
  #   "on-drift" (default) | "always" | "never"
  review_artifact = "on-drift"

  # Keep builds strictly offline by default; whitelist packages whose upstream
  # build() downloads modules (supports glob patterns like "*-bin" or "go-*").
  offline_build   = true
  pivot_root      = true
  pid_ns          = true          # isolate PID namespace + mount private /proc (auto-reaps orphans)
  allow_net_build = ["yay"]

  # Optional extra Linux syscalls denied on top of kline's hardened seccomp profile:
  # seccomp_deny  = ["clone3", "pkey_alloc"]

  # Extra host toolchain paths bound into Landlock (supports ~/...)
  sandbox_rx      = ["~/.ghcup"]
  sandbox_ro      = []

  # Opt-in shared build caches selectively bind-mounted into isolated HOME:
  # - ccache_dir is rw in both prepare and build
  # - gomodcache, cargo_home, rustup_home are rw in prepare and READ-ONLY in offline build
  ccache_dir      = "~/.cache/ccache"
  gomodcache      = "~/go/pkg/mod"
  cargo_home      = "~/.cargo"
  rustup_home     = "~/.rustup"

  nofile_limit    = 4096
  fetch_timeout_s = 120
}
```

Precedence is strictly **built-in defaults < `config.kl` < environment variables (`MAUR_*`, `NO_COLOR`) < CLI flags**, and per-package overrides in `$XDG_STATE_HOME/maur/caps/<pkgbase>.kl` layer cleanly on top. Inspect the fully resolved settings at any time:

```sh
maur config
```

**Automatic `/opt/<subdir>` toolchain derivation:**
You don't need to whitelist `/opt` globally for packages that depend on ROCm, CUDA, or JDKs. Before compiling `plan.kl`, `maur` walks the package's `depends`/`makedepends` via `pacman -Qi` and binds **only** the specific `/opt/<subdir>` directories owned by those dependencies read-only + executable into the `pivot_root` rootfs—leaving unrelated `/opt/*` trees `ENOENT`. For unmanaged user toolchains (like `~/.ghcup`), pass `--sandbox-rx=~/.ghcup` or add it to `config.kl` / `caps/<pkg>.kl`.

---

### Level 4: Hardened Batch Review, External Reviewers & Boiling-Frog Defense (`ledger.git`)

Every AUR build passes through **Checkpoint 1 (`review`)** before touching sources or dependencies:

```sh
# Review a single package explicitly (or re-inspect an already reviewed one)
maur review yay
maur review --force-review yay

# Read-only historical replay (does NOT modify watermarks or ledger.git)
maur review --since=HEAD~1 yay

# List current approved commit watermarks
maur review --list
```

**What `maur review` hardens automatically:**
- Runs `git` with `core.hooksPath=/dev/null`, `core.fsmonitor=false`, `diff.external=`, `core.attributesFile=/dev/null`, `--no-ext-diff --no-textconv --no-renames --full-index --color=never` so a malicious repo's `.gitattributes` or hooks can never execute during diff generation.
- Hides raw `.SRCINFO` diff noise while summarizing compact `dep_delta` (`+depend`, `-makedepend`), `validpgpkeys` changes, and **`plan_delta`** (combining `step_caps` diffs with full semantic `Kline.Backend.Verify` diffing across both `PKGBUILD` and native `KBUILD.kl` entries—catching `pid_ns` removal, per-syscall `seccomp_deny` removal, Landlock/cap widening, new host paths, or unbounded `repeat` loops).
- Computes pre-review and post-review SHA-256 **TOCTOU snapshots** over every tracked file (including `.SRCINFO` and executable mode bits) and rejects unmerged entries, submodules, parent symlinks, FIFOs, and device nodes.

#### Wiring External Diff Reviewers (e.g. `aur-diff-check` / Jev)

Add a `reviewer` (or `reviewers = [...]`) command in `~/.config/maur/config.kl`—`maur` executes it directly without a shell, feeds raw unified diff bytes on stdin, parses JSON (`aur-diff-check --format=json` or `maur.attest/v1`) on stdout, and caches verified results in `ledger.git` (`refs/maur/diff/<pkg>/<diff_sha256>`) for O(1) retry deduplication:

```text
meta {
  reviewer = "~/.local/bin/aur-diff-check --format=json --api-key-file ~/.config/aur-diff-check/openrouter.key --model typesafe/jev-1.14"
}
```

The interactive prompt is **3-tier fail-closed**:
- `[Y/n/d]` — only when all changed diffs pass with `nothing > 50%` **and** zero `plan_delta` capability widenings.
- `[y/N/d]` — whenever manual review is advised, no external reviewer is configured, or `plan_delta` widens capabilities (even if an external reviewer scored high!).
- Literal `proceed unchecked` — required whenever a configured reviewer fails or times out (and `--noconfirm` always refuses unreviewed diffs or drift).

#### Two-Checkpoint `ledger.git` & Boiling-Frog Diffs

Every approved review commits to `refs/heads/pkg/<pkgbase>` (carrying `review.json`, `plan.kl`, bounded `snapshot/`, `diff.patch`, and `attestations/*.json`), and every completed build commits to `refs/heads/builds/<pkgbase>` (carrying `build.json`, executed `plan.kl`, and per-package `.PKGINFO` + `.MTREE`):

```sh
# Inspect linear approval history (add -p for diffs, --plan for stored plan.kl)
maur review --history yay
maur review --history -p --plan yay

# Inspect Checkpoint 2 build receipts (step traces, seccomp denials, archive risk flags)
maur review --history --builds yay

# Boiling-frog defense: collapsed net diff across the last 5 approvals
# (computed purely from ledger.git snapshot/ — works even after `maur clean --all`!)
maur review --window 5 yay

# Collapsed net diff since your baseline audit anchor (and move anchor after re-auditing)
maur review --from-anchor yay
maur review --anchor yay

# When piped, --window / --from-anchor emit pure unified git diff bytes!
maur review --window 5 yay | diffstat
maur review --from-anchor yay | aur-diff-check --format=json

# Clear mutable watermarks (ledger.git history is NEVER mutated or deleted)
maur review --reset yay
```

---

### Level 5: Deep Inside the Rootless `pivot_root` + Landlock + Seccomp Sandbox

Rather than running one monolithic privileged-looking `makepkg` invocation, `maur` splits standard `PKGBUILD` recipes into tightly bounded stages—each with only the minimum capabilities it needs:

| Stage | Network | `map_root` | Key Sandbox Guarantees |
|---|---|---|---|
| **`fetch`** | Online (HTTPS/SSH/DNS) | `false` | Advisory `flock` (FD 9) + `fd.close 10..` FD scrub (statically verified by `kline` FD typestate), `subreaper` + `pdeathsig TERM`, `pidfd` timeout, Landlock writes strictly inside cache + `/tmp` |
| **`download`** | Online (`curl`/`git`) | `false` | Direct `kline` assembly (no bash, no `/opt/*` toolchains or shared caches), PID-1 private `/proc` |
| **`verify`** | **Offline** (`net:none`) | `false` | Direct checksum verification via kernel-sealed `memfd` stdin, PID-1 private `/proc` |
| **`extract`** | **Offline** (`net:none`) | `false` | Direct `bsdtar` / `git` checkout into `src/`, PID-1 private `/proc` |
| **`prepare`** | Online | `false` | `pivot_root` minimal RO rootfs + PID-1 private `/proc` (`pid_ns = true`), dependency `/opt/*`, single-file `resolv.conf` (no `/run/user/*`), public-only GPG keyring, `rw` shared caches |
| **`build` / `check`** | **Offline** (`net:none`) | `false` | `pivot_root` minimal RO rootfs (host `/home`, `/root`, `/run`, `/dev/dri`, unrelated `/opt/*` are **`ENOENT`**) + PID-1 private `/proc` (auto-reaps all orphan build children on exit), `ro` shared caches (except `ccache`), `cap_drop all`, Landlock + hardened/custom `seccomp_deny` supervised via `seccomp_unotify` (`connect`/`bind`/`sendto` + syscalls) |
| **`package`** | **Offline** (`net:none`) | **`true`** | Runs `package()` / split `package_<subpkg>()` with native kernel `uid=0/gid=0` (no `fakeroot`) + PID-1 private `/proc` |
| **`tidy`** | **Offline** (`net:none`) | **`true`** | Runs Arch's `/usr/share/makepkg/tidy.sh` + `lint_package.sh` in minimal `/usr` + `workDir` (no `/opt/*` or caches) + PID-1 private `/proc` |
| **`pack`** | **Offline** (`net:none`) | **`true`** | Generates `.PKGINFO`, `.BUILDINFO` (`buildtool = maur`), `.MTREE`, and root-owned `bsdtar` archive without running any `PKGBUILD` code + PID-1 private `/proc` |

#### Checkpoint 2: Pre-Install Artifact Gate (`review_artifact`)

Before `sudo pacman -U` touches your system, `maur` hashes each built `.pkg.tar.*`, extracts `.PKGINFO` and decompressed `.MTREE`, and flags:
- SUID/SGID files (`mode=4xxx` / `2xxx` / `6xxx`)
- `.INSTALL` scriptlets
- Privileged `/etc/*` paths (`/etc/sudoers`, `/etc/pam.d/`, `/etc/polkit-1/`, `/etc/cron*`)
- Systemd units (`/usr/lib/systemd/system/*.{service,timer,socket,path}`)
- Cross-version `.MTREE` file additions/removals compared to the previous `builds/<pkg>` receipt
- Any mid-build capability grants applied during `--step`

Under the default `review_artifact = "on-drift"`, routine clean rebuilds proceed automatically while any risk-flag or capability drift pauses for explicit confirmation before install.

---

### Level 6: Interactive Debugging, `seccomp_unotify` Denial Reports, Live Grants & Op-Level Stepping

When a strict offline sandbox blocks a build, `maur` gives you **three complementary debugging workflows**—all powered directly by `kline`:

#### A. Audited Step-Through with Live Capability Recovery (`maur build --step`)

```text
$ maur build --step my-rust-pkg
==> [4/8] build — Run PKGBUILD build() via libmakepkg (offline, map_root=false)
    caps   : [pivot_root, net:none, rx:/usr, rw:$WORKDIR]
    sha256 : 9a1f3c2d88e1
  Step [build]: [R]un / [v]iew / [d]ebug / [o]ps / [s]kip / [q]uit? r
  !! Step 'build' failed (exit 101).
  ==> Capability denial report for step 'build':
    [kernel] net:none blocked connect 151.101.1.195:443 (comm=cargo)
    -> Suggested grant: +cargo  (host ~/.cargo exists; bind read-only Cargo crate cache into sandbox)
    -> Suggested grant: +net    (allow network during build if this package fetches dependencies during build())
  Recovery: [a]pply '+cargo' | [r]etry | [d]ebug | [o]ps | [v]iew | [s]kip | [q]uit | grant: +net +rustup +cargo +ccache +gomod '+rx <path>' '+ro <path>'
  Action for failed step [build]: a
  -> Persisted grant in ~/.local/state/maur/caps/my-rust-pkg.kl
     + step build cap: ro:cargo
  -> Step build succeeded.
```

Look what just happened with **one keystroke (`a`)**:
1. Cold-path `seccomp_unotify` caught the exact kernel denial (`connect 151.101.1.195:443` by `cargo`) without relaxing enforcement.
2. `maur` detected your host `~/.cargo` cache and suggested the least-privilege grant (`+cargo`, read-only in offline build!) before `+net`.
3. Pressing `a` (or typing `+rustup`, `+gomod`, `+ccache`, `+net`, `+rx ~/.ghcup`, `+ro /some/path`) persisted the override in `$XDG_STATE_HOME/maur/caps/my-rust-pkg.kl`, recompiled `plan.kl`, printed the `plan_delta`, retried **only** `build`, and recorded the grant + denial trace in Checkpoint 2 (`builds/my-rust-pkg`).

#### B. Interactive Sandbox Shell (`maur shell` or `[d]ebug` in `--step`)

Drop directly into any package's exact `pivot_root` + Landlock + seccomp sandbox interactively—either live or reconstructed from a historical `ledger.git` entry:

```sh
# Enter a package's live build sandbox (defaults to entry `build`)
maur shell yay
maur shell . build                       # local KBUILD.kl or PKGBUILD directory

# Inspect an archived plan.kl straight from ledger.git
maur shell --from-ledger yay build
maur shell --from-build  yay package
```

Inside `maur shell`, you have `kline`'s full interactive REPL (kind-aware Tab completion, `Ctrl-R` history, POSIX job control, live `SecState` + FD badge including `ns:pid`, `map_root`, and `lock:fdN`, `:verify`, `:plan --hash|--diff`, and `:step`):

```text
==> Interactive kline sandbox shell for yay [entry build] (:step [--ops], :verify, :plan [--hash|--diff], :audit <cmd>, :export, scope show, :quit to return)
kline[yay:build|nnp+ll+net:none+sc+pivot+ns:mnt,pid,net,uts]:/home/alice/.cache/maur/packages/yay> ls /
bin  dev  etc  home  lib  lib64  proc  tmp  usr  var
kline[yay:build|nnp+ll+net:none+sc+pivot+ns:mnt,pid,net,uts]:/...> ls /home/alice/.ssh
ls: cannot access '/home/alice/.ssh': No such file or directory
kline[yay:build|nnp+ll+net:none+sc+pivot+ns:mnt,pid,net,uts]:/...> :verify
kline[yay:build|nnp+ll+net:none+sc+pivot+ns:mnt,pid,net,uts]:/...> :plan --diff build package
kline[yay:build|nnp+ll+net:none+sc+pivot+ns:mnt,pid,net,uts]:/...> :audit go build ./...
kline[yay:build|nnp+ll+net:none+sc+pivot+ns:mnt,pid,net,uts]:/...> :entries
kline[yay:build|nnp+ll+net:none+sc+pivot+ns:mnt,pid,net,uts]:/...> :export repro.kl
kline[yay:build|nnp+ll+net:none+sc+pivot+ns:mnt,pid,net,uts]:/...> :quit
```

#### C. Op-Level Continuation Stepping (`[o]ps` in `--step` or `:step --ops` in `maur shell`)

Need to debug *why* a mount, Landlock rule, or seccomp filter inside a compiled `plan.kl` entry is misbehaving? Press **`o`** at any `--step` prompt (or run `:step --ops build` inside `maur shell`). `maur` delegates directly to `kline`'s op-level continuation debugger so you can step through `ns.tmpfs`, `ns.bind_ro`, `ns.proc`, `ns.pivot_root`, `sec.landlock`, and `sec.seccomp` **one kernel operation at a time** and drop into `[d]ebug` *between* any two transitions:

```text
  Step [build]: [R]un / [v]iew / [d]ebug / [o]ps / [s]kip / [q]uit? o
[1/25] env.set MAUR_STAGE build
Op [1/25]: [S]tep / [c]ontinue / [d]ebug / [v]iew / [k]ip / [q]uit?
...
[18/25] ns.proc /mnt/proc  [ns:mnt,pid,net,uts]
Op [18/25]: [S]tep / [c]ontinue / [d]ebug / [v]iew / [k]ip / [q]uit?
[19/25] ns.pivot_root /mnt  [ns:mnt,pid,net,uts]
Op [19/25]: [S]tep / [c]ontinue / [d]ebug / [v]iew / [k]ip / [q]uit?
  -> sec: [pivot+ns:mnt,pid,net,uts]
[20/25] ns.remount_ro /  [pivot+ns:mnt,pid,net,uts]
Op [20/25]: [S]tep / [c]ontinue / [d]ebug / [v]iew / [k]ip / [q]uit? d
kline debug shell [step:build before op 20/25] (:quit or Ctrl-D to return)
kline[step:build|pivot+ns:mnt,pid,net,uts]:/> ls /opt
kline[step:build|pivot+ns:mnt,pid,net,uts]:/> :quit
Op [20/25]: [S]tep / [c]ontinue / [d]ebug / [v]iew / [k]ip / [q]uit? c
```

---

### Level 7: Writing Native `KBUILD.kl` Recipes

While `maur` works seamlessly on every existing AUR `PKGBUILD`, you can also author clean, statically checked, declarative **`KBUILD.kl`** recipes without `.SRCINFO`, Bash quoting traps, or `fakeroot`.

#### Minimal `KBUILD.kl` (Automatic Fetch/Verify/Extract + `maur pack`)

When `KBUILD.kl` declares `meta.sources` and `meta.sha256sums` without a manual `entry prepare`, `maur` synthesizes `download` (online `curl`), `verify` (offline sealed `memfd` `sha256sum`), and `extract` (offline `bsdtar` / symlink respecting optional `noextract`) into `.kbuild/src`. `meta { ... }` also supports `optdepends`, `provides`, `conflicts`, `replaces`, `noextract`, `feedback_uri`, and `feedback_title`:

```text
meta {
  name        = "hello-tool"
  version     = "1.0.0"
  release     = 1
  description = "Small CLI tool built natively with kline + maur"
  url         = "https://example.org/hello-tool"
  arch        = ["x86_64"]
  license     = ["Apache-2.0"]
  depends     = ["glibc"]
  makedepends = ["gcc"]
  provides    = ["hello-tool=1.0.0"]
  sources     = ["https://example.org/hello-tool-1.0.0.tar.gz"]
  sha256sums  = ["e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"]
}

entry build {
  let {
    WORK   = env.get MAUR_WORKDIR default="."
    PKGDIR = capture { mktemp -d }
  }
  defer { rm -rf $PKGDIR }

  fs.cd "$WORK/.kbuild/src/hello-tool-1.0.0"
  run cc -O2 -o hello main.c
  run install -Dm755 hello "$PKGDIR/usr/bin/hello"

  # Generates .PKGINFO + .MTREE (UTF-8-safe) from static meta and packs root-owned .pkg.tar.zst
  maur pack $WORK $PKGDIR
}

entry check {
  let { WORK = env.get MAUR_WORKDIR default="." }
  "$WORK/.kbuild/src/hello-tool-1.0.0/hello" --version
}
```

#### Self-Hosting Two-Stage `KBUILD.kl` (`maur` Building Itself)

`maur`'s own repository ships a complete two-stage [KBUILD.kl](KBUILD.kl) using `kline`'s in-process `fs.*` primitives (`fs.mkdir`, `fs.is_dir`, `fs.write ... atomic=true`) and parameterized `def` helpers (`def gen_comp $shell $dir $file { ... }`) with zero `/bin/sh` wrappers:
1. `entry prepare` (online `prepareSandbox`): fetches the pinned `kline` `v0.2.1` commit from Tangled and atomically writes offline `.kbuild/cabal.project` + `.kbuild/cabal.config` via `fs.write ... atomic=true`.
2. `entry build` (strictly offline `buildSandbox`): runs `cabal build --offline`, stages binary + docs + manpage + bash/zsh/fish completions (via parameterized `def gen_comp`), atomically writes `.PKGINFO` (reading `PACKAGER` from env with fallback `"Unknown Packager"`), sets `env.unset LC_ALL` + `LANG=C` + `LC_CTYPE=C.UTF-8` + `LC_COLLATE=C` (preserving Unicode filenames cleanly), emits `.MTREE` (enabling Checkpoint 2 SUID/artifact diffing), and packs a root-owned `maur-0.2.3.0-1-x86_64.pkg.tar.zst` via `bsdtar --uid 0 --gid 0 | zstd`.
3. `entry check` (offline `buildSandbox`): runs `cabal test --offline` automatically (unless `--no-check`).

> **Tip for binary/AppImage packages:** avoid executing untrusted upstream `--appimage-extract` stubs at build time — compute the Type-2 SquashFS offset from `readelf -h` (`e_shoff + e_shentsize * e_shnum`) and extract directly with `unsquashfs -q -n -o $OFFSET` inside strictly offline `entry build`.

Try the full local workflow right inside the `maur` repo:

```sh
maur inspect .                                 # static metadata summary
maur plan --sandbox-rx=~/.ghcup . | kline check --bounded -
maur shell --sandbox-rx=~/.ghcup . build       # poke around the exact offline sandbox
maur build --sandbox-rx=~/.ghcup --step .      # step interactively through prepare/build/check
maur build --sandbox-rx=~/.ghcup --install .   # build & install via sudo pacman -U
```

---

### Level 8: Multi-Forge Discovery, Provenance & Synchronized Publishing (AUR, Tangled & GitHub)

`maur` treats **AUR (`aurweb`)**, **Tangled (`ATProto` + `knot`)**, and **GitHub** on equal footing for both consumers and maintainers.

#### Consumer Workflows Across All Three Forges

```sh
# Zero-execution remote inspection (no cloning, no shell execution — works anonymously):
maur inspect aur/bb-desktop-bin
maur inspect kzhrv.tngl.sh/kline
maur inspect gh:kzhrv/kline
maur inspect github/kzhrv/aur-diff-check
maur inspect https://github.com/kzhrv/kline@v0.2.1

# Search across forges (or enable sources = ["aur", "tangled", "github"] in config.kl):
maur search --aur     bb-desktop
maur search --tangled kline                    # requires `maur auth login <handle>`
maur search --github  kline                    # code search with GH_TOKEN/gh; repo search anonymously

# Plan, clone, build, or install from any forge:
maur plan gh:kzhrv/kline | kline check --bounded -
maur -G   kzhrv.tngl.sh/kline
maur -S   kzhrv.tngl.sh/kline
maur -S   gh:kzhrv/aur-diff-check

# Cross-forge canonical feedback (follows feedback_uri from KBUILD.kl or PKGBUILD xdata):
maur feedback list kzhrv.tngl.sh/kline
maur feedback list aur/bb-desktop-bin
maur feedback list gh:kzhrv/kline
```

#### Permanent Provenance & Anti-Takeover Protection (`bindings.json`)

When you install from Tangled or GitHub, `maur` records permanent provenance in `$XDG_STATE_HOME/maur/bindings.json` (only after `pacman -U` exits `0`) and in `ledger.git`:
- **Tangled:** immutable `repo_did`, `owner_did`, and `knot_host` (verified two-sided against ATProto PLC/PDS).
- **GitHub:** immutable numeric `github_repo_id` and `github_owner_id` (detects repository swaps and ownership transfers even if `owner/repo` keeps the same URL).
- Any owner/repo ID change or provider switch is flagged as `provenance_drift` / `provider_switch`, forcing manual `TierDefaultNo` review even when an external reviewer reports high confidence.

```sh
maur sources list                              # show bound Tangled/GitHub packages & commits
maur sources verify                            # re-check DIDs, repo_id/owner_id & updates live
maur sources prune                             # remove bindings for packages uninstalled via pacman -R
maur checkupdates --tangled                    # check updates for bound Tangled packages
maur checkupdates --github                     # check updates & provenance drift for bound GitHub packages
```

#### Maintainer Workflows: Upstream Bumping (`maur bump`), Dual Recipes & Synchronized `maur push`

> For complete copy-pasteable maintainer playbooks — self-hosted repos, foreign `-bin` AppImages, foreign `-src` / `#commit=` packages, migrating existing AUR packages, and day-2 maintenance — see **[WORKFLOWS.md](WORKFLOWS.md)**.

A package repository can ship `KBUILD.kl` alone, `PKGBUILD`+`.SRCINFO` alone, or **both together** (for flat AUR + Tangled repos). When a `KBUILD.kl` defines `entry package` (staging files into `$MAUR_PKGDIR`), `maur` synthesizes the entire `pack` step automatically (`.PKGINFO` + `LC_CTYPE=C.UTF-8` + `.MTREE` + root-owned `.pkg.tar.zst` + `.maur-packagelist`) **and** can compile `KBUILD.kl` directly into an idiomatic `PKGBUILD` + `.SRCINFO` via `maur export` — eliminating both archive boilerplate and dual-recipe drift.

```sh
# Generate (or verify) PKGBUILD + .SRCINFO from KBUILD.kl as the single source of truth:
maur export --stdout                           # preview generated PKGBUILD
maur export                                    # write validated PKGBUILD + .SRCINFO
maur export --check                            # fail if PKGBUILD/.SRCINFO drifted from KBUILD.kl
```

Add a standard `.nvchecker.toml` (explicitly allowed by `aurweb` and compatible with `nvchecker` / `pkgctl version check`) to enable automated upstream version discovery across **GitHub**, **Tangled**, and **Git** for both binary and source recipes:

```toml
[bb-desktop-bin]
source = "github"                 # or "tangled" / "git"
github = "get-bb/bb"              # or tangled = "owner/slug", git = "https://..."
use_max_release = true            # or use_max_tag = true / use_latest_release = true
include_regex = 'desktop-v[0-9]+\.[0-9]+\.[0-9]+'
prefix = "desktop-v"
```

```sh
# Check upstream vs local version without modifying files:
maur bump --check

# Preview planned version, tag, commit OID, and source rewrites:
maur bump --dry-run

# Discover latest upstream release (or bump to an explicit version), download into
# $XDG_CACHE_HOME/maur/bump/<pkg>/, verify GitHub assets[].digest / Tangled CIDv1
# SHA-256 digests, rewrite KBUILD.kl + PKGBUILD + .SRCINFO atomically, and verify
# kline check --bounded, bash -n, pure offline checksum verification, and dual-recipe parity
# (zero host `makepkg` calls: pure Haskell for exported PKGBUILDs, read-only `srcinfoSandbox` for hand-written PKGBUILDs):
maur bump
maur bump 0.53.0
maur bump --force                              # refresh checksums or allow downgrade/prerelease
```

```sh
# Scaffold a multi-forge package repository:
maur init my-pkg --aur --github                # Tangled origin + GitHub mirror + AUR SSH remote
maur init my-pkg --local-only --aur --github=alice/my-pkg

# Check sync state across all configured remotes + aurweb tree readiness:
maur push --status

# Run all pre-push checks and preview the exact refspecs without pushing:
maur push --dry-run --tags

# Sync-push to ALL configured forge remotes (origin, github, aur; excludes `upstream`):
maur push
maur push --tags                               # pushes tags to Tangled + GitHub; skips tags on AUR
maur push --only aur                           # target one remote or forge kind (tangled, github, aur)
maur push --regen-srcinfo                      # regenerates .SRCINFO and refuses push until committed
```

Before touching any remote, `maur push` enforces **all-or-nothing gates**:
1. Clean git working tree, `kline check --bounded` + `Verify` on `KBUILD.kl`, fresh generated `PKGBUILD` (when exported) and fresh `.SRCINFO` (computed purely from `KBUILD.kl` or inside the read-only offline `srcinfoSandbox` for hand-written `PKGBUILD`s), zero dual-recipe parity drift, and `feedback_uri` repo-DID authority against the Tangled remote.
2. When targeting an `aur` remote: SSH transport (`ssh://aur@aur.archlinux.org/<pkg>.git`), root `PKGBUILD` + `.SRCINFO`, matching `pkgbase`, flat tree (zero subdirectories), blobs ≤ 250 KiB, allowed dotfiles only (`.SRCINFO`, `.gitignore`, `.nvchecker.toml`), always pushing `HEAD:master` and never pushing `refs/tags/*`.

---

## 4. Architecture, XDG Layout & CLI Quick Reference

### Module Map

| Module | Role |
|---|---|
| [Maur.Config](src/Maur/Config.hs) | Pure static `config.kl` / `caps/*.kl` loader, precedence merge, `SandboxPolicy` |
| [Maur.Source](src/Maur/Source.hs) / [Maur.Bindings](src/Maur/Bindings.hs) | Unified `SourceId` / `TargetRef` grammar (`aur/`, Tangled DID/handle, `gh:`/`github/`/`https://github.com/`) and atomic `bindings.json` provenance store |
| [Maur.SrcInfo](src/Maur/SrcInfo.hs) / [Maur.Recipe](src/Maur/Recipe.hs) / [Maur.Xdata](src/Maur/Xdata.hs) | Static `.SRCINFO` parser, unified `LegacyPkgbuild` / `NativeKbuild` model, lexical `PKGBUILD` `xdata`, dual-recipe parity verifier |
| [Maur.Aur](src/Maur/Aur.hs) / [Maur.Vcs](src/Maur/Vcs.hs) | AUR RPC v5 client, zero-exec `cgit` remote recipe inspection, `--devel` `git ls-remote` floating VCS prober |
| [Maur.Tangled](src/Maur/Tangled.hs) / [Maur.Github](src/Maur/Github.hs) | Tangled ATProto/knot bridge (`maur-tangled`) and pure-Haskell GitHub REST/raw consumer (`repo_id`/`owner_id` provenance, code/repo search) |
| [Maur.Forge](src/Maur/Forge.hs) | Multi-forge remote classifier (`ForgeTangled`/`ForgeGithub`/`ForgeAur`), `aurweb` tree policy gates, refspec/tag planner & sync status |
| [Maur.Bump](src/Maur/Bump.hs) | `.nvchecker.toml` parser (`github`/`tangled`/`git`), linear-time regex & Arch `vercmp`, GitHub/Tangled CIDv1 digest verification, and preservative `KBUILD.kl`/`PKGBUILD` rewriters |
| [Maur.Export](src/Maur/Export.hs) | Single-source-of-truth compiler lowering `KBUILD.kl` (`entry package`) to idiomatic `PKGBUILD` + `.SRCINFO` (fail-closed on sandbox primitives) |
| [Maur.Pacman](src/Maur/Pacman.hs) / [Maur.Graph](src/Maur/Graph.hs) | `pacman` / `vercmp` queries, unified multi-forge topological dependency solver, dependency `/opt/*` derivation |
| [Maur.Sandbox](src/Maur/Sandbox.hs) | Polymorphic `kline` `Prefix` sandboxes (`fetch`, `prepare`, `build`, `package`, `tidy`, `pack`, read-only `srcinfo`) with `pivot_root`, `pid_ns` + private `/proc`, Landlock & composable `seccomp_deny` |
| [Maur.Kbuild](src/Maur/Kbuild.hs) / [Maur.Pipeline](src/Maur/Pipeline.hs) | `KBUILD.kl` `autoPrepareProg`, UTF-8-safe `.MTREE` + `.pkg.tar.zst` `packArchiveProg`, and full stage pipelines |
| [Maur.Plan](src/Maur/Plan.hs) / [Maur.Crypto](src/Maur/Crypto.hs) | Canonical `plan.kl` compiler, `PKGBUILD` step splitter, `Kline.Backend.Verify`-backed `bsCaps` & semantic `plan_delta`, `kline`-backed SHA-256, `diagnoseStepFailure`, `--step` + delegation to `Kline.Repl`, `.MTREE` risk analysis |
| [Maur.Review](src/Maur/Review.hs) / [Maur.Ledger](src/Maur/Ledger.hs) | Hardened batch diff review, TOCTOU verification, external reviewers, 2-checkpoint `ledger.git` |
| [Maur.Cli](src/Maur/Cli.hs) / [Maur.Index](src/Maur/Index.hs) / [Maur.Completions](src/Maur/Completions.hs) | Pure CLI parser (subcommands + pacman flags), fast local completion index (`maur index` / `__complete`), and dynamic bash/zsh/fish completion generators |

### XDG Files Layout

| Path | Contents |
|---|---|
| `$XDG_CONFIG_HOME/maur/config.kl` | Pure static `meta { ... }` user configuration |
| `$XDG_CACHE_HOME/maur/index/` | Local completion index (`repos.txt`, `aur.txt`+`aur.etag`, passively recorded `tangled.txt` & `github.txt`) used strictly for zero-network `<TAB>` completion |
| `$XDG_CACHE_HOME/maur/packages/<base>` | Cached classic AUR git clones & build working directories |
| `$XDG_CACHE_HOME/maur/packages/{tangled,github}/` | Shared read-only git clones for Tangled and GitHub repositories |
| `$XDG_CACHE_HOME/maur/work/<sourceKey>` | Zero-TOCTOU materialized `git archive` build worktrees for Tangled/GitHub |
| `$XDG_CACHE_HOME/maur/bump/<pkgbase>` | Isolated download cache used by `maur bump` (keeps recipe git trees clean) |
| `$XDG_STATE_HOME/maur/bindings.json` | Installed Tangled (`did:plc:...`) & GitHub (`repo_id`/`owner_id`) provenance bindings |
| `$XDG_STATE_HOME/maur/tangled/accounts.json` | Isolated Tangled ATProto OAuth / app-password sessions |
| `$XDG_STATE_HOME/maur/caps/<sourceKey>.kl` | Per-package persisted capability overrides (manual or from `--step`) |
| `$XDG_STATE_HOME/maur/reviewed/<sourceKey>` | Mutable approved commit watermarks (cleared by `maur review --reset`) |
| `$XDG_STATE_HOME/maur/ledger.git` | Approve-only bare 2-checkpoint ledger (`pkg/<key>`, `builds/<key>`, `anchor/<key>`) |
| `$XDG_STATE_HOME/maur/vcs/<sourceKey>` | Persisted upstream commit SHAs for `--devel` packages |

### CLI Cheatsheet

```sh
maur                                         # official pacman -Syu + AUR/Tangled/GitHub upgrade
maur -Syu | -Syyu | -Sua [--devel] [--dry-run]
maur -S | install [flags] <ref...>           # official repo + AUR / Tangled / GitHub install
maur -Ss | search [--aur|--tangled|--github] <q...>
maur -Si | info <ref...>                     # metadata & verified provenance
maur -G  | get <ref> [dest]                  # clone AUR, Tangled, or GitHub repo locally
maur inspect <dir|aur/<p>|tangled|github>    # zero-execution static inspection + parity check
maur build [--install] [--step] <ref|dir>... # sandboxed build (add --step for interactive recovery)
maur plan  [flags] <ref|dir>                 # emit canonical executable plan.kl
maur shell [--from-ledger|--from-build] <ref|dir> [entry]
maur review [--force-review|--since=<rev>] <ref>
maur review --history [-p] [--plan] [--builds] <key>
maur review --window <N> <key> | --from-anchor <key> | --anchor <key>
maur auth login|status|switch|logout|setup-git
maur sources list|verify|prune               # inspect/verify bindings.json provenance
maur index [status|refresh [--aur|--tangled|--repos|--force]] # local completion index
maur vote [--dedup] <ref> | unvote <ref>
maur feedback [list|post|setup] <ref>        # cross-forge canonical feedback threads
maur init [<name>] [--here] [--aur] [--github[=<o/r>]] [--no-tangled] [--local-only]
maur pull [<ref>] [dest]
maur push [--to <r,...>|--only <r>] [--tags] [--status] [--dry-run] [--regen-srcinfo]
maur bump [<ver>] [--check] [--dry-run] [--force] [--dir <d>]
maur export [--check] [--stdout] [--dir <d>]
maur pack <recipe-dir> <staging-pkgdir> [out.pkg.tar.zst]
maur config | checkupdates [--devel] [--aur|--tangled|--github] | clean [--all] [--dry-run] | completions bash|zsh|fish
```
