CABAL       ?= cabal
CABAL_FLAGS ?=
CARGO       ?= cargo
INSTALL     ?= install

PREFIX      ?= /usr/local
DESTDIR     ?=
BINDIR      ?= $(PREFIX)/bin
DATADIR     ?= $(PREFIX)/share
DOCDIR      ?= $(DATADIR)/doc/maur
MANDIR      ?= $(DATADIR)/man/man1
LICENSEDIR  ?= $(DATADIR)/licenses/maur
BASHCOMPDIR ?= $(DATADIR)/bash-completion/completions
ZSHCOMPDIR  ?= $(DATADIR)/zsh/site-functions
FISHCOMPDIR ?= $(DATADIR)/fish/vendor_completions.d

ifneq ($(SKIP_BUILD),1)
INSTALL_DEPS := build
endif

.PHONY: all build test check install install-local uninstall uninstall-local clean help \
        build-tangled test-tangled install-tangled uninstall-tangled

all: build

build:
	$(CABAL) build $(CABAL_FLAGS) all

test: build
	$(CABAL) test $(CABAL_FLAGS) --test-show-details=direct

check: test

install: $(INSTALL_DEPS)
	@bin="$$($(CABAL) list-bin $(CABAL_FLAGS) exe:maur 2>/dev/null || find dist-newstyle -type f -perm -111 -path '*/build/maur/maur' | head -n 1)"; \
	test -n "$$bin" -a -x "$$bin" || { echo "error: maur binary not found; run 'make build' first" >&2; exit 1; }; \
	$(INSTALL) -Dm755 "$$bin" "$(DESTDIR)$(BINDIR)/maur"; \
	$(INSTALL) -d "$(DESTDIR)$(BASHCOMPDIR)" "$(DESTDIR)$(ZSHCOMPDIR)" "$(DESTDIR)$(FISHCOMPDIR)"; \
	"$$bin" completions bash > "$(DESTDIR)$(BASHCOMPDIR)/maur"; \
	"$$bin" completions zsh  > "$(DESTDIR)$(ZSHCOMPDIR)/_maur"; \
	"$$bin" completions fish > "$(DESTDIR)$(FISHCOMPDIR)/maur.fish"; \
	chmod 644 "$(DESTDIR)$(BASHCOMPDIR)/maur" "$(DESTDIR)$(ZSHCOMPDIR)/_maur" "$(DESTDIR)$(FISHCOMPDIR)/maur.fish"
	$(INSTALL) -Dm644 LICENSE           "$(DESTDIR)$(LICENSEDIR)/LICENSE"
	$(INSTALL) -Dm644 README.md         "$(DESTDIR)$(DOCDIR)/README.md"
	$(INSTALL) -Dm644 PRIMER.md         "$(DESTDIR)$(DOCDIR)/PRIMER.md"
	$(INSTALL) -Dm644 WORKFLOWS.md      "$(DESTDIR)$(DOCDIR)/WORKFLOWS.md"
	$(INSTALL) -Dm644 config.kl.example "$(DESTDIR)$(DOCDIR)/config.kl.example"
	$(INSTALL) -Dm644 doc/maur.1        "$(DESTDIR)$(MANDIR)/maur.1"

install-local:
	$(MAKE) install PREFIX="$(HOME)/.local" DESTDIR=""

uninstall:
	rm -f "$(DESTDIR)$(BINDIR)/maur"
	rm -f "$(DESTDIR)$(MANDIR)/maur.1"
	rm -f "$(DESTDIR)$(LICENSEDIR)/LICENSE"
	rm -f "$(DESTDIR)$(DOCDIR)/README.md" "$(DESTDIR)$(DOCDIR)/PRIMER.md" "$(DESTDIR)$(DOCDIR)/WORKFLOWS.md" "$(DESTDIR)$(DOCDIR)/config.kl.example"
	rm -f "$(DESTDIR)$(BASHCOMPDIR)/maur" "$(DESTDIR)$(ZSHCOMPDIR)/_maur" "$(DESTDIR)$(FISHCOMPDIR)/maur.fish"
	-rmdir "$(DESTDIR)$(DOCDIR)" "$(DESTDIR)$(LICENSEDIR)" 2>/dev/null || true

uninstall-local:
	$(MAKE) uninstall PREFIX="$(HOME)/.local" DESTDIR=""

clean:
	rm -rf dist-newstyle .kbuild
	rm -f maur-*.pkg.tar.zst

build-tangled:
	$(CARGO) build --manifest-path tangled/Cargo.toml --release

test-tangled:
	$(CARGO) test --manifest-path tangled/Cargo.toml

install-tangled: build-tangled
	$(INSTALL) -Dm755 tangled/target/release/maur-tangled "$(DESTDIR)$(BINDIR)/maur-tangled"
	ln -sf maur-tangled "$(DESTDIR)$(BINDIR)/tangled-maur"

uninstall-tangled:
	rm -f "$(DESTDIR)$(BINDIR)/maur-tangled" "$(DESTDIR)$(BINDIR)/tangled-maur"

help:
	@printf '%s\n' \
		'Targets:' \
		'  make [all|build]                Build library, maur binary, and test suite' \
		'  make test | check               Build and run the test suite' \
		'  make build-tangled              Build optional Rust maur-tangled companion binary' \
		'  make test-tangled               Run maur-tangled unit & wiremock tests' \
		'  make install-tangled            Install maur-tangled (+ tangled-maur plugin symlink)' \
		'  make install                    Install binary, docs, manpage, completions, and license to $$(DESTDIR)$$(PREFIX)' \
		'  make install PREFIX=/usr        Install to a custom system prefix (add SKIP_BUILD=1 under sudo)' \
		'  make install-local              Install binary, docs, manpage, completions, and license to ~/.local' \
		'  make uninstall                  Remove installed files from $$(DESTDIR)$$(PREFIX)' \
		'  make uninstall-local            Remove installed files from ~/.local' \
		'  make clean                      Remove dist-newstyle, .kbuild, and built package archives'
