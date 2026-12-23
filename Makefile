SBCL ?= sbcl
PREFIX ?= /usr/local
LOAD = $(SBCL) --no-sysinit --no-userinit --non-interactive --eval '(require :asdf)' --eval '(asdf:load-asd (truename "luna.asd"))'

.PHONY: all test integration check check-daemon check-inventory install clean
all: build/luna

build/luna: luna.asd $(wildcard src/*.lisp) data/grammar.json
	mkdir -p build
	$(LOAD) --eval '(asdf:load-system :luna/cli)' \
	  --eval '(sb-ext:save-lisp-and-die "$@" :executable t :save-runtime-options t :toplevel (function luna:main))'

test:
	$(LOAD) --eval '(asdf:test-system :luna)'

integration: build/luna
	$(SBCL) --script tests/integration.lisp

check: test integration

check-daemon: build/luna
	build/daemon-venv/bin/python -B tools/local_daemon.py

check-inventory: build/luna
	build/daemon-venv/bin/python -B tools/local_daemon.py --inventory

.PHONY: check-clusterctl
check-clusterctl: build/luna
	build/daemon-venv/bin/python -B tools/local_daemon.py --inventory --clusterctl

install: build/luna
	install -Dm755 $< $(DESTDIR)$(PREFIX)/bin/luna
	install -Dm644 completions/luna $(DESTDIR)$(PREFIX)/share/bash-completion/completions/luna

clean:
	rm -f build/luna
