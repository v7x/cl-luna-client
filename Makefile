SBCL ?= sbcl
PREFIX ?= /usr/local
LOAD = $(SBCL) --no-sysinit --no-userinit --non-interactive --eval '(require :asdf)' --eval '(asdf:load-asd (truename "cl-luna-client.asd"))'

.PHONY: all test integration check check-daemon check-inventory install clean
all: build/luna build/luna-broker build/luna-brokerctl

build/luna: cl-luna-client.asd $(wildcard src/*.lisp) data/grammar.json
	mkdir -p build
	$(LOAD) --eval '(asdf:load-system :cl-luna-client/cli)' \
	  --eval '(sb-ext:save-lisp-and-die "$@" :executable t :save-runtime-options t :toplevel (function luna:main))'

build/luna-broker: cl-luna-client.asd $(wildcard src/*.lisp broker/*.lisp) data/grammar.json
	mkdir -p build
	$(LOAD) --eval '(asdf:load-system :cl-luna-client/broker)' \
	  --eval '(sb-ext:save-lisp-and-die "$@" :executable t :save-runtime-options t :toplevel (function luna::broker-main))'

build/luna-brokerctl: build/luna-broker
	$(LOAD) --eval '(asdf:load-system :cl-luna-client/broker)' \
	  --eval '(sb-ext:save-lisp-and-die "$@" :executable t :save-runtime-options t :toplevel (function luna::brokerctl-main))'

# Only this disposable test image permits a same-UID fixture. Never install it.
build/luna-broker-test: build/luna-broker tests/broker-fixture.lisp
	$(LOAD) --eval '(asdf:load-system :cl-luna-client/broker)' --load tests/broker-fixture.lisp \
	  --eval '(sb-ext:save-lisp-and-die "$@" :executable t :save-runtime-options t :toplevel (function luna::broker-main))'

.PHONY: check-broker check-broker-uids
check-broker: build/luna build/luna-broker-test
	/usr/bin/python3 -B tools/broker_daemon.py --single-uid

check-broker-uids: all
	unshare --map-auto --map-root-user --fork --mount sh -ec 'mount -t tmpfs -o mode=0755 tmpfs /tmp; exec /usr/bin/python3 -B tools/broker_daemon.py'

test:
	$(LOAD) --eval '(asdf:test-system :cl-luna-client)'

integration: build/luna
	$(SBCL) --script tests/integration.lisp

check: test integration

# Directory containing the asdf/ and manager/ systems in a release.
AUTOLITH_ROOT ?= $(or $(XDG_DATA_HOME),$(HOME)/.local/share)/autolith/installation/current/libexec/autolith
LODE_SYSTEMS ?= $(firstword $(wildcard $(AUTOLITH_ROOT)/.qlot/dists/autolith-asdf/software/*/systems))
LODE_LOAD = $(LOAD) --eval '(asdf:initialize-source-registry `(:source-registry (:directory ,(truename "./")) $(if $(LODE_SYSTEMS),(:tree ,(truename "$(LODE_SYSTEMS)/"))) :inherit-configuration))' \
  --eval '(asdf:load-system "autolith-asdf")'
.PHONY: check-lode check-broker-lode check-host standalone
check-lode:
	$(LODE_LOAD) --eval '(asdf:test-system "luna-lode-tests")'

check-broker-lode: build/luna build/luna-broker-test
	/usr/bin/python3 -B tools/broker_daemon.py --single-uid --lode $(LODE_LOAD) \
	  --eval '(asdf:load-system "luna-lode-tests")' --eval '(luna-lode::test-running-broker)'

check-host:
	bash tests/check-host.sh

# Keep legacy ASDF aliases outside the plugin source registry.
standalone:
	mkdir -p build
	tar -cf build/cl-luna-client.tar cl-luna-client.asd Makefile install-broker.sh uninstall-broker.sh README.org LICENSE.txt src/*.lisp broker/*.lisp data/*.json completions/luna $(filter-out tests/lode-host.lisp,$(wildcard tests/*.lisp)) tools/*.py \
	  broker/package.sh broker/*.service \
	  --transform='s,^tools/standalone.asd.in$$,luna.asd,' tools/standalone.asd.in

check-daemon: build/luna
	build/daemon-venv/bin/python -B tools/local_daemon.py

check-inventory: build/luna
	build/daemon-venv/bin/python -B tools/local_daemon.py --inventory

.PHONY: check-clusterctl
check-clusterctl: build/luna
	build/daemon-venv/bin/python -B tools/local_daemon.py --inventory --clusterctl

install: build/luna build/luna-broker build/luna-brokerctl
	install -Dm755 $< $(DESTDIR)$(PREFIX)/bin/luna
	install -Dm755 build/luna-broker $(DESTDIR)$(PREFIX)/bin/luna-broker
	install -Dm755 build/luna-brokerctl $(DESTDIR)$(PREFIX)/bin/luna-brokerctl
	install -Dm644 completions/luna $(DESTDIR)$(PREFIX)/share/bash-completion/completions/luna

clean:
	rm -f build/luna build/luna-broker build/luna-brokerctl build/luna-broker-test
