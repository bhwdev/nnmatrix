# These run offline, with the packages installed in Guix Home or in the
# directory NNMATRIX_SITE_LISP names (see scripts/emacs-batch).

.PHONY: check compile test lint rust-test proxy live-test build clean

check: compile test rust-test

compile:
	@scripts/compile

test:
	@scripts/test

lint:
	@scripts/lint

rust-test:
	@scripts/cargo-check

# The end-to-end encryption proxy, with a toolchain from Guix if there is
# no cargo.
proxy:
	@cd e2ee && ../scripts/cargo build --release --locked

# Against a throwaway homeserver: Synapse from Guix, or
# NNMATRIX_LIVE_SERVER=tuwunel with NNMATRIX_TUWUNEL naming the binary.
live-test: proxy
	@scripts/live-test

# Compiled files beside the sources, to load the package from here.
build:
	@scripts/build

clean:
	@rm -f ./*.elc
