PORT ?= 3030
# The app needs davesnx/yuka main with the open PRs #79 (Browser.navigate
# ~transition, data-yuka-transition) and #90 (Yuka.Remote fixes, with #87
# and #89), merged into the local branch yuka-traggo-combined of
# ~/Documents/yuka. A file:// pin works on this machine only; once the PRs
# are merged, go back to git+https://github.com/davesnx/yuka.git\#main.
YUKA ?= git+file://$(HOME)/Documents/yuka\#yuka-traggo-combined
OCAML_VERSION ?= 5.5.2

OPAM = opam exec --switch=$(CURDIR) --
DUNE = $(OPAM) dune
SERVER = TRAGGO_PORT=$(PORT) ./_build/default/server/main.exe

.PHONY: help
help: ## Print this help message
	@grep -E '^[a-zA-Z0-9_-]+:.*?## .*$$' $(MAKEFILE_LIST) | awk 'BEGIN {FS = ":.*?## "}; {printf "  \033[36m%-10s\033[0m %s\n", $$1, $$2}'

.PHONY: init
init: ## Create the local switch, pin yuka and yuka-server to $(YUKA), install the opam (with its pin-depends) and npm packages
	opam switch create . ocaml-base-compiler.$(OCAML_VERSION) --no-install -y
	OPAMEDITOR="sh $(CURDIR)/scripts/patch-yuka-opam.sh --public" opam pin add --switch=$(CURDIR) -y --no-action --edit yuka.dev "$(YUKA)"
	OPAMEDITOR="sh $(CURDIR)/scripts/patch-yuka-opam.sh" opam pin add --switch=$(CURDIR) -y --no-action --edit yuka-server.dev "$(YUKA)"
	opam install --switch=$(CURDIR) -y . --deps-only --with-test
	opam install --switch=$(CURDIR) -y ocaml-lsp-server ocamlmerlin-mlx
	npm install

.PHONY: build
build: ## Build the server and the client
	$(DUNE) build

.PHONY: test
test: ## Run the API tests
	$(DUNE) test

# The bundle goes in dist/, outside _build, so that a dune build does not delete
# the files of a running server. The server serves it while dist/meta.json exists.
.PHONY: bundle
bundle: build ## Bundle the client and minify the stylesheet with esbuild in dist/, served instead of the module tree
	rm -rf dist && mkdir -p dist/client
	cd dist/client && $(CURDIR)/node_modules/.bin/esbuild $(CURDIR)/_build/default/client/out/client/main.js \
	  --bundle --minify --format=esm --splitting --outdir=bundle --metafile=../meta.json \
	  --define:__YUKA_DEV__=false --log-level=warning
	$(CURDIR)/node_modules/.bin/esbuild static/style.css --minify --outfile=dist/style.css --log-level=warning

.PHONY: serve
serve: bundle ## Serve the bundle on PORT (YUKA_SECRET must be set)
	$(SERVER)

.PHONY: serve-modules
serve-modules: build ## Serve the module tree on PORT, without esbuild
	rm -rf dist
	$(SERVER)

.PHONY: dev
dev: ## Rebuild, restart and reload on change, with the module tree (PORT, YUKA_SECRET must be set)
	$(DUNE) build ./server/main.exe && \
	$(OPAM) yuka dev --build 'dune build --watch @all' --assets _build/default/client/out --assets static \
	  -- $(SERVER)

.PHONY: clean
clean: ## Remove the build and the bundle
	$(DUNE) clean
	rm -rf dist

# The real Traggo, the oracle of PLAN.md: its schema, screenshots and statistics.
REFERENCE_PORT ?= 3031

.PHONY: reference
reference: ## Run traggo/server:0.8.3 in Docker on REFERENCE_PORT, with its data in reference/
	mkdir -p reference
	docker run --rm --name yuka-traggo-reference -p 127.0.0.1:$(REFERENCE_PORT):3030 \
	  -v $(CURDIR)/reference:/opt/traggo/data traggo/server:0.8.3
