AARCH64_BOOKS=aarch64 aarch64-ifetch aarch64-mixed aarch64-MTE \
							aarch64-MTE-mixed aarch64-VMSA aarch64-ETS2 aarch64-ETS3 \
							aarch64-BBM aarch64-faults aarch64-readers-guide
BOOKS= $(AARCH64_BOOKS) bpf x86 linux
WWW_CATALOGUE=frontend/public/catalogue
HERD_CATALOGUE=../catalogue
PROG=jerd.js
WWW_PROG=frontend/public/$(PROG)
WWW_LIB=frontend/public/weblib
JSON_SHELVES=$(foreach book,$(BOOKS),$(WWW_CATALOGUE)/$(book)/shelf.json)
AARCH64_MODEL_RELEASES=$(wildcard ../herd/libdir/aarch64/*)
ENV_PAIRS := $(foreach d,$(AARCH64_MODEL_RELEASES),-env $(notdir $(d))=$(d))
CATINCLUDES=../herd/libdir $(foreach b,$(BOOKS),$(HERD_CATALOGUE)/$(b)/cats)
DUNETGT=../_build/default/herd-www
SIMULATOR_SRC ?= frontend
SIMULATOR_OUT ?= simulator
SIMULATOR_PACKAGE_OUT ?= packages
SIMULATOR_UI_REVISION ?=
SIMULATOR_RUNTIME_REVISION ?=
PYTHON ?= python3
NPM ?= npm
all: web

help:
	@echo 'web                       Refresh the generated runtime in frontend/public/ (default)'
	@echo 'simulator                 Build runtime and the deployable public site in simulator/'
	@echo 'simulator-bundle          Build runtime and the downstream source archive in packages/'
	@echo 'simulator-project         Prepare the downstream source project in packages/frontend/'
	@echo 'simulator-dev             Build runtime and start the frontend development server'
	@echo 'test-simulator            Run Python build and packaging tests'
	@echo 'test-simulator-frontend   Install dependencies, typecheck, test and lint the frontend'
	@echo 'lint-simulator            Validate shelves, references and tracked sources'
	@echo 'Use opam exec -- make for targets that build the runtime.'
	@echo 'Existing-runtime operations: assemble_simulator.py / package_simulator.py --help'
	@echo 'Overrides: SIMULATOR_SRC, SIMULATOR_OUT,'
	@echo '           SIMULATOR_PACKAGE_OUT, BOOKS, PYTHON, NPM'

define make-json-shelf
$(WWW_CATALOGUE)/$1/shelf.json: $(WWW_CATALOGUE)/$1/
	@cd $(WWW_CATALOGUE)/$1/ && { \
		$(PYTHON) -B "$(abspath catalogue_to_json.py)" > shelf.json.tmp && \
		{ cmp -s shelf.json.tmp shelf.json || mv shelf.json.tmp shelf.json; }; \
		status=$$$$?; rm -f shelf.json.tmp; exit $$$$status; }
endef

define make-book
$(WWW_CATALOGUE)/$1/:
	@set -eu; temporary=$$$$(mktemp -d); trap 'rm -rf "$$$$temporary"' EXIT; \
		mkdir -p "$$$$temporary/book" $(WWW_CATALOGUE)/$1/; \
		git -C $(HERD_CATALOGUE)/$1 ls-files -z --cached --others --exclude-standard > "$$$$temporary/names"; \
		rsync -ar --from0 --files-from="$$$$temporary/names" --ignore-missing-args --copy-links $(HERD_CATALOGUE)/$1/ "$$$$temporary/book/"; \
		$(if $(filter $1,$(AARCH64_BOOKS)), \
		$(foreach d,$(AARCH64_MODEL_RELEASES), \
			mkdir -p "$$$$temporary/book/cats/$(notdir $(d))"; \
			cp -p $(d)/aarch64.cat "$$$$temporary/book/cats/$(notdir $(d))/aarch64.cat"; \
		) \
		,) \
		rsync -acr --delete --exclude=/shelf.json "$$$$temporary/book/" $(WWW_CATALOGUE)/$1/

.PHONY:: $(WWW_CATALOGUE)/$1/
endef
tst:
# 	generate_names.ml returns pairs of source and destination paths
# 	for the dependencies required to run herd in the browser (eg.
# 	files inside the directories in CATINCLUDES and AARCH64_MODEL_RELEASES).
# 	They are separated by tabs for robustness, hence the IFS override.
# 	This also applies to the weblib target, which also performs the copies.
	ocaml generate_names.ml -norec $(ENV_PAIRS) $(CATINCLUDES) | \
	while IFS="$$(printf '\t')" read -r dest src; do \
		echo "dest=($$dest), src=($$src)" ; done
weblib:
	@echo '** INSTALL ' $(WWW_LIB)
	@set -eu; temporary=$$(mktemp -d); trap 'rm -rf "$$temporary"' EXIT; \
		mkdir -p "$$temporary/weblib" "$(WWW_LIB)"; \
		ocaml generate_names.ml -norec $(ENV_PAIRS) $(CATINCLUDES) > "$$temporary/names"; \
		while IFS="$$(printf '\t')" read -r dest src; do \
			mkdir -p "$$temporary/weblib/$$(dirname "$$dest")"; \
			cp -p "$$src" "$$temporary/weblib/$$dest"; \
		done < "$$temporary/names"; \
		rsync -acr --delete "$$temporary/weblib/" "$(WWW_LIB)/"

# Generate runtime assets once for development, site builds and archives.
web: check-simulator-source $(JSON_SHELVES) $(PROG) weblib
	@cmp -s $(PROG) "$(WWW_PROG)" || cp -p $(PROG) "$(WWW_PROG)"
	$(PYTHON) -B assemble_simulator.py --stage-runtime --source "$(SIMULATOR_SRC)" \
		--runtime frontend/public --output frontend/public \
		$(foreach book,$(BOOKS),--book $(book)) \
		$(if $(SIMULATOR_UI_REVISION),--ui-revision "$(SIMULATOR_UI_REVISION)") \
		$(if $(SIMULATOR_RUNTIME_REVISION),--runtime-revision "$(SIMULATOR_RUNTIME_REVISION)")

# Assemble the deployable React site after generating its runtime.
simulator: web
	$(PYTHON) -B assemble_simulator.py --source "$(SIMULATOR_SRC)" --npm "$(NPM)" \
		--runtime frontend/public --output "$(SIMULATOR_OUT)" \
		$(foreach book,$(BOOKS),--book $(book)) \
		$(if $(SIMULATOR_UI_REVISION),--ui-revision "$(SIMULATOR_UI_REVISION)") \
		$(if $(SIMULATOR_RUNTIME_REVISION),--runtime-revision "$(SIMULATOR_RUNTIME_REVISION)")

simulator-project: web
	$(PYTHON) -B package_simulator.py --source "$(SIMULATOR_SRC)" \
		--runtime frontend/public --output "$(SIMULATOR_PACKAGE_OUT)/frontend" \
		$(foreach book,$(BOOKS),--book $(book)) \
		$(if $(SIMULATOR_UI_REVISION),--ui-revision "$(SIMULATOR_UI_REVISION)") \
		$(if $(SIMULATOR_RUNTIME_REVISION),--runtime-revision "$(SIMULATOR_RUNTIME_REVISION)")

# mktemp starts owner-only; finished artifacts must be readable across CI users.
simulator-bundle: simulator-project
	@set -eu; \
		mkdir -p "$(SIMULATOR_PACKAGE_OUT)"; \
		bundle_version=$$($(PYTHON) -c 'import json,sys; print(json.load(open(sys.argv[1]))["version"])' "$(SIMULATOR_PACKAGE_OUT)/frontend/package.json"); \
		temporary=$$(mktemp "$(SIMULATOR_PACKAGE_OUT)/.bundle-XXXXXX.tar.gz"); \
		trap 'rm -f "$$temporary"' EXIT; \
		tar --dereference --hard-dereference -czf "$$temporary" -C "$(SIMULATOR_PACKAGE_OUT)/frontend" .; \
		digest=$$(sha256sum "$$temporary"); digest=$${digest%% *}; \
		bundle_name="www-frontend-$$bundle_version.$$(printf '%.12s' "$$digest").tar.gz"; \
		mv "$$temporary" "$(SIMULATOR_PACKAGE_OUT)/$$bundle_name"; \
		printf '%s  %s\n' "$$digest" "$$bundle_name" > "$(SIMULATOR_PACKAGE_OUT)/$$bundle_name.sha256"; \
		chmod 644 "$(SIMULATOR_PACKAGE_OUT)/$$bundle_name" "$(SIMULATOR_PACKAGE_OUT)/$$bundle_name.sha256"; \
		echo "Created $(SIMULATOR_PACKAGE_OUT)/$$bundle_name"

simulator-dev: web
	$(PYTHON) -B assemble_simulator.py --stage-runtime --source "$(SIMULATOR_SRC)" \
		--runtime frontend/public --output "$(SIMULATOR_SRC)/public" \
		$(foreach book,$(BOOKS),--book $(book))
	cd "$(SIMULATOR_SRC)" && "$(NPM)" ci --no-audit --no-fund
	cd "$(SIMULATOR_SRC)" && "$(NPM)" run dev

check-simulator-source:
	@test -n "$(SIMULATOR_SRC)" && test -f "$(SIMULATOR_SRC)/package-lock.json" || \
		{ echo 'SIMULATOR_SRC must name a frontend package with a lockfile (default: frontend/).' >&2; exit 1; }

test-simulator:
	$(PYTHON) -B -m unittest discover -s tests -p 'test_*.py' -v

lint-simulator-shelves:
	$(PYTHON) -B lint_simulator.py $(foreach book,$(BOOKS),$(HERD_CATALOGUE)/$(book)/shelf.py)

lint-simulator-source:
	@ignored=$$(git ls-files --cached --ignored --exclude-standard -- . ../catalogue) && \
		{ test -z "$$ignored" || { echo "Tracked source files match .gitignore:"; echo "$$ignored"; exit 1; }; }

lint-simulator: lint-simulator-shelves lint-simulator-source

test-simulator-frontend: check-simulator-source
	cd "$(SIMULATOR_SRC)" && "$(NPM)" ci --no-audit --no-fund
	cd "$(SIMULATOR_SRC)" && "$(NPM)" run typecheck
	cd "$(SIMULATOR_SRC)" && "$(NPM)" test
	cd "$(SIMULATOR_SRC)" && "$(NPM)" run lint

$(PROG): force
	make -C .. Version.ml
	( cd .. && dune build --release @jerd )
	@cmp -s $(DUNETGT)/jerd.bc.js $(PROG) || { cp $(DUNETGT)/jerd.bc.js $(PROG) && chmod u+w $(PROG); }

$(foreach book,$(BOOKS),$(eval $(call make-json-shelf,$(book))))
$(foreach book,$(BOOKS),$(eval $(call make-book,$(book))))

clean::
	/bin/rm -f *~
	/bin/rm -f $(PROG) $(WWW_PROG)
	/bin/rm -f $(JSON_SHELVES) $(WWW_CATALOGUE)/index.json
	/bin/rm -rf $(WWW_LIB)

clean::
	# Dune 3.23+ needs to invalidate its records when removing build outputs.
	@case "$$(dune --version)" in \
	  3.2[0-2].*) /bin/rm -rf "$(DUNETGT)" ;; \
	  *) dune clean "$(DUNETGT)" ;; \
	esac
	/bin/rm -rf www/frontend
	/bin/rm -f www/bundle-info.json
	/bin/rm -rf frontend/public "$(SIMULATOR_PACKAGE_OUT)/frontend"
	/bin/rm -rf "$(SIMULATOR_OUT)"

.PHONY:: all force clean help web weblib simulator simulator-project simulator-bundle simulator-dev check-simulator-source test-simulator test-simulator-frontend lint-simulator lint-simulator-shelves lint-simulator-source
