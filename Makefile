# The Tuna that runs the tests: the installed one, or a local build of
# the program, as make test TUNA=../tuna/build/bin/tuna.
TUNA ?= tuna

.PHONY: test test-affected deep

test:
	$(TUNA) --test tests plugins/*

# A change outside plugins/ and tests/, but for the README and the
# example configuration, may reach any plugin's tests, so it runs them
# all. Git drops a path an excluding pathspec matches.
OUTSIDE_PLUGINS := . ':!plugins' ':!tests' ':!README.md' ':!.gitignore' ':!init.example.ss'

test-affected:
	@[ -n '$(BASE)' ] || { echo "make test-affected needs BASE, such as BASE=origin/main" >&2; exit 2; }; \
	base=$$(git merge-base '$(BASE)' HEAD) || exit 1; \
	changed() { git diff --no-renames --name-only "$$base" -- "$$@"; git ls-files --others --exclude-standard -- "$$@"; }; \
	all=$$(changed $(OUTSIDE_PLUGINS) | head -n 1); \
	if [ -n "$$all" ]; then \
	  echo "every plugin test: $$all changed since $(BASE)"; exec $(TUNA) --test tests plugins/*; \
	fi; \
	exec $(TUNA) --test --affected='$(BASE)' tests plugins/*

# Every test file that imports (property), itself or through a test
# library, 100 times each on new seeds. A failure's report holds the line
# that replays it.
deep:
	@files=$$(awk ' \
	    /^\(/ { imports = /^\(import/ } \
	    imports { imported[FILENAME] = imported[FILENAME] $$0 } \
	    END { \
	      names["(property)"]; \
	      do { \
	        more = 0; \
	        for (file in imported) \
	          for (name in names) \
	            if (index(imported[file], name)) { \
	              delete imported[file]; \
	              more = 1; \
	              if (sub(/.*\/tests\/lib\//, "", file)) { \
	                sub(/\.sls$$/, "", file); gsub("/", " ", file); names["(" file ")"] \
	              } else print file; \
	              break \
	            } \
	      } while (more) \
	    }' tests/*.ss plugins/*/tests/*.ss $$(find plugins -path '*/tests/lib/*.sls') | sort); \
	[ -n "$$files" ] || { echo "make deep: no test imports (property)" >&2; exit 2; }; \
	out=$$(mktemp) || exit 1; trap 'rm -f "$$out"' EXIT; \
	for file in $$files; do for run in $$(seq 100); do set -- "$$@" "$$file"; done; done; \
	CHECK_SEED=random $(TUNA) --test "$$@" >"$$out" 2>&1 || { grep -v '^ok ' "$$out"; exit 1; }
