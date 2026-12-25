SCHEME ?= scheme
CAP ?=
TEST_DIR ?= ../chez-test
LEVEL ?= 2
OBJ := build/o$(LEVEL)
DEPENDENCIES := $(TEST_DIR)/build/obj/src
LIBDIRS := src::$(OBJ)/src:tests/lib::$(OBJ)/tests/lib:$(DEPENDENCIES)
TESTS := $(sort $(wildcard tests/*-test.sps))
PYTHON ?= python3

SQLITE_SOURCE := vendor/sqlite
SQLITE_BUILD := build/sqlite
DARWIN := $(filter Darwin,$(shell uname -s))
SQLITE_LIBRARY := $(SQLITE_BUILD)/libsqlite3.$(if $(DARWIN),dylib,so)
SHARED := $(if $(DARWIN),-dynamiclib,-shared)
comma := ,
# On Linux a shared library's calls to its own exported functions go
# through the PLT, where another SQLite already in the process's global
# scope would answer them; macOS's two-level namespace binds them to the
# library itself.
SQLITE_SHARED := $(SHARED) $(if $(DARWIN),,-Wl$(comma)-Bsymbolic)
SYSTEM_LIBRARIES := -lm $(if $(DARWIN),,-lpthread -ldl)
# Features as the systems' own builds have them; SQL keeps SQLite's default
# behaviour. Without memory statistics an allocation takes no global mutex.
SQLITE_OPTIONS := -DSQLITE_THREADSAFE=1 -DSQLITE_DEFAULT_MEMSTATUS=0 -DSQLITE_ENABLE_API_ARMOR \
  -DSQLITE_ENABLE_FTS4 -DSQLITE_ENABLE_FTS5 -DSQLITE_ENABLE_RTREE -DSQLITE_ENABLE_MATH_FUNCTIONS \
  -DSQLITE_ENABLE_PERCENTILE -DSQLITE_ENABLE_STAT4 -DSQLITE_ENABLE_DBSTAT_VTAB
# The configuration header records what the system has, such as usleep;
# without it SQLite sleeps in whole seconds.
SQLITE_CFLAGS := -O2 -D_HAVE_SQLITE_CONFIG_H -I$(SQLITE_BUILD) $(SQLITE_OPTIONS)

.PHONY: deps build sqlite test differential bench clean $(TESTS:%=run/%)

deps:
	$(MAKE) -C $(TEST_DIR) SCHEME=$(SCHEME) CAP='$(CAP)' build

# Phony so that Chez, which tracks what each object was built against,
# decides what is stale.
build: sqlite
	$(CAP) $(SCHEME) -q --libdirs '$(DEPENDENCIES)' --script build.ss $(LEVEL) $(OBJ)

sqlite: $(SQLITE_LIBRARY) build/gen/sqlite/shared-object.sls build/extension/rot13.so build/extension/startup.so

# configure finds a C compiler and writes the header; the amalgamation is
# generated with the Tcl interpreter that configure builds, so no Tcl is
# needed. configure builds that interpreter and its other tools with
# CC_FOR_BUILD, which is the cc first on PATH unless set, not CC.
$(SQLITE_BUILD)/sqlite3.c:
	@mkdir -p $(SQLITE_BUILD)
	cd $(SQLITE_BUILD) && CC='$(CC)' CC_FOR_BUILD='$(CC)' $(CAP) $(abspath $(SQLITE_SOURCE))/configure --disable-tcl \
	  > configure.log 2>&1 || { cat configure.log; exit 1; }
	env -u MAKEFLAGS -u MAKELEVEL -u MFLAGS $(CAP) $(MAKE) -C $(SQLITE_BUILD) sqlite3.c shell.c \
	  > $(SQLITE_BUILD)/make.log 2>&1 || { cat $(SQLITE_BUILD)/make.log; exit 1; }

$(SQLITE_LIBRARY): $(SQLITE_BUILD)/sqlite3.c Makefile
	$(CAP) $(CC) $(SQLITE_CFLAGS) -fPIC $(SQLITE_SHARED) -o $@ $(SQLITE_BUILD)/sqlite3.c $(SYSTEM_LIBRARIES)

$(SQLITE_BUILD)/sqlite3: $(SQLITE_BUILD)/sqlite3.c Makefile
	$(CAP) $(CC) $(SQLITE_CFLAGS) -o $@ $(SQLITE_BUILD)/shell.c $(SQLITE_BUILD)/sqlite3.c $(SYSTEM_LIBRARIES)

build/gen/sqlite/shared-object.sls: $(SQLITE_LIBRARY)
	@mkdir -p build/gen/sqlite
	printf '(library (sqlite shared-object)\n  (export sqlite-shared-object)\n  (import (chezscheme))\n  (define sqlite-shared-object "%s"))\n' \
	  '$(abspath $(SQLITE_LIBRARY))' > $@

build/extension/rot13.so: $(SQLITE_BUILD)/sqlite3.c
	@mkdir -p build/extension
	$(CAP) $(CC) -O2 -fPIC $(SHARED) -I$(SQLITE_BUILD) -o $@ $(SQLITE_SOURCE)/ext/misc/rot13.c

build/extension/startup.so: tests/extension/startup.c $(SQLITE_BUILD)/sqlite3.c
	@mkdir -p build/extension
	$(CAP) $(CC) -O2 -fPIC $(SHARED) -I$(SQLITE_BUILD) -o $@ $<

test: $(TESTS:%=run/%)

$(TESTS:%=run/%): run/%: build
	@err=$$(mktemp); \
	$(CAP) $(SCHEME) --libdirs '$(LIBDIRS)' --program ./$(OBJ)/$(*:.sps=.so) 2> $$err; \
	status=$$?; cat $$err >&2; \
	if [ $$status -ne 0 ] || [ -s $$err ]; then rm -f $$err; echo "FAIL $*" >&2; exit 1; fi; \
	rm -f $$err

# The sqlite3 program is built from the same amalgamation with the same
# options, so that a difference from it is the binding's own.
differential: build $(SQLITE_BUILD)/sqlite3
	SCHEME='$(SCHEME)' LIBDIRS='$(LIBDIRS)' OBJ='$(OBJ)' SQLITE3=$(SQLITE_BUILD)/sqlite3 \
	  SQLITE_LIBRARY=$(SQLITE_LIBRARY) $(CAP) $(PYTHON) tests/differential/run.py

# Each level runs in a process of its own, as optimize-level applies to the
# libraries a process compiles.
bench: build/bench/workload build/bench/calls
	$(MAKE) build LEVEL=2
	$(MAKE) build LEVEL=3
	$(CAP) $(SCHEME) -q --script bench/run.ss '$(SCHEME)' '$(DEPENDENCIES)' $(ROUNDS)

ROUNDS ?= 5

build/bench/%: bench/%.c $(SQLITE_LIBRARY)
	@mkdir -p build/bench
	$(CAP) $(CC) -O2 -I$(SQLITE_BUILD) -o $@ $< $(abspath $(SQLITE_LIBRARY)) $(SYSTEM_LIBRARIES)

clean:
	rm -rf build
