SCHEME ?= scheme
CAP ?=
TEST_ENV ?=
OBJ := build/obj
LIBDIRS := src::$(OBJ)/src:tests/lib::$(OBJ)/tests/lib
RUN := $(SCHEME) --libdirs $(LIBDIRS) --script tests/run.ss
BENCH_PORT ?= 18501
TESTS := $(sort $(wildcard tests/*-test.sps))

H2O_SOURCE := vendor/h2o
# (h2o ffi) finds H2O and includes its layout from beside its own source,
# so that a checkout works from whatever folder it is moved to.
H2O_BUILD := src/h2o/build/h2o
H2O_LIBRARY := $(H2O_BUILD)/cmake/libh2o-evloop.$(if $(filter Darwin,$(shell uname -s)),dylib,so)
# Brotli and zstd are required, for compression, unless CMAKE_OPTIONS says
# -DWITH_BROTLI=OFF or -DWITH_ZSTD=OFF; every other optional feature is off.
# So the build does not change with what happens to be installed. Some cmake builds (Nix's) do not search the system prefix, so
# pkg-config names it. On macOS Homebrew's openssl@3 is taken over what
# pkg-config finds: Homebrew's openssl is OpenSSL 4, whose const getters
# H2O's C does not compile against, and openssl@3 is keg-only, so
# pkg-config finds OpenSSL 4 whenever both are installed.
OPENSSL_PREFIX := $(or $(if $(filter Darwin,$(shell uname -s)),$(wildcard $(shell brew --prefix openssl@3 2>/dev/null))),$(shell pkg-config --variable=prefix openssl 2>/dev/null))
CMAKE_OPTIONS ?=
H2O_CMAKE_OPTIONS = -DCMAKE_BUILD_TYPE=Release \
  $(if $(OPENSSL_PREFIX),-DOPENSSL_ROOT_DIR=$(OPENSSL_PREFIX)) \
  -DZLIB_ROOT=$(shell pkg-config --variable=prefix zlib) \
  -DWITH_MRUBY=OFF -DWITH_BROTLI=ON -DWITH_ZSTD=ON -DWITH_DTRACE=OFF \
  -DWITH_FUSION=OFF -DWITH_KTLS=OFF -DWITH_AEGIS=OFF -DWITH_IO_URING=OFF \
  -DWITH_CCACHE=OFF -DDISABLE_LIBUV=ON

.PHONY: build h2o test static test-static bench clean $(TESTS:%=run/%)

# Phony so that Chez, which tracks what each object was built against,
# decides what is stale.
build: h2o
	$(CAP) $(SCHEME) -q --script build.ss

# cmake decides what is stale in H2O. Its make would otherwise join this
# make's job server and warn.
h2o:
	@mkdir -p $(H2O_BUILD)
	@test -f $(H2O_BUILD)/cmake/CMakeCache.txt || \
	  CC='$(CC)' $(CAP) cmake -S $(H2O_SOURCE) -B $(H2O_BUILD)/cmake \
	    $(H2O_CMAKE_OPTIONS) -DBUILD_SHARED_LIBS=ON $(CMAKE_OPTIONS) > $(H2O_BUILD)/configure.log 2>&1 || \
	  { cat $(H2O_BUILD)/configure.log; exit 1; }
	@env -u MAKEFLAGS -u MAKELEVEL -u MFLAGS $(CAP) \
	  cmake --build $(H2O_BUILD)/cmake --target libh2o-evloop --parallel $(CPUS)
	@$(MAKE) -s --no-print-directory $(H2O_BUILD)/layout.ss

CPUS = $(shell nproc 2>/dev/null || sysctl -n hw.ncpu)

H2O_FLAGS = $(H2O_BUILD)/cmake/CMakeFiles/libh2o-evloop.dir/flags.make

# The generator is compiled with the flags H2O was compiled with, so it
# sees the same struct layouts. The command is one line: the make 3.81
# that macOS ships garbled it when it was continued with backslashes.
$(H2O_BUILD)/layout.ss: src/h2o/layout.c $(H2O_LIBRARY)
	$(CC) $$(sed -n -E 's/^C_(DEFINES|INCLUDES|FLAGS) = //p' $(H2O_FLAGS)) -std=gnu11 -DH2O_SHARED_OBJECT='"cmake/$(notdir $(H2O_LIBRARY))"' -o $(H2O_BUILD)/layout src/h2o/layout.c
	$(H2O_BUILD)/layout > $@.new && mv $@.new $@

# One process per test file, so a crash, a stuck thread or leaked global
# state stays inside its file. A test that starts its own Scheme reads
# SCHEME.
test: $(TESTS:%=run/%)

$(TESTS:%=run/%): run/%: build
	@SCHEME=$(SCHEME) $(TEST_ENV) $(CAP) $(RUN) ./$(OBJ)/$(*:.sps=.so)

# H2O for a program that links it, with OpenSSL's libssl and libcrypto and
# zlib, which the program links too. STATIC_CMAKE_OPTIONS name another system
# to build for, its OpenSSL, or -DWITH_BROTLI=OFF -DWITH_ZSTD=OFF. The
# assertions check that the numbers in layout.ss, which this system's H2O
# gave, hold for that one.
STATIC := build/static
STATIC_LIBRARY := $(STATIC)/libh2o-evloop.a
STATIC_CMAKE_OPTIONS ?=
STATIC_FLAGS = $(STATIC)/cmake/CMakeFiles/libh2o-evloop.dir/flags.make

static: h2o
	@mkdir -p $(STATIC)
	CC='$(CC)' $(CAP) cmake -S $(H2O_SOURCE) -B $(STATIC)/cmake \
	  $(H2O_CMAKE_OPTIONS) -DBUILD_SHARED_LIBS=OFF -DCMAKE_C_FLAGS='$(CFLAGS)' $(STATIC_CMAKE_OPTIONS)
	env -u MAKEFLAGS -u MAKELEVEL -u MFLAGS $(CAP) \
	  cmake --build $(STATIC)/cmake --target libh2o-evloop --parallel $(CPUS)
	$(H2O_BUILD)/layout assertions > $(STATIC)/layout-assertions.h
	$(CC) $$(sed -n -E 's/^C_(DEFINES|INCLUDES|FLAGS) = //p' $(STATIC_FLAGS)) -std=gnu11 -DH2O_LAYOUT_ASSERTIONS='"$(abspath $(STATIC))/layout-assertions.h"' -c -o $(STATIC)/layout-assertions.o src/h2o/layout.c
	cp $(STATIC)/cmake/libh2o-evloop.a $(STATIC_LIBRARY)

# A Chez with the archive inside, from the kernel that make install puts
# beside Chez's boot files. The linker drops an archive's unused members and
# hides a program's names from dlsym unless told otherwise.
SCHEME_FOLDER = $(dir $(shell command -v $(SCHEME)))
CHEZ_FOLDER = $(patsubst %/,%,$(dir $(firstword $(wildcard $(SCHEME_FOLDER)main.o $(SCHEME_FOLDER)../lib/csv*/*/main.o))))
OPENSSL_LINK = $(if $(OPENSSL_PREFIX),-L$(OPENSSL_PREFIX)/lib) -lssl -lcrypto
ifeq ($(shell uname -s),Darwin)
LINK_WHOLE = -Wl,-force_load,$(1) $(OPENSSL_LINK) -liconv -lncurses -lm
else
LINK_WHOLE = -rdynamic -Wl,--whole-archive $(1) -Wl,--no-whole-archive $(OPENSSL_LINK) -ltinfo -lm
endif

$(STATIC)/scheme: static
	$(CC) -o $@ $(CHEZ_FOLDER)/main.o $(CHEZ_FOLDER)/libkernel.a $(CHEZ_FOLDER)/liblz4.a \
	  $(call LINK_WHOLE,$(STATIC_LIBRARY)) $(CHEZ_FOLDER)/libz.a
	ln -sf $(CHEZ_FOLDER)/petite.boot $(CHEZ_FOLDER)/scheme.boot $(STATIC)

# Without brotli and zstd, so that the tests also show what is done where
# H2O has neither.
test-static: STATIC_CMAKE_OPTIONS += -DWITH_BROTLI=OFF -DWITH_ZSTD=OFF
test-static: build $(STATIC)/scheme
	@$(MAKE) --no-print-directory test SCHEME='$(CURDIR)/$(STATIC)/scheme' \
	  TEST_ENV='CHEZ_H2O_LINKED=required CHEZ_H2O_ENCODINGS=gzip'

bench: build
	@mkdir -p build/bench
	$(CC) -O2 -o build/bench/client bench/client.c
	$(CAP) bench/run.sh "$(RUN)" $(BENCH_PORT)

clean:
	rm -rf build $(H2O_BUILD)
