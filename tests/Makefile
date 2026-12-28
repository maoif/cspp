.ONESHELL:
.DEFAULT_GOAL := test
ROOT_DIR := ..

include test-files.mk
include test-fixtures.mk

ifeq ($(REQUESTED_GOAL),list-tests)
# The shared listing recipe needs no build settings or fixture lock.
else ifneq ($(TEST_FIXTURES_LOCKED),1)
# Read the root build settings only after acquiring the fixture lock.
.PHONY: $(REQUESTED_GOAL)
$(REQUESTED_GOAL):
	+@$(lock-test-fixtures)
	$(run-locked-goals)
else

ROOT_OPTIONS_FILE := $(ROOT_DIR)/.cspp-build-options
ifeq ($(wildcard $(ROOT_OPTIONS_FILE)),)
$(error root build options are missing; run make from the repository root first)
endif

ROOT_OPTIONS := $(shell cat "$(ROOT_OPTIONS_FILE)")
ROOT_NATIVE_OPTIONS_FILE := $(ROOT_DIR)/.cspp-native-options.mk
ifeq ($(wildcard $(ROOT_NATIVE_OPTIONS_FILE)),)
$(error root native build settings are missing; run make from the repository root first)
endif
include $(ROOT_NATIVE_OPTIONS_FILE)
define root_option
$(strip $(patsubst $(1)=%,%,$(filter $(1)=%,$(ROOT_OPTIONS))))
endef

BUILD_VARIANT := $(call root_option,VARIANT)
BUILD_TEST_OPTIMIZE_LEVEL := $(if $(filter 0,$(call root_option,o)),0,2)
TEST_COMPILER_SCRIPTS := ../tools/compile-test.ss ../tools/compiler-options.ss
TEST_COMPILER_ARGUMENTS := 'o=$(BUILD_TEST_OPTIMIZE_LEVEL)' 'd=$(call root_option,d)'
COVERAGE_ENABLED := $(if $(filter coverage,$(BUILD_VARIANT)),1,)

NET_TEST_SUPPORT := $(addprefix net/fixtures/,net-common.ss net-ftp-common.ss \
                    net-ftp-server-process.ss net-ssh-common.ss net-lws-fixture.ss \
                    net-socket-fixture.ss net-tls-fixture.ss)

OBJS_TEST := $(SRCS_TEST:.ss=.so)
ifeq ($(REQUESTED_GOAL),test-non-net)
TEST_OBJS := $(SRCS_NON_NET_TEST:.ss=.so)
else
TEST_OBJS := $(if $(SELECTED_TESTS),$(SELECTED_TESTS:.ss=.so),$(OBJS_TEST))
endif

TEST_OUTPUT := $(if $(filter test-verbose test-http-error-soak,$(REQUESTED_GOAL)),verbose,quiet)

HTTP_ERROR_SOAK_SECONDS ?= 300
HTTP_ERROR_SOAK_TESTS := net-http net-lws-http2 net-lws-server
HTTP_ERROR_SOAK_OBJS := $(addsuffix .so,$(HTTP_ERROR_SOAK_TESTS))

WEBSOCKETS_ENABLED := $(shell sed -n 's/^\#define CSPP_WITH_WEBSOCKETS //p' \
                                   $(ROOT_DIR)/src/cspp/c/build-config.h)
export MAT_FIXTURE_CC := $(CC)
export MAT_FIXTURE_CPPFLAGS := $(CPPFLAGS)
export MAT_FIXTURE_LDFLAGS := $(LDFLAGS)
export MAT_FIXTURE_WEBSOCKETS_CFLAGS := $(RESOLVED_WEBSOCKETS_CFLAGS)
export MAT_FIXTURE_WEBSOCKETS_LIBS := $(RESOLVED_WEBSOCKETS_LIBS)
export MAT_FIXTURE_OPENSSL_CFLAGS := $(RESOLVED_OPENSSL_CFLAGS)
export MAT_FIXTURE_OPENSSL_LIBS := $(RESOLVED_OPENSSL_LIBS)

define compile-test
stdout=$@.build.stdout; stderr=$@.build.stderr; \
../cspp --script=../tools/compile-test.ss -- $(TEST_COMPILER_ARGUMENTS) -- \
  $(1) >"$$stdout" 2>"$$stderr"; \
status=$$?; \
if [ $$status -ne 0 ] || [ "$(TEST_OUTPUT)" = verbose ]; then \
  cat "$$stdout"; \
  cat "$$stderr" >&2; \
fi; \
rm -f "$$stdout" "$$stderr"; \
exit $$status
endef

mat.so: mat.sls mat/fixtures/test-timeout.ss ../cspp ../cspp.lib $(TEST_COMPILER_SCRIPTS)
	@$(if $(filter verbose,$(TEST_OUTPUT)),printf '%s\n' '== compiling mat.sls ==';) \
	$(call compile-test,mat.sls)

# Keep source prerequisites distinct from the .ss command-line pseudo-goals.
$(OBJS_TEST) $(STRESS_TESTS:.ss=.so): %.so: ../tests/%.ss mat.so $(NET_TEST_SUPPORT) ../cspp.lib \
	../cspp $(TEST_COMPILER_SCRIPTS)
	@$(if $(filter quiet,$(TEST_OUTPUT)),printf '%s\n' 'compiling $(basename $(@F)).ss';) \
	$(call compile-test,"$(basename $@).ss" mat.so)

library-imports.so: library/fixtures/library-foundation-process.ss

digest.so: digest-process.py

crypto-hardening.so: crypto-envelope-memory.py crypto/fixtures/crypto-envelope-memory.ss
crypto-hardening.so: crypto-thread-process.py crypto/fixtures/crypto-thread-process.ss
crypto-hardening.so: crypto-continuation-process.py crypto/fixtures/crypto-continuation-process.ss
crypto-hardening.so: crypto-input-process.py crypto/fixtures/crypto-input-process.ss

parser.so parser-csv.so parser-json5.so parser-xml.so parser-toml.so parser-elf.so \
parser-wasm.so: parser/fixtures/parser-external-tools.ss

parser.so parser-csv.so parser-json5.so parser-xml.so parser-toml.so parser-wasm.so \
parser-regressions.so parser-elf.so: parser/fixtures/parser-test-support.ss

parser.so: parser/fixtures/parser-scheme-regressions.ss
parser-csv.so: parser/fixtures/parser-csv-regressions.ss
parser-json5.so: parser/fixtures/parser-json5-regressions.ss
parser-xml.so: parser/fixtures/parser-xml-regressions.ss
parser-toml.so: parser/fixtures/parser-toml-regressions.ss
parser-wasm.so: parser/fixtures/parser-wasm-regressions.ss

parser-elf.so: parser/fixtures/parser-elf-regressions.ss $(wildcard data/elf-review/*.elf)

parser-wasm.so: data/wasm-core3.wat data/wasm-core3.wasm

system-runtime-suite.so: $(wildcard system/fixtures/system-runtime*.ss) \
                         system/fixtures/system-native-faults.ss

system-process.so: $(wildcard system/fixtures/system-process-*.ss) \
                   system/fixtures/system-native-cleanup.ss system/fixtures/system-live-pipeline-stdout.ss

system-user.so: system/fixtures/system-user-thread.ss

file.so: $(wildcard file/fixtures/*.ss)

fiber.so: fiber/fixtures/fiber-quantum-process.ss fiber/fixtures/fiber-inherited-timer-process.ss

test.so: mat/fixtures/test-benchmark-close-error-process.ss

mat-fixtures.so: mat/fixtures/mat-requires-fixture.ss

net-ftp.so: net/fixtures/net-ftp-startup-process.ss

.PHONY: test test-verbose test-all test-non-net

test-all: test

.PHONY: test-release-package
test-release-package:
	@cd .. && ./cspp --script=tests/integration/release-package.ss

define test-cleanup
cleanup() {
  rm -f *.out *.stdout *.stderr *.build.stdout *.build.stderr *.covout
}
endef

define prepare-test-run
$(test-cleanup)
workspace= runner= cancelled=
cancel() {
  cancelled=$${cancelled:-$$1}
  # A signal can arrive after the runner starts and before its PID is saved.
  if [ -z "$$runner" ]; then return; fi
  trap '' HUP INT TERM
  kill -TERM "$$runner" 2>/dev/null || :
  wait "$$runner" || :
  exit "$$cancelled"
}
trap 'cancel 129' HUP; trap 'cancel 130' INT; trap 'cancel 143' TERM
endef

define start-test-run
teardown() {
  trap '' HUP INT TERM
  cleanup
  test -z "$$workspace" || rm -rf -- "$$workspace"
}
trap teardown EXIT
cleanup
if [ -n "$$cancelled" ]; then exit "$$cancelled"; fi
# Let mktemp return its pathname even if the recipe receives a group signal.
workspace=$$(trap '' HUP INT TERM; exec mktemp -d) || exit "$${cancelled:-1}"
run_suites() {
  if [ -n "$$cancelled" ]; then exit "$$cancelled"; fi
  ../cspp --script=../tools/run-tests.ss -- "$$@" & runner=$$!
  if [ -n "$$cancelled" ]; then cancel "$$cancelled"; fi
  status=0
  wait "$$runner" || status=$$?
  runner=
  return "$$status"
}
endef

test test-verbose test-non-net: mat.so $(TEST_OBJS) ../tools/run-test.ss ../tools/run-tests.ss
	@$(prepare-test-run)
	$(start-test-run)
	run_suites "$(TEST_OUTPUT)" "$(COVERAGE_ENABLED)" "$$workspace" $(TEST_OBJS)

.PHONY: test-http-error-soak
test-http-error-soak: mat.so $(HTTP_ERROR_SOAK_OBJS) ../tools/run-test.ss ../tools/run-tests.ss
	@$(prepare-test-run)
	case "$(HTTP_ERROR_SOAK_SECONDS)" in \
	  ''|*[!0-9]*) \
	    printf '%s\n' "HTTP_ERROR_SOAK_SECONDS must be a positive integer" >&2; exit 2 ;; \
	esac
	@if [ "$(HTTP_ERROR_SOAK_SECONDS)" -le 0 ]; then \
	  printf '%s\n' "HTTP_ERROR_SOAK_SECONDS must be a positive integer" >&2; exit 2; \
	fi
	$(start-test-run)
	start=$$(date +%s); deadline=$$((start + $(HTTP_ERROR_SOAK_SECONDS))); round=0; \
	while :; do \
	  round=$$((round + 1)); \
	  for base in $(HTTP_ERROR_SOAK_TESTS); do \
	    printf '%s\n' "== soak round $$round: $$base.so =="; \
	    mkdir -- "$$workspace/suite" || exit 1; \
	    run_suites "$(TEST_OUTPUT)" "" "$$workspace/suite" "$$base.so" || exit 1; \
	    rm -rf -- "$$workspace/suite"; \
	  done; \
	  now=$$(date +%s); \
	  if [ $$now -ge $$deadline ]; then \
	    printf '%s\n' "completed $$round soak rounds in $$((now - start)) seconds"; \
	    break; \
	  fi; \
	done

.PHONY: test-cov
test-cov: $(SRCS_TESTS)
	echo todo

.PHONY: test-optional-hash-linkage
test-optional-hash-linkage:
	@./optional-hash-linkage.sh

.PHONY: test-optional-library-loader
test-optional-library-loader:
	@./optional-library-loader.sh

.PHONY: test-optional-library-linkage
test-optional-library-linkage:
	@./optional-library-linkage.sh

.PHONY: test-optional-library-build
test-optional-library-build:
	@./optional-library-build.sh

.PHONY: test-optional-native
test-optional-native:
	@python3 ../tools/test-optional-native.py --sentinels
	@../cspp --script=integration/optional-library-runtime.ss

.PHONY: test-lws-runtime-lock
test-lws-runtime-lock:
ifeq ($(WEBSOCKETS_ENABLED),1)
	@CC='$(CC)' CPPFLAGS='$(CPPFLAGS)' LDFLAGS='$(LDFLAGS)' \
	  LWS_CFLAGS='$(RESOLVED_WEBSOCKETS_CFLAGS) $(RESOLVED_OPENSSL_CFLAGS)' \
	  LWS_LIBS='$(RESOLVED_WEBSOCKETS_LIBS) $(RESOLVED_OPENSSL_LIBS)' \
	  CHEZ_INCLUDE_DIR='$(dir $(realpath ../.chezscheme-install/bin/scheme))' \
	  sh ./test-lws-runtime-lock.sh
endif

.PHONY: clean
clean:
	@$(test-cleanup)
	cleanup
	rm -f *.so lws-http2-fixture

endif
