FOUNDATION_TESTS := library-imports.ss test.ss mat-fixtures.ss examples.ss benchmarks.ss \
                    record.ss datatype.ss match.ss for.ss control.ss utils.ss
COLLECTION_TESTS := iter.ss transducer.ss list.ss string.ss regex.ss vector.ss array.ss \
                    dlist.ss stack.ss queue.ss heap.ss hashset.ss treemap.ss treeset.ss \
                    rbtree-specialized.ss bittree.ss bitvec.ss dset.ss
SYSTEM_TESTS := system.ss system-user.ss system-filesystem.ss system-signal.ss system-process.ss \
                system-runtime-suite.ss file.ss path.ss glob.ss navigator.ss concurrency.ss fiber.ss
APPLICATION_TESTS := cli.ss rich.ss logging.ss benchmark.ss hash.ss digest.ss crypto.ss \
                     crypto-hardening.ss optional-openssl.ss optional-library.ss uuid.ss \
                     protobuf.ss protobuf-codegen.ss
PARSER_TESTS := parser.ss parser-regressions.ss parser-csv.ss parser-json5.ss parser-xml.ss \
                parser-toml.ss parser-elf.ss parser-wasm.ss
NET_TESTS := net-loader.ss net-operation.ss net-transfer.ss net-core.ss net-http-contract.ss \
             net-lws-reactor.ss net-lws-http2.ss net-lws-server.ss net-http-fiber.ss \
             net-lws-stress.ss net-http-stress.ss net-http.ss net-ftp.ss net-ssh.ss net-sftp.ss \
             net-scp.ss net-websocket.ss net-grpc.ss net-examples.ss net-errors.ss net-address.ss \
             net-dns.ss net-ip.ss net-docs.ss net-socket-datagram.ss net-uri.ss

SRCS_NON_NET_TEST := $(FOUNDATION_TESTS) $(COLLECTION_TESTS) $(SYSTEM_TESTS) \
                     $(APPLICATION_TESTS) $(PARSER_TESTS)
SRCS_TEST := $(SRCS_NON_NET_TEST) $(NET_TESTS)

# This workload consumes all scheduler worker threads for several seconds.
STRESS_TESTS := fiber-stress.ss
REGISTERED_TESTS := $(SRCS_TEST) $(STRESS_TESTS)

TEST_SELECTORS := test test-verbose
TEST_TARGETS := $(TEST_SELECTORS) test-all test-non-net test-release-package test-http-error-soak \
                test-cov test-optional-hash-linkage test-optional-library-loader \
                test-optional-library-linkage test-optional-library-build test-optional-native \
                test-lws-runtime-lock
REQUESTED_GOAL := $(or $(firstword $(MAKECMDGOALS)),$(.DEFAULT_GOAL))
EXTRA_GOALS := $(wordlist 2,$(words $(MAKECMDGOALS)),$(MAKECMDGOALS))

ifneq ($(filter $(TEST_TARGETS) list-tests,$(REQUESTED_GOAL)),)
MAKEFLAGS += --no-print-directory
endif

ifneq ($(filter $(TEST_SELECTORS),$(REQUESTED_GOAL)),)
ifneq ($(filter $(TEST_TARGETS) clean list-tests $(OTHER_MAKE_TARGETS),$(EXTRA_GOALS)),)
$(error specify only one Make target per invocation)
endif
INVALID_TESTS := $(filter-out $(REGISTERED_TESTS),$(EXTRA_GOALS))
ifneq ($(INVALID_TESTS),)
$(error unsupported test file(s): $(INVALID_TESTS))
endif
SELECTED_TESTS := $(EXTRA_GOALS)
ifneq ($(SELECTED_TESTS),)
# Make reports a repeated goal as already done, even with a silent recipe.
ifneq ($(words $(SELECTED_TESTS)),$(words $(sort $(SELECTED_TESTS))))
MAKEFLAGS += --silent
endif
.PHONY: $(SELECTED_TESTS)
$(sort $(SELECTED_TESTS)):
	@:
endif
else ifneq ($(EXTRA_GOALS),)
$(error specify only one Make target per invocation)
endif

.PHONY: list-tests
list-tests:
	@printf '%s\n' 'Default suites' \
	  '  Foundations' '    $(FOUNDATION_TESTS)' \
	  '  Collections and text' '    $(COLLECTION_TESTS)' \
	  '  System and concurrency' '    $(SYSTEM_TESTS)' \
	  '  Application libraries' '    $(APPLICATION_TESTS)' \
	  '  Parsers' '    $(PARSER_TESTS)' \
	  '  Networking' '    $(NET_TESTS)' \
	  'Opt-in suites' '  Scheduler stress' '    $(STRESS_TESTS)' \
	  'Examples' '  make test' '  make test vector.ss list.ss' '  make test-verbose fiber-stress.ss'
