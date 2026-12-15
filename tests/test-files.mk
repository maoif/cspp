NET_TESTS := net-operation.ss net-transfer.ss net-core.ss net-http-contract.ss net-lws-reactor.ss \
             net-lws-http2.ss \
             net-lws-server.ss \
             net-http-fiber.ss net-lws-stress.ss net-http-stress.ss \
             net-http.ss net-ftp.ss \
             net-ssh.ss net-sftp.ss \
             net-scp.ss net-websocket.ss net-grpc.ss net-examples.ss

SRCS_TEST := library-imports.ss test.ss mat-fixtures.ss examples.ss benchmarks.ss record.ss datatype.ss match.ss for.ss control.ss utils.ss system.ss system-user.ss system-filesystem.ss system-signal.ss system-process.ss system-runtime-suite.ss iter.ss transducer.ss file.ss path.ss glob.ss navigator.ss \
             list.ss string.ss regex.ss vector.ss array.ss dlist.ss stack.ss queue.ss heap.ss \
             hashset.ss treemap.ss treeset.ss rbtree-specialized.ss \
             bittree.ss bitvec.ss dset.ss \
             concurrency.ss fiber.ss \
             cli.ss rich.ss logging.ss benchmark.ss hash.ss digest.ss crypto.ss crypto-hardening.ss \
             optional-openssl.ss \
             optional-library.ss net-loader.ss uuid.ss \
             protobuf.ss protobuf-codegen.ss \
             $(NET_TESTS) \
             parser.ss parser-regressions.ss parser-csv.ss parser-json5.ss parser-xml.ss \
             parser-toml.ss parser-elf.ss parser-wasm.ss \
             net-errors.ss net-address.ss net-dns.ss net-ip.ss net-docs.ss \
             net-socket-datagram.ss net-uri.ss

SRCS_NON_NET_TEST := $(filter-out net-%.ss,$(SRCS_TEST))

# These workloads are intentionally opt-in because they consume all scheduler
# worker threads for several seconds. Run one with `make test TEST_FILES=fiber-stress.ss`.
STRESS_TESTS := fiber-stress.ss

ifneq ($(filter test test-all,$(or $(MAKECMDGOALS),$(.DEFAULT_GOAL))),)
INVALID_TEST_FILES := $(filter-out $(SRCS_TEST) $(STRESS_TESTS),$(TEST_FILES))
ifneq ($(strip $(INVALID_TEST_FILES)),)
$(error unsupported test file(s): $(INVALID_TEST_FILES))
endif
endif
