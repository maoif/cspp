make-short-flags = $(firstword -$(MAKEFLAGS))

ifneq ($(word 2,$(MAKECMDGOALS)),)
$(error specify only one Make target per invocation)
endif

run-locked-goal = exec $(MAKE) --no-print-directory TEST_FIXTURES_LOCKED=1 -- '$(subst ','"'"',$(1))'

# Submakes inherit the open lock descriptor from the recipe that acquired it.
ifeq ($(TEST_FIXTURES_LOCKED),1)
lock-test-fixtures = :
else
# Use the same inode across worktrees, even when their TMPDIR values differ.
# Print and query modes run recursive recipes without needing the lock.
define lock-test-fixtures
case '$(make-short-flags)' in -*[nq]*) ;; *) \
  lock=/tmp/cspp-test-fixtures.lock; \
  if [ ! -e "$$lock" ]; then \
    (umask 022; set -C; : > "$$lock") 2>/dev/null || :; \
  fi; \
  if [ ! -f "$$lock" ]; then \
    printf '%s\n' "expected a fixture lock file at $$lock" >&2; \
    exit 1; \
  fi; \
  exec 9<"$$lock" || exit 1; \
  flock -x 9 || exit $$? ;; \
esac
endef
endif
