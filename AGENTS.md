# Project Overview

Chez Scheme Programming Platform (CSPP) provides libraries for Chez Scheme, plus a build system
and package manager for Chez Scheme.
The build system and package manager part are not implemented yet.

## Versioning And Release Policy

cspp versioning/tagging: major.minor.patch@chezMajor-chezMinor-chezPatch.,
or `(major minor patch chez-major chez-minor chez-patch)`.
Git tags use `major.minor.patch@chezMajor-chezMinor-chezPatch`, such as
`0.0.0@10-4-1`.


## Coding requirements

Create all worktrees under `.worktrees`; prefix wroktree name with date.
Preserve worktree after merging.

No keyword arguments in procedure definition,
only `lambda` and `case-lambda`.
ChezScheme does not support keyword arguments.

Public API parameter names should be meaningful.

Use the `pcheck` macro on public (exported) APIs to do type checking.
E.g.,

```scheme
(lambda (w x y z)
  (pcheck ([string? x] [natural? y] [bytevector? w z])
          (todo)))
```

`pcheck` is defined in `(cspp utils)`.
It should in general ONLY used to check arguments.

Public APIs must have documentation right above the implementation code,
in this format, for procedures and macros:

```scheme
#|proc:func
The `func` procedure does ...
|#
(define func (...))

#|macro:define-xxx
The `define-xxx` macro does ...
|#
(define-syntax define-xxx (...))
```

The documentation uses markdown style, and its indentation should be the same as that of the code below.
The documentation must explain what the procedure/macro/defined name does.
For procedures, it must explain the meaning of each parameter, and what the return value is.
For procedural parameters, describe the intended behavior of the procedures.
Each line of the documentation must not exceed 100 characters.

To make a single long source file more readable, use this to describe a
block of code (no indentation needed):

```
;;;;===----------------------------------------------------------------------===
;;;; description of a group of APIs
;;;;===----------------------------------------------------------------------===
```

You can use ChezScheme extensions, not just r6rs APIs.
ChezScheme doc can be found [here](https://cisco.github.io/ChezScheme/csug/csug.html),
and in repo's ChezScheme submodule.

Read existing code to get a basic understanding of the coding style.

You should check whether parenthese are balanced for each Scheme file/script you write.

When writing negative test code, also write comment describing the error case being tested.
Use newline to seperate each testcase.

When opening a port, make sure it's closed after usage.

For public APIs that are higher-order functions, their doc must describe
the signature of their function arguments.

Group exports in libraries when they are many.
Write library imports one library per line.
CSPP libraries import Chez through `(cspp chez)`. The utility implementation may import only
Chez's original `sleep` under a private name; it must not export that binding.
Import utilities as `(cspp utils)` without selecting individual names.

Do not by default add design docs, specs, plans, handoffs to git.

For sub-agent execution, only spwan one agent at a one.

## Build cspp

When a new lib is finished under `src/cspp/`, add an import entry
in `src/cspp.ss` so it can be automatically compiled when compiling
`src/cspp.ss`.

Put production C code under `src/cspp/c/<component>/`.
Put C and Scheme test fixtures under `tests/<component>/fixtures/`.

In project root directory, **always** run `make clean && make` to build project.
Run `make run` to enter the CSPP REPL, or alternatively,
run the `cspp` script.

By default, `make` is equal to `make release`.
`make debug` and `make coverage` is also available.

## Run test code

Run `make test` from the root or `tests/` to run the default suites. Use
`make test vector.ss list.ss` to select suites in order and `make list-tests`
to see the registered suites. Give Make at most one command target per invocation.

Each testcase in `mat` form must return either `#t` to indicate success or
`#f` to indicate failure.

Both test modes print `testing <suite>.ss` when a suite starts. Quiet tests also print
`compiling <suite>.ss` when a suite is compiled and replay diagnostics for failures.
Use `make test-verbose` to see completion markers and full suite output,
including expected error messages.

In case of `make coverage`, a coverage report is printed after test run. 

## Git commit message format

If modifications are localized in a certain subsystem (e.g., net), then the
commit message format should look like:

```
net: things done in the commit
```

If there are multiple lines of changes, list them using ordered list:

```
net:
1) ...
2) ...
3) ...
```

For changes related to the build system or other places not related to the code,
write the message without a subsystem prefix, e.g.,

```
Update launch script to support both REPL and script mode.
```

Refer to `git log` to learn the patterns.

## Macros

TODO

## FFI

Use `foreign-procedure` to bind foreign C functions in Scheme.
Use `foreign-callalble` to define Scheme procedures that can be called
outside Scheme, e.g., in C.

See existing code for usages of `foreign-procedure`.
Notice me if you want to use `foreign-callalble`.

Use `__collect_safe` to declare that garbage collection is allowed concurrently with the foreign procedure.
See ChezScheme doc for details.

## Docs

TODO

## Performance

Use fixnum arithemtic when the value range is known and small.
Fixnum range can be obtained by `(most-positive-fixnum)` and `(most-negative-fixnum)` in Chez.

Prefer preallocating objects (string, vector, bytevector and others) than appending them sequentially.

Prefer `make-list-builder` from `(cspp list)` to build up a list than `cons` and `reverse` to avoid allocations.
But `cons` is usually faster.

Use `call/cc` and continuation operations carefully, as it has performance overhead.
Use `call/1cc` if possible.
Always comment the use of `call/cc` using `;;`.

Append benchmark numbers in commit message for performance optimization changes.

## About some files

`src/cspp.ss`:
this file defines the default language environment and is the build entry point.
It re-exports only chez, utils, control, match, adt, list, string, vector, for, and iter.
Other public libraries must be imported explicitly by users.

Add new top-level libraries to its ordinary import list so compiling `src/cspp.ss`
recursively compiles them. Add to its re-exports only when changing the default environment
intentionally. `compile-whole-library` retains all reachable libraries for explicit imports
in `cspp.lib`, including the experimental fiber and parser combinator libraries.

`src/cspp-launcher.ss`:
`cspp` cli template, whose content is filled when building `cspp` executable.

`cspp`:
a cspp/ChezScheme script that uses the system ChezScheme executable to load `cspp.lib` and make CSPP available.

You as an agent usually do not have to modify `src/cspp.ss` and `cspp`.


## Bytevector APIs

Avoid implement your own procedures to access bytevector data.
ChezScheme support these procedures to access bytevector data at different lengths and endianness:

```scheme
;; The bytevector-u8-ref procedure returns the byte at index k of bytevector, as an octet.
(bytevector-u8-ref bv k)
;; The bytevector-s8-ref procedure returns the byte at index k of bytevector, as a (signed) byte.
(bytevector-s8-ref bv k)

;; XXX can be one of u16,s16,u24,s24,u32,s32,u40,s40,u48,s48,u56,s56,u64,s64.
;; bytevector-XXX-ref reads an unsigned/signed number as long as XXX indicates,
;; and bytevector-XXX-set! writes an unsigned/signed number v as long as XXX indicates,
;; starting from index k, with given endianness, from or to bytevector bv.
;; endianness can be (native-endianness), (endianness big) or (endianness little).
(bytevector-XXX-ref bv k endianness)
(bytevector-XXX-set! bv k v endianness)

;; XXX can be one of u16,s16,u24,s24,u32,s32,u40,s40,u48,s48,u56,s56,u64,s64.
;; bytevector-XXX-ref reads an unsigned/signed number as long as XXX indicates,
;; and bytevector-XXX-set! writes an unsigned/signed number v as long as XXX indicates,
;; starting from index k, with current machine's native endianness, from or to bytevector bv.
(bytevector-XXX-native-ref bv k)
(bytevector-XXX-native-set! bv k v)

;; These procedures return the inexact real number object
;; that best represents the IEEE-754 single-precision number
;; represented by the four bytes beginning at index k.
(bytevector-ieee-single-native-ref bv k)
(bytevector-ieee-single-ref bv k endianness)

;; These procedures store an IEEE-754 single-precision representation of x into
;; elements k through k + 3 of bytevector, and return unspecified values.
(bytevector-ieee-single-native-set! bv k v)
(bytevector-ieee-single-set! bv k v endianness)

;; These procedures return the inexact real number object
;; that best represents the IEEE-754 double-precision number
;; represented by the eight bytes beginning at index k.
(bytevector-ieee-double-native-ref bv k)
(bytevector-ieee-double-ref bv k endianness)

;; These procedures store an IEEE-754 double-precision representation of x into
;; elements k through k +7 of bytevector, and return unspecified values.
(bytevector-ieee-double-native-set! bv k v)
(bytevector-ieee-double-set! bv k v endianness)

```
