# OpenBSD make with GNU make extensions

A fork of OpenBSD's `make(1)` adding GNU make features, each on its own
branch so it can be sent upstream on its own. `main` combines them with
the development tooling.

| Feature | Branch |
|---|---|
| Pattern rules (`%.o: %.c`) | `feature/pattern-rules` |
| `$^` automatic variable | `feature/automatic-vars` |
| `$(shell ...)` function | `feature/gnu-shell-func` |

```makefile
%.o: %.c                # pattern rule: builds foo.o from foo.c, ...
	cc -c $< -o $@

prog: a.o b.o           # $^: all prerequisites, without duplicates
	cc -o $@ $^

FILES = $(shell ls)     # output of a command, as with !=
```

Pattern rules chain, and the intermediate files built along the way are
removed at the end of the build unless listed in `.SECONDARY` or
`.PRECIOUS`. `make -dP` traces how targets are matched against them.

## Status

GNU make is the reference and passes all 40 tests. This fork passes 29;
the 11 others are known differences, each explained by the
`KNOWN_FAILURE` file of its test:

- the first matching pattern rule wins, not the one with the shortest stem
  (30)
- rules for one target with different prerequisites are merged (15)
- a target without prerequisites also runs the commands of a matching
  pattern rule (31)
- `.PHONY` targets go through pattern rules (32)
- a redefined `::` pattern rule keeps its first definition (10)
- the commands of an intermediate file run twice (40), and a second run
  rebuilds a chain whose intermediate file was removed (29)
- `.INTERMEDIATE` is not honored (17)
- `$*` keeps its BSD meaning instead of being the stem (39)
- pattern-specific variables (24) and static pattern rules (33) are not
  supported

Of the GNU make functions, only `$(shell ...)` is supported. The fork
passes OpenBSD's make(1) regression tests like the upstream make.

## Building and testing

On OpenBSD, with the OpenBSD source tree at `$SRC_ROOT` (default
`/usr/src`):

```sh
./scripts/build.sh                    # builds make/make
./scripts/test.sh                     # testsuite, then OpenBSD's regress
./scripts/test.sh gmake               # the testsuite with GNU make
./scripts/test.sh --branch feature/pattern-rules
```

`feature/*` branches have no `scripts/`: run main's copy on them.

```sh
git show main:scripts/test.sh > /tmp/test.sh
PATTERNS_ROOT=$PWD sh /tmp/test.sh
```

A test passes if its `make test` prints `[OK]`. A test with a
`KNOWN_FAILURE` file is expected to fail with this fork: `[XFAIL]`, or
`[XPASS]` once fixed, which fails the run until the file is removed.

To add a test, create `testsuite/NN-name/Makefile` on the branch of its
feature, with `all`, `test` (prints `[OK]` or `[KO]`) and `clean` targets.
It must pass with `gmake`. Input files it needs must be listed in
`.gitignore`.

## Branches

| Branch | Content |
|---|---|
| `upstream` | Mirror of OpenBSD's make, updated by `scripts/sync-upstream.sh` only |
| `feature/*` | One feature and its tests, based on `upstream` |
| `tooling/test-branch` | Scripts, README, `.gitignore` |
| `integration/all-features` | Everything merged, to validate |
| `main` | Fast-forward from integration only |

```sh
git checkout integration/all-features
git merge --no-ff feature/pattern-rules
./scripts/test.sh
git checkout main
git merge --ff-only integration/all-features
```

To follow OpenBSD, run `./scripts/sync-upstream.sh` on the integration
branch, then `git merge upstream` on each feature. The patch of one
feature is `git diff upstream feature/pattern-rules -- make/`;
`./scripts/diff-upstream.sh` writes the current checkout's to `diffs/`.

## License

Based on OpenBSD make, under the BSD license. See the source files for
copyright details.
