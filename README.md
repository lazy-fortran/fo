# fo

fo builds and tests Fortran projects with `fpm.toml` or `CMakeLists.txt`, and does nothing twice.
What is compiled or has passed is reused until something it reads changes, also in another checkout.

```text
$ fo test
23 tests passed (23 run, 0 unchanged, 1.39 s)
$ fo test
23 tests passed (0 run, 23 unchanged, 0.02 s)
```

## Install

```sh
git clone https://github.com/lazy-fortran/fo && cd fo
fpm install --profile release
```

`fo fmt` and `fo lint` call [fortfmt](https://github.com/lazy-fortran/fortfmt) and
[fortcheck](https://github.com/lazy-fortran/fortcheck), `fo doc` calls
[fdoc](https://github.com/lazy-fortran/fdoc). `fo install` in their checkouts puts them beside fo.

## Commands

| Command | Effect |
|---|---|
| `fo build [NAME...]` | compiles the programs |
| `fo test [NAME...]` | runs the tests that have not passed yet, `NAME` may contain `*` |
| `fo run NAME [ARG...]`, `fo FILE.f90` | builds and runs a program or a single file |
| `fo check` | build, tests, language and format |
| `fo lint`, `fo fmt` | language, format, `--changed` for files that git calls changed |
| `fo update` | newest commits of the dependencies, kept if the tests pass |
| `fo install`, `fo doc`, `fo new`, `fo clean` | release programs, documentation, a new project, removal of the build |
| `fo hook` | tests every push of the repository before it leaves |

`fo help` lists the options. The programs are in `build/fo/bin`.

## Speed

Time in ms to build all programs and tests on an Apple M3 Ultra with GNU Fortran 16.2, against the main branch
of fpm of 2026-12-28 built with OpenMP:

| | fortfmt fpm | fo | fortstd fpm | fo | fortgp (OpenMP) fpm | fo |
|---|---:|---:|---:|---:|---:|---:|
| everything | 824 | 614 | 5470 | 4679 | 3632 | 1631 |
| nothing changed | 97 | 10 | 112 | 20 | 1216 | 20 |
| one file changed | 434 | 166 | 511 | 64 | 1732 | 197 |
| second checkout | 857 | 47 | 5622 | 109 | 3714 | 119 |

The changed file gets a new comment, so its users stay as they are.

## Tests

A test is a program in `test/` that ends with an error if something is wrong. It runs again when its program or
one of the files of the project that are not compiled changes. Settings in `fpm.toml` narrow this down:

```toml
[extra.fo]
inputs = ["data", "test/cases.txt"]     # all that tests read, also files that do not exist yet
test-timeout = 120                      # seconds
slow-test-timeout = 1800
raise-pins = true                       # newest commits of own dependencies, asked every 30 minutes
last-step = "make_command"              # program of the project that `fo build --release` runs when anything has changed

[extra.fo.test-groups]
slow = { tests = ["long_*"] }             # only with --all, like all names that end with _slow
gpu = { tests = ["gpu_*"], inputs = ["kernels"] }

[extra.fo.test-args]
test_table = ["data/table.csv"]
```

A test that reads its own source files or files outside the project needs them in `inputs`.
A test that ends with status 77 is skipped: it cannot run here, its first line says why.
Environment variables are not tracked, `fo test --again` runs everything.

A program with many cases can have them run in parallel and kept one by one. With `FO_TEST_LIST=1` it prints a
line `fo-case NAME` for each and stops, with `FO_TEST_CASE=NAME` it runs that one.

## Results

Compiled files and passed tests are in `~/.cache/fo`, at most 5 GiB (`FO_CACHE_SIZE`). `FO_CACHE_DIR` names another
folder. Dependencies are there once for each commit, and `build/fo/dependencies/NAME` leads to them.

MIT license, see [LICENSE](LICENSE).
