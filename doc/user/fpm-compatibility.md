title: fpm compatibility and CMake projects

## fpm projects

fo implements the common [fpm](https://fpm.fortran-lang.org) project contract
with its own cache and output. Supported manifest features:

- library, application, test and example source trees
- automatic and explicit `[[executable]]`, `[[test]]` and `[[example]]` target
  names
- path, Git, registry and development dependencies
- link libraries and compiler flags. Flags for the sources of one package stand in
  `[extra.fo] flags`, because released fpm rejects them under `[build]`
- C preprocessor macros
- Fortran source form, implicit typing and implicit external settings
- the OpenMP metapackage
- `build.auto-executables = false` with explicit `[[executable]]` selection
- release, debug and sanitizer profiles
- `[features]` and `[profiles]` with `--profile NAME` and `--features a,b`: the
  `default` profile joins debug and release, a custom profile or an explicit
  feature list stands alone, and a profile the manifest defines replaces fo's
  built-in profile flags. Compiler- and OS-specific variants apply in fpm's
  order. A feature may set `flags`, `link-time-flags`, dependencies,
  preprocessor, `build`, `fortran`, `library` and `install` keys. `c-flags`,
  `cxx-flags` and feature-declared executables, tests and examples stop with a
  message, as do the `features` and `profile` keys of a dependency.

`fo run` accepts the fpm-style options `--target`, `--example`, `--profile` and
`--flag`.

Build artifacts live under `build/fo`; applications and examples are also
available in `build/fo/app`. This fixed path avoids depending on fpm's
compiler-flag hash directories. fo does not write fpm's digest metadata, so
running fpm after fo is safe.

### Dependencies

Git dependencies are fetched with Git and built by fo. Namespaced registry
dependencies are resolved from a local fpm registry tree, without fpm or
network access. fo reads `[registry] path` from
`~/.local/share/fpm/config.toml`; `FO_FPM_CONFIG_FILE` selects another
configuration file (absolute path). A registry package lives under
`path/namespace/name/version`. An explicit `v` selects that version; without
`v` the latest numeric version is chosen. Remote registries, authentication
and publishing are not supported and fail with an explicit message.

The `blas`, `hdf5` and `netcdf` metapackages resolve through pkg-config, in
fpm's provider order. Homebrew installs OpenBLAS and LAPACK keg-only, outside
pkg-config's default search path; fo appends their `opt/*/lib/pkgconfig`
directories under `HOMEBREW_PREFIX`, `/opt/homebrew`, `/usr/local` and
`/home/linuxbrew/.linuxbrew` to `PKG_CONFIG_PATH` after any directories already
set there, for itself and the commands it starts.

### Installation

`fo install` builds the applications with the release profile and installs
them under `prefix/bin`. Installing examples, tests, libraries and module files
is not supported.

### fo-specific settings

Settings that fpm does not know live under `[extra.fo]`, which fpm ignores.
See [testing.md](testing.md) for test budgets, retries and arguments, and
[architecture](../developer/architecture.md#fpm-contract) for input fixtures, library tiers and test groups.

### Newest dependencies

```toml
[extra.fo]
raise-pins = true
```

`fo build`, `fo test` and `fo check` then ask the repositories of the project's
own owner for their newest commit, all at once, for at most one second and at
most every five minutes. If one is newer, fo writes it as `rev` into
`fpm.toml` and says so. If the project, with its tests, builds only without
it, the old commit comes back and fo names the dependency and the first error.
That commit is not tried again until another dependency moves. Without a
network the pins stay. Dependencies of other owners, tags and branches stay
too.

`--locked` or `FO_LOCKED=1` keeps all pins, as builds of releases and CI need.
`fo update --pins --working` raises the pins that pass the tests at any time.

## CMake projects

If no `fpm.toml` is found, fo searches parent directories for
`CMakeLists.txt`. It configures with Ninja and runs tests with CTest.
`FO_CMAKE_ARGS` passes extra configure arguments and `FO_JOBS` sets build and
test parallelism.

fo configures again only when its configure arguments change. Otherwise
Ninja's regeneration rule reruns CMake when a CMake input has changed. fo
compiles the sources of plain executable and static-library targets itself,
through its cache, into `build/.fo-native-cmake/obj`. It then writes these
targets' libraries and executables where CMake puts them. Other targets go to
`cmake --build`. Ninja does not know fo's objects, so a direct `ninja` in the
same tree compiles its own objects and relinks these targets. The next `fo
build` writes them again. `FO_CMAKE_DELEGATE_BUILD=1` leaves the whole build to
CMake.

Configure arguments that a checkout always needs, such as a compiler or Python
interpreter path, persist in its Git configuration, which its linked worktrees
share:

```bash
git config fo.cmakeArgs "-DPython3_EXECUTABLE=/usr/bin/python3"
```

Builds, tests, Gremlin lanes and the commit hook pass them before
`FO_CMAKE_ARGS`, so the environment can still add to or override them. A
running Gremlin lane reads them when it starts.

A directory that contains both files uses CMake if the top-level
`CMakeLists.txt` unconditionally enables testing with `include(CTest)` or
`enable_testing()`; a call inside `if()`, `foreach()` or a function does not
count, since it may register no tests. Otherwise fo uses `fpm.toml`.
`FO_BACKEND=cmake` or `FO_BACKEND=fpm` selects the backend explicitly.

## Native ffc mode

```text
fo build --native [-o PROGRAM] SOURCE...
fo run --native SOURCE [ARGS...]
```

This mode compiles the given sources with
[ffc](https://github.com/lazy-fortran/ffc) 0.1.0 or newer instead of a project
build.
