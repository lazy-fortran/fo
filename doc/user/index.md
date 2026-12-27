title: User guide

## Commands

Run fo inside a directory that contains `fpm.toml` or `CMakeLists.txt`:

```text
fo build [--profile NAME]  build applications and examples
fo test [NAME ...]         build and run tests
fo test --only-changed     run tests affected by changed modules
fo run NAME [ARGS...]      build and run an application or example
fo run FILE.f90 [ARGS...]  run a scratch program against a CMake build tree
fo verify                  static checks, build, tests, lint, format check
fo check --json=compact    one bounded JSON object with build and test status
fo changed                 changed modules and their reverse dependents
fo graph [--dot]           module dependency graph
fo lint                    errors, races, contracts, compiler warnings
fo fmt [--check]           format sources or check formatting
fo clean [--cache]         remove the build tree (and the shared cache)
fo install [--prefix DIR]  install release builds of the applications
fo doc [--no-examples]     documentation site with fdoc
fo info                    backend, compiler and cache information
fo mcp-server              MCP JSON-RPC server on stdin/stdout
fo lsp                     language server: errors of unsaved text, with its modules
```

`fo help` lists all commands and options. Build output goes to `build/fo`;
running fpm in the same tree afterwards is safe.

## Continuous testing

Gremlin started through MCP stops when its server process exits unless
`lifetime: persistent` is requested. CLI watchers remain persistent by default;
on Linux or macOS, use `fo gremlin start --owner task` to stop a temporary watcher
with its parent process. A caller whose shell ends after each command, such as
a coding agent, uses `fo gremlin start --owner lease --lease-seconds N`: every
`status`, `wait`, `events` or `failures` read renews the lease, and the lane stops
once nobody has read it for N seconds (default 1800). Explicitly stop temporary
watchers when their work ends if the parent or server remains shared across tasks.
`fo gremlin wait` without `--until` or a cursor waits for the next event; the
response reports `next_cursor` and `next_lifecycle_cursor` for the following call.
`fo gremlin ACTION --help` lists the options of each action. Every lane also stops when
its project directory is deleted or its owner receives SIGTERM, and
`fo gremlin stop` and `status` still find a deleted project's lane by its path.
Without `--session`, `status` of a lane whose owner has exited reports that
owner's final state and diagnostic.

## Topics

- [Testing](testing.md): budgets, retries, cases, profiles
- [fpm and CMake projects](fpm-compatibility.md): supported manifest features
- [Cache, parallelism and linking](cache.md)
- [Documentation sites](documentation.md): `fo doc` and GitHub Pages
- [Checks of programs](safety.md): `fo lint`, its strict level and contracts

## Related projects

- [fpm](https://github.com/fortran-lang/fpm): the manifest format fo reads
- [ffc](https://github.com/lazy-fortran/ffc): compiler used by `--native` mode
- [fortcheck](https://github.com/lazy-fortran/fortcheck) and [fortfmt](https://github.com/lazy-fortran/fortfmt): the checks and the formatter in fo
- [fdoc](https://github.com/lazy-fortran/fdoc): documentation generator used by `fo doc`
