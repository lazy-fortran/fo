# fo

One idea carries the program: compiling, archiving, linking and testing are actions, and the key of an action is
the hash of its command and of the contents of all it reads. An action runs only if there is no result for its key.
So there is no list of affected tests, no comparison with a commit and no file time that decides.

| Module | Content |
|---|---|
| `fo_commands` | arguments and commands |
| `fo_project`, `fo_toml` | `fpm.toml` and dependencies |
| `fo_fetch`, `fo_update` | git, commits of dependencies |
| `fo_files` | contents, modules, includes and C names of the sources |
| `fo_build`, `fo_compiler` | the actions and their order |
| `fo_store` | results of all projects of a user |
| `fo_test`, `fo_cases` | choice and run of tests |
| `fo_cmake` | cmake and ctest with kept passes |
| `fo_check`, `fo_doc` | calls of fortfmt, fortcheck and fdoc |
| `fo_push` | the test before a push |

Rules:

- `fpm.toml` stays the format of fpm, and fpm can always build fo.
- The only dependency is fortstd. Formatter, checker and documentation are programs that fo starts.
- A result may never be reused if something it read has changed. A doubt costs time, not correctness.
- What a compiler or the state file means changes only with a new `STATE_FORM` or a new number in the key.
- No scheduler, server, sandbox or package manager.
- A new option replaces something or is needed by a project that exists.

`fpm build && build/gfortran_*/app/fo test` or an installed `fo test` tests fo with itself. `test/test_fo.f90` makes a
small project for each case, changes one thing and looks at what happens. A defect gets a case there first.
`fpm` and `fo` have to build it with GNU Fortran on Linux and macOS.
