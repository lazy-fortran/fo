title: Developer guide

## Build and test

```bash
git clone https://github.com/lazy-fortran/fo
cd fo
fo build                  # or: fpm build, for a first fo
fo test NAME              # one focused test
fo test --only-changed    # tests affected by the working tree
fo test --all             # also the slow tests
```

Tests are Fortran programs under `test/` that drive a built `fo` as a
subprocess. Each one is fast and checks behaviour that fails without its
change.

## Contributing

- [AGENTS.md](https://github.com/lazy-fortran/fo/blob/main/AGENTS.md): product
  boundary, code ownership and test rules
- [PLAN.md](https://github.com/lazy-fortran/fo/blob/main/PLAN.md): current work
  and issue ownership
- [Goal-driven development](https://github.com/lazy-fortran/fo/blob/main/doc/GOAL_DRIVEN_DEVELOPMENT.md)

Small verified changes go to `main`. CI runs in the merge queue and nightly.

## Architecture

- [Architecture](architecture.md): build model, fpm and CMake contracts, test
  selection, agent interfaces
- [bench/README.md](https://github.com/lazy-fortran/fo/blob/main/bench/README.md): optional performance audits
