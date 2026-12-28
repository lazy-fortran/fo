# Checks of programs

`fo lint` runs [fortcheck](https://github.com/lazy-fortran/fortcheck) over the project, without starting anything but the compiler for its
warnings. The sources of dependencies are read too, so that calls are followed into them, but only the project's own files are reported.

```text
app/main.f90:6:5: error: not allocated here: work
  6 |     work(1) = 1.0
    |     ^
app/main.f90:11:24: advice: all threads write this shared variable in the procedure: total [data-race]
```

| Report | Meaning |
| --- | --- |
| error | against the language, or wrong each time the statement is reached: values, memory, indices, integers beyond their range, broken contracts |
| advice | no mistake of the language, but better changed. The name of the rule stands behind it |

fortcheck decides what is reported, and `fo lint` says the same as the program `fortcheck`. fo adds the warnings of the compiler.

| Command | Files | Fails at |
| --- | --- | --- |
| `fo lint` | all | every error, advice and warning of the compiler |
| `fo check` | changed since the last commit | every error and advice, after the build and the affected tests |
| `fo test` | none, it only runs tests | |

| Option | Effect |
| --- | --- |
| `--strict` | report every place that is neither proven nor marked unsafe |
| `--fix` | remove unused imports |
| `--json` | errors under `language`, unused imports under `unused_imports`, other advice under `advice` |
| `--guard [BASE]` | fail on contracts removed or changed, assumptions or `unsafe` markers added and test tolerances loosened since BASE (default `origin/main`), unless a commit in BASE..HEAD has the trailer `Safety-sign-off: NAME` |

## Strict

`--strict` is meant for code written for it from the start, such as a kernel or a compiler. A report about a right place is settled by a
contract or by a clearer program. Pointers, parallel regions and calls to C cannot be proven. They need a line in their file with the reason
why they are right:

```fortran
!$fo unsafe(pointer): the list is owned by this module and freed in close_list
```

The kinds are `pointer`, `omp` and `ffi`. What strict does not cover yet stands in the
[README of fortcheck](https://github.com/lazy-fortran/fortcheck#readme), so passing is no proof. The
[levels](https://github.com/lazy-fortran/standard/blob/main/docs/safe-fortran.md) say which code uses which mode.

## Contracts

Contracts are comments, so every compiler builds the code:

```fortran
subroutine solve(m, lda, a)
    !$fo require(lda >= max(1, m))
```

A call that never fulfils it is an error. With `--strict`, a call that perhaps does not is reported too.
