# Safety checks

`fo lint` runs FortFront's static safety analysis over every project source in
module dependency order. Each file reads the summaries of the modules it uses,
so a program is checked from its entry point through all its calls. Sources of
fetched dependencies (`build/dependencies/NAME` for fpm, `build/_deps/NAME-src`
for CMake FetchContent) supply the summaries of the modules the project uses
and are not reported. Results are cached by file content, the summaries read
and the fo executable. The design,
the diagnostic codes and the Rust and Go comparison are in FortFront's
[safety analysis note](https://github.com/lazy-fortran/fortfront/blob/main/docs/architecture/SAFETY_ANALYSIS.md).
gfortran, flang or ifx build the code as before; directives are comments.

Values that are missing, memory that is not there and indices outside the bounds are also checked by
[fortcheck](https://github.com/lazy-fortran/fortcheck), within one file and only if they are wrong each time. These are errors without a
code, `--no-safety` does not turn them off, and they stand for the finding 801 to 806 on the same line.

```text
app/main.f90:6:5: warning [802 allocation] m_e may not be allocated when update uses it at physics.f90:9 (call chain main > update)
0 safety error(s), 1 safety warning(s)
```

| Option | Effect |
| --- | --- |
| (default) | definite findings are errors and fail `fo lint`; possible findings of codes that meet the precision target are warnings |
| `--possible=CODES` | also report possible findings 802, 804, 806, 808, 810 and 812 (comma-separated codes); off by default until their sampled precision reaches 90 % |
| `--all` | report every possible finding |
| `--strict` | report every possible finding and fail unless everything is proven or marked, see below |
| `--no-safety` | skip the safety checks |
| `--library-roots` | public module procedures are also entry points |
| `--unsafe-inventory` | count marked and unmarked unsafe sites per kind, with reasons |
| `--json` | findings under `"safety"` |
| `--guard [BASE]` | fail on contracts removed or changed, assumptions or `unsafe` markers added and test tolerances loosened since BASE (default `origin/main`), unless a commit in BASE..HEAD has the trailer `Safety-sign-off: NAME` |

Code that is safe only by an argument the analysis cannot make carries a marker
with a mandatory reason, like a Rust `SAFETY:` comment:

```fortran
subroutine bump()
    !$fo unsafe(global): counter shared by design, called outside parallel regions
    hits = hits + 1
end subroutine bump
```

`fo lint --strict` fails on everything the analysis leaves open:

- every definite and possible finding, except possible races and pointer lifetimes in files marked `unsafe(omp)` or
  `unsafe(pointer)`,
- every unsafe site without a marker, as counted by `--unsafe-inventory`,
- every file or procedure the analysis cannot read, such as one with `goto` or `entry`.

Passing is not yet a proof: an index, substring or product about which the analysis knows nothing is not reported
([fortfront#3175](https://github.com/lazy-fortran/fortfront/issues/3175)).

It is meant for code written for it from the start, such as a kernel or a compiler. A possible finding that is a false alarm is
settled by a contract or by a clearer program. The [levels](https://github.com/lazy-fortran/standard/blob/main/docs/safe-fortran.md)
say which code uses which mode.

Contracts are comments as well, checked by the analysis and, when it cannot
decide them, by z3 if it is on `PATH`:

```fortran
subroutine solve(m, lda, a)
    !$fo require(lda >= max(1, m))
```

A violated contract is an error (817), an unproven one a warning (818). z3 also
discharges element writes of parallel loops (812) when no other iteration
references the written elements.

C interoperability (`bind(c)`, `type(c_ptr)`, `c_loc`, `c_f_pointer`) belongs
in modules named `*_ffi` that carry `!$fo unsafe(ffi): reason`, and only the
wrapper module of the same name without `_ffi` uses them; other places are
errors (831), or warnings (832) in a file marked `unsafe(ffi)`.

The kinds are `ffi` (C interoperability), `pointer`, `global` (unprotected
mutable module state) and `omp` (a parallel region whose safety is not
provable). `--unsafe-inventory` reports the markers and the sites that would
still need one.
