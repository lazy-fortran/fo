# Fast staged pre-commit checks

`fo hook pre-commit --bounded [--json]` validates the **index**, including partially staged
files. Git `write-tree` freezes its identity; a private index materializes that
exact tree in an owned sibling directory. Initialized submodules are checked out
at their staged gitlink commits. Unstaged and untracked project files are never
substituted for staged files. The working tree and real index are unchanged.
Relative sibling dependencies retain their normal paths. Temporary execution
uses the caller's private TMPDIR under `/var/tmp`; owned views are removed.

A commit that stages only documentation or images (`.md`, `.markdown`, `.rst`,
`.adoc`, `.png`, `.jpg`, `.jpeg`, `.gif`, `.svg`, `.pdf`) builds and tests
nothing, provided no other tracked file, such as a build script that installs
a page, names one of them. Such a commit changes no build or test input.

The small MVP reuses the native formatter, backend, project impact selection,
input inventory and shared store. No new scheduler or test registry:

1. Check staged Fortran formatting with the same implementation as `fo fmt
   --check`. It never rewrites or re-stages files. Format intentionally, inspect
   the diff, re-stage exactly the committed paths, repeat the same commit.
2. Look up a build-and-fast-test receipt for the staged view's exact logical
   input closure, compiler/configuration/environment and Fo driver identity.
   Git's tree ID accompanies the result. An incomplete input inventory never
   yields a cache hit. Build artifacts alone never prove tests passed.
3. On a miss, the staged build is mandatory. The bounded commit command shares
   one approximately ten-second wall budget across configuration, compilation,
   tests, cancellation and cleanup. A failure or missing verification blocks
   the commit and directs explicit preparation with `fo hook pre-commit --prepare`.
4. Run fast affected cases in model order within the remaining normal budget,
   using the same conservative impact model as `fo test --only-changed`.
   Unknown impact widens selection. A failing completed test blocks. Slow,
   excluded cases are **DEFERRED to merge_group CI**. A killed or unrun fast
   case is never PASS and blocks the bounded commit command. No wait for active Gremlin work,
   graph ranking, sampling or full suite in the hook. Fo Git acquisition is
   restricted to local files; acquire dependencies before committing. The
   bounded hook and explicit preparation add the disconnected flags to the existing CMake configuration
   identity and disables FetchContent downloads and updates. A project that is
   already configured contributes its populated dependency source roots to that
   identity, so the bounded staged copy builds against the dependencies the
   project holds instead of acquiring new ones. The ordinary CMake hook instead
   fetches what the staged commit pins (see below). Acquire prerequisites
   with normal `fo build` before explicit hook preparation;
   arbitrary project configure scripts retain responsibility for their own network contract.

The existing shared store holds a small atomic full-tier receipt only after the build and
**every** fast model case passed. Gremlin publishes the same receipt at green
quiescence only after checking every fast case's current closure digest against
its PASS index; a scoped lane is insufficient by itself. A hook's affected subset
cannot create a full-tier receipt. This deliberately conservative reuse may miss
when CMake inputs cannot be relocated; correctness takes precedence over a hit.
Explicit preparation stores a distinct receipt in the same store, keyed by the
same input identity and the complete policy-selected fast case names. Bounded
hook checks can reuse this receipt; the ordinary CMake hook builds in its shared
online view, whose identity differs. Changing label policy to select different fast
cases invalidates it. Excluded tests are never recorded as passed.
The snapshot itself and native model loading still cost time on a receipt hit;
millisecond latency is a target to measure, not a promised constant.

The ordinary manual command retains a 10-second shared test budget, a
900-second mandatory build cap and a 1-second fast-test warning threshold.
`fo hook pre-commit --prepare [--json]` selects all fast cases allowed by the
current label policy, including cases outside the affected subset. It gives
each case the time limit configured by `fo.hookBuildCap` instead of sharing the short test budget.
Slow and default-excluded cases remain deferred. A failed, timed out or
incomplete fast case fails preparation without writing a receipt. Preparation
cannot be combined with `--bounded` or the internal `--view` option. The
bounded commit command cancels owned work after `fo.hookDeadline` seconds
(default eight), reserving about two seconds for process drainage and snapshot
cleanup. Raising `fo.hookBudget` does not extend this deadline. Configure the
limits per repository:

```sh
git config fo.hookBudget 10
git config fo.hookDeadline 8
git config fo.hookBuildCap 900
git config fo.hookFastThreshold 1
```

When both manifests exist, a CMake cache whose home directory matches the
checkout establishes CMake as its build authority. The hook reuses populated
dependency source roots from that build, including header-only roots referenced
by its File API metadata. Set `FO_CMAKE_BUILD_DIR` for a nondefault build directory;
staged build outputs remain private. The CMake hook invokes the project's own
CMake build rules, including compile launchers. Native fpm hook builds share
Fo's object cache across successive staged views and with the checkout.

A CMake build tree is not relocatable, so the ordinary CMake hook keeps one
staged view per repository, `.fo-staged-<name>` beside its main checkout, shared
by all its worktrees. Its private index lives in the common Git directory, and
each commit rewrites only the files whose staged content differs, so CMake and
Ninja recompile exactly what changed and reconfigure only when a build input
changed. A lock in the common Git directory serializes commits of different
worktrees. Changing the compilers reconfigures that build as CMake itself does.
The bounded hook keeps its owned temporary views.

That shared build populates FetchContent dependencies itself, into its own
`build/_deps`, at the revisions the staged commit pins; CMake fetches a
dependency once and updates it exactly when its pinned reference changes. It
never builds against the dependency checkouts of a developer's own build tree,
which may hold other revisions, unless the project's CMake code points there.

The staged configure takes its compilers from `CC`, `CXX` and `FC` when set,
otherwise from the cache of the checkout's configured build, otherwise from the
project's presets and CMake's own search; a configure that fetches a missing
dependency follows the same order. The hook prints the chosen toolchain in one line.

A CMake project without `fpm.toml` whose configured build enables no Fortran
(its cache records no `CMAKE_Fortran_COMPILER`) keeps its Fortran files as data,
for example a compiler's test inputs. The hook then reports that and checks
nothing, because such a build may need generated files the index does not hold.
A linked worktree without its own configured build uses that of its main
checkout. A commit that first enables Fortran is checked once the project is
reconfigured.

Projects can apply their native fast-test label policy with Git configuration.
For example, a project whose fast CTest target excludes reference comparisons
can use:

```sh
git config fo.hookExcludeLabels 'slow|regression|performance|scalability'
```

`fo.hookIncludeLabels` applies the corresponding inclusion filter. Each
comma-separated entry is a label expression, with the same matching rules as
`fo test -L` and `fo test -LE`. The result reports label exclusions.

A project whose configure step needs generated sources that are not tracked
names the command that writes them; it runs in the staged view before the
backend is detected, within `fo.hookBuildCap`:

```sh
git config fo.hookPrepare ./build0.sh   # LFortran: version file, parser, ASR headers
```

Commits that stage only documentation, images or hosted CI configuration
(`.github/`, `.gitlab/`, `.forgejo/`, `.gitlab-ci.yml`) build nothing, unless
another file names them.

Fast test invocations record elapsed time and warn by name above the threshold;
this is advisory, not a new classification database. Mark slow tests using the
existing declarations (they remain available explicitly outside the hook):

```toml
# fpm.toml; plain fpm ignores this optional metadata.
[extra.fo.test-groups]
slow = { tests = ["test_expensive", "test_reference_*"] }
```

```cmake
set_tests_properties(test_expensive PROPERTIES LABELS slow)
```

A CMake project can also keep a whole label out of the commit tier, which suits
cases that need a reference checkout or a network and therefore can never pass
inside a commit. Each comma-separated entry is handled as one `-LE` argument of
`fo test`, so the usual CMake idiom is one alternation:

```sh
git config fo.hookExcludeLabels "slow|regression|performance|scalability"
git config fo.hookIncludeLabels "unit"
```

JSON contains the staged tree, build verdict, cache hit, fast PASS count,
deferred count/names, slow warnings, exit code and a human summary. Names are
bounded to 32 per list with explicit truncation flags; diagnostics are bounded.
A one-line human verdict always includes the deferred count. Partial coverage
is never called full verification. Before marking a PR ready, require a green
Gremlin generation on its exact head covering the full affected set. The repo's
native CMake/CTest or fpm merge-group CI remains the final guarantee.

## Hook chain and tool choices

The shared global hook invokes the bounded mode after staged hygiene, then the repo's
own hook/framework. No Fo installation is required to use CMake/fpm or commit:
missing Fo or gitleaks prints one hint and skips that tool. Missing optional
framework executables warn too. A cached release hint is advisory, refreshed
only during installation, with a 24-hour validity; hooks never fetch releases.

Runtime ranges below are planning estimates for a few staged files, not measured
guarantees. Install/pin tools ahead of commits; no network setup in hooks.

| Repo/files | Per commit | Typical warm time |
| --- | --- | --- |
| Fortran fpm/CMake | staged native format check; exact receipt or build + fast affected tests | overall target ~10 s; larger builds need explicit preparation |
| Python | `ruff check`, `ruff format --check`; focused tests only if cheap | ~0.05–1 s |
| Shell | `shellcheck`, `shfmt -d` on staged scripts | ~0.05–1 s |
| YAML/Actions | YAML parse/lint; `actionlint` on staged workflows | ~0.05–1 s |
| All | staged secret/size/type/whitespace checks | ~0.05–1 s |

[pre-commit](https://pre-commit.com/) is mature, pins hook environments and checks
staged contents by temporarily stashing unstaged changes. First-run environment
installation belongs outside the commit loop. [prek](https://prek.j178.dev/running-hooks/)
is a compatible alternative with the same staged/stash semantics.
[Lefthook](https://lefthook.dev/configuration/run/) passes staged filenames;
[`stage_fixed`](https://lefthook.dev/configuration/stage_fixed/) opts into `git add`
after fixes. Filenames alone do not establish staged **contents**. Fo isolates
an [index tree](https://git-scm.com/docs/git-write-tree) instead; [Git hook semantics](https://git-scm.com/docs/githooks)
define exit status as the local commit veto. Check-only formatting avoids partial
staging surprises. Hooks are optional local feedback, never the CI guarantee.

[Bazel](https://bazel.build/remote/caching) keys actions by declared inputs,
commands and environment. [Pants](https://www.pantsbuild.org/stable/docs/using-pants/advanced-target-selection)
selects changed targets and transitive dependents. [Nx](https://nx.dev/docs/features/ci-features/affected)
combines affected selection with cache inputs. The common lesson is conservative
input closure and separate test results, rather than mtime or a cached build.

Fortran choices: [fprettify](https://github.com/fortran-lang/fprettify) changes
whitespace; [findent](https://sourceforge.net/projects/findent/) handles indentation
and fixed/free conversion. [Fortitude](https://fortitude.readthedocs.io/en/stable/linter/)
provides fast configurable static checks and opt-in fixes. Fo's native `fmt` and
cheap `lint` avoid extra runtime dependencies; deeper AST analysis stays opt-in.
[LFortran AST/ASR checks](https://docs.lfortran.org/en/usage/) are useful compiler
checks but require the project's supported language/features and module closure;
they are not a mandatory second compiler in the pre-commit layer.
[CTest labels](https://cmake.org/cmake/help/latest/prop_test/LABELS.html) provide the
existing CMake slow-tier tagging mechanism.
