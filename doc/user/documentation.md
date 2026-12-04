title: Documentation sites

`fo doc` builds a project's documentation site with
[fdoc](https://github.com/lazy-fortran/fdoc), a FORD-compatible generator
written in Fortran. Example programs run first and write figures and output
that the pages include.

```text
$ fo doc
fo doc: example basic_plots
fo doc: build/doc/index.html
```

## Settings

fdoc reads its own `[extra.fdoc]` table in `fpm.toml`. fo adds the
`[extra.fo.doc]` table:

```toml
[extra.fdoc]
project = "mylib"
src_dir = ["./src"]
page_dir = "./doc"
front_page_file = "README.md"

[extra.fo.doc]
examples = ["basic_plots", "scatter_demo"]   # run in this order
```

A CMake project without `fpm.toml` uses a FORD project file `ford.md` and
names its example targets in the metadata:

```text
project: mylib
src_dir: ./src
page_dir: ./doc
fo_doc_examples: basic_plots scatter_demo
```

## Steps

1. `build/doc-media/` is emptied and filled with the files of the project's
   `media_dir`, if it sets one.
2. `fo build`, then each listed example or app target runs with
   `build/doc-media/` as its working directory. Its standard output goes to
   `build/doc-media/<name>.txt`.
3. fdoc runs with `media_dir` set to `build/doc-media/` and writes
   `build/doc/`, or the project's `output_dir`.

Any failure stops `fo doc` with a nonzero exit code. `fo doc --no-examples`
skips step 2.

## Pages

A page shows a figure an example wrote with
`![Basic plots](|media|/basic_plots.svg)`. A line `{!example/basic_plots.f90!}`
alone inside a fenced code block brings in the source, and
`{!build/doc-media/basic_plots.txt!}` the output.

## fdoc

fo uses `fdoc` from `PATH`. Otherwise it builds the pinned commit of
[lazy-fortran/fdoc](https://github.com/lazy-fortran/fdoc) once with
`fo install` into `~/.cache/fo/tools/fdoc/<commit>` (under `FO_CACHE_DIR` if
set). `fo doc --help` names the commit.

## GitHub Pages

`.github/workflows/docs.yml` in the project:

```yaml
name: docs
on:
  push:
    branches: [main]
  workflow_dispatch:
permissions:
  pages: write
  id-token: write
  contents: read
jobs:
  docs:
    uses: lazy-fortran/fo/.github/workflows/pages.yml@main
```

Enable Pages for workflow deployments once:

```bash
gh api -X POST repos/OWNER/REPO/pages -f build_type=workflow
```

The reusable workflow runs in the `gcc:16` image and installs fo at `main`.
Then it

- installs the Debian packages of the `apt-packages` input and of
  `.github/ci/apt-packages` (one per line),
- runs `.github/ci/doc-deps` if the project has it, which may append to
  `$GITHUB_ENV` and `$GITHUB_PATH` for the following steps,
- runs `fo doc` and deploys `build/doc` (input `output-dir` if the project sets
  `output_dir`).

```yaml
jobs:
  docs:
    uses: lazy-fortran/fo/.github/workflows/pages.yml@main
    with:
      apt-packages: libcairo2-dev
```
