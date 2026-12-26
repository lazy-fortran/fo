# fo

fo builds and tests Fortran projects: parallel builds cached by content,
tests selected by changed modules, and continuous testing, for `fpm.toml` and
CMake projects.

**Documentation: <https://lazy-fortran.github.io/fo/>**

## Install

```bash
git clone https://github.com/lazy-fortran/fo
cd fo
fpm install --profile release --prefix ~/.local
```

## Example

```text
$ fo new hello && cd hello
Created project: hello
$ fo run hello
Hello from hello
$ fo test
fo: [1/1] PASS test_hello 1.51s
1 pass (1.51s wall)
```

## Guides

- [User guide](https://lazy-fortran.github.io/fo/page/user/index.html):
  commands, testing, fpm and CMake projects, documentation sites
- [Developer guide](https://lazy-fortran.github.io/fo/page/developer/index.html):
  building fo, tests, architecture
- [API reference](https://lazy-fortran.github.io/fo/lists/modules.html):
  modules and procedures

## Related projects

[dat](https://github.com/lazy-fortran/dat) records the runs of a finished program
and manages their data. Neither project needs the other. Its
[vision](https://github.com/lazy-fortran/dat/blob/main/VISION.md) shows how fo, dat and
other projects fit together.

MIT license, see [LICENSE](LICENSE).
