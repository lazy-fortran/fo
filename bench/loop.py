"""Time from an edit to the test result with fo, Go, Cargo and fpm.

    python3 bench/loop.py [fo Go Rust fpm]

Writes the same project of 200 units with 20 tests (UNITS, TESTS) in each
language into a new folder and prints the median seconds of each kind of edit. All caches lie in
that folder. FO_BIN names another fo, REPS the number of repetitions. FO_JOBS
limits fo only, so leave it unset for a comparison. fpm builds only the units
that tests use, the others build all of them.
"""
import os
import shutil
import statistics
import subprocess
import sys
import tempfile
import time

N, TESTS, F = int(os.environ.get("UNITS", 200)), int(os.environ.get("TESTS", 20)), 10
R = tempfile.mkdtemp(prefix="fo-loop-", dir=os.environ.get("TMPDIR", "/var/tmp"))
def w(p, t):
    p = f"{R}/{p}"; os.makedirs(os.path.dirname(p), exist_ok=True); open(p, "w").write(t)
up = lambda i: i // 2
leaves = [N - k for k in range(TESTS)]
def fortran(i, edit=0, extra=""):
    u = f"    use u{up(i):04}, only: up1 => u{up(i):04}_f1\n" if up(i) else ""
    t = f"module u{i:04}\n    use, intrinsic :: iso_fortran_env, only: dp => real64\n{u}    implicit none\n    private\n    public :: " + ", ".join(f"u{i:04}_f{j}" for j in range(1, F+1)) + (f", {extra}" if extra else "") + "\ncontains\n"
    for j in range(1, F+1):
        s = "x" if not up(i) or j > 1 else "up1(x)"
        t += f"""    pure function u{i:04}_f{j}(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        integer :: k
        y = {s}
        do k = 1, {j + 3}
            y = y + sin(y*k)/(1 + k*k) + {i + (edit if j == 2 else 0)}.0_dp
            if (y > 1000) y = y - 999
        end do
    end function u{i:04}_f{j}
"""
    if extra: t += f"    pure real(dp) function {extra}(x)\n        real(dp), intent(in) :: x\n        {extra} = x + 1\n    end function {extra}\n"
    return t + f"end module u{i:04}\n"
def go(i, edit=0, extra=""):
    t = f"package u{i:04}\n\nimport (\n\t\"math\"\n" + (f"\t\"loop/u{up(i):04}\"\n" if up(i) else "") + ")\n"
    for j in range(1, F+1):
        s = "x" if not up(i) or j > 1 else f"u{up(i):04}.F1(x)"
        t += f"\nfunc F{j}(x float64) float64 {{\n\ty := {s}\n\tfor k := 1; k <= {j+3}; k++ {{\n\t\ty += math.Sin(y*float64(k))/float64(1+k*k) + {i + (edit if j == 2 else 0)}\n\t\tif y > 1000 {{\n\t\t\ty -= 999\n\t\t}}\n\t}}\n\treturn y\n}}\n"
    if extra: t += f"\nfunc {extra.capitalize()}(x float64) float64 {{ return x + 1 }}\n"
    return t
def rust(i, edit=0, extra=""):
    t = ""
    for j in range(1, F+1):
        s = "x" if not up(i) or j > 1 else f"crate::u{up(i):04}::f1(x)"
        t += f"pub fn f{j}(x: f64) -> f64 {{\n    let mut y = {s};\n    for k in 1..={j+3} {{\n        y += (y * k as f64).sin() / (1 + k * k) as f64 + {i + (edit if j == 2 else 0)}.0;\n        if y > 1000.0 {{\n            y -= 999.0;\n        }}\n    }}\n    y\n}}\n"
    if extra: t += f"pub fn {extra}(x: f64) -> f64 {{ x + 1.0 }}\n"
    if i in leaves: t += f"#[cfg(test)]\nmod tests {{\n    #[test]\n    fn works() {{\n        assert!(super::f1(1.0) < 1.0e9);\n    }}\n}}\n"
    return t
for i in range(1, N+1):
    w(f"f/src/u{i:04}.f90", fortran(i)); w(f"g/u{i:04}/u.go", go(i)); w(f"r/src/u{i:04}.rs", rust(i))
shutil.copytree(f"{R}/f", f"{R}/p")
for d in "f", "p":
    w(f"{d}/fpm.toml", 'name = "loop"\n')
    for i in leaves:
        w(f"{d}/test/t{i:04}.f90", f"program t{i:04}\n    use, intrinsic :: iso_fortran_env, only: dp => real64\n    use u{i:04}, only: u{i:04}_f1\n    implicit none\n    if (.not. u{i:04}_f1(1.0_dp) < 1.0e9_dp) error stop 1\nend program t{i:04}\n")
w("g/go.mod", "module loop\n\ngo 1.27\n")
for i in leaves: w(f"g/u{i:04}/u_test.go", f"package u{i:04}\n\nimport \"testing\"\n\nfunc TestF1(t *testing.T) {{\n\tif !(F1(1) < 1e9) {{\n\t\tt.Fatal()\n\t}}\n}}\n")
w("r/Cargo.toml", '[package]\nname = "looprs"\nversion = "0.1.0"\nedition = "2024"\n'); w("r/src/lib.rs", "".join(f"pub mod u{i:04};\n" for i in range(1, N+1)))
env = dict(os.environ, GOCACHE=f"{R}/gocache", GOFLAGS="-mod=mod", GOTOOLCHAIN="local", CARGO_NET_OFFLINE="true", XDG_CACHE_HOME=f"{R}/xdg", FO_COMPILE_CACHE_DIR=f"{R}/foc", FO_CACHE_DIR=f"{R}/fo")
FO = os.environ.get("FO_BIN", os.path.expanduser("~/.local/bin/fo"))
tools = {"fo": ("f", [FO, "test"], fortran, "src/u{:04}.f90"), "Go": ("g", ["go", "test", "./..."], go, "u{:04}/u.go"),
         "Rust": ("r", ["cargo", "test", "-q", "--lib"], rust, "src/u{:04}.rs"), "fpm": ("p", ["fpm", "test"], fortran, "src/u{:04}.f90")}
def run(tool):
    d, cmd, *_ = tools[tool]
    t = time.perf_counter(); p = subprocess.run(cmd, cwd=f"{R}/{d}", env=env, capture_output=True, text=True); t = time.perf_counter() - t
    if p.returncode: print(tool, p.stdout[-1500:], p.stderr[-1500:]); sys.exit(1)
    return t
def put(tool, i, **k):
    d, _, make, path = tools[tool]; w(f"{d}/" + path.format(i), make(i, **k))
which = sys.argv[1:] or list(tools)
print(f"{'':32}" + "".join(f"{t:>9}" for t in which))
def row(name, action, reps=int(os.environ.get("REPS","3"))):
    out = []
    for t in which:
        ts = []
        for r in range(1, reps + 1):
            action(t, r); ts.append(run(t))
        out.append(statistics.median(ts))
    print(f"{name:32}" + "".join(f"{x:9.2f}" for x in out), flush=True)
row("first build and all tests", lambda t, r: None, 1)
row("nothing changed", lambda t, r: None)
row("body of a tested leaf", lambda t, r: put(t, N, edit=r))
row("body of the core unit", lambda t, r: put(t, 1, edit=r))
row("new procedure in the core unit", lambda t, r: put(t, 1, edit=r, extra=f"new{r}"), 2)
row("back to the first state", lambda t, r: (put(t, 1), put(t, N)), 1)

subprocess.run(["chmod", "-R", "u+w", R])
shutil.rmtree(R)
