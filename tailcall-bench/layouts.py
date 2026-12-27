#!/usr/bin/env python3
"""Compare versions of runtime/interp.c, averaging out the effect of code layout.

    ./layouts.py [--cc CC] [--layouts N] [--reps N] [--cpu N] COMMIT COMMIT...

Moving the instructions around in memory changes timings as much as many
optimizations do, so comparing one build of each version is meaningless. Here
interp.c is compiled once per commit, then linked N times with the instructions
in a random order; versions are compared over all their layouts. The confidence
intervals come from resampling the layouts.

The commits must have the tail-call interpreter and only differ by interp.c.
Run it from a tree built with --enable-tail-call-interp and the same compiler,
after ./run.sh compile. Needs clang and lld to link (any interp.c compiler).
"""
import argparse, math, os, random, resource, statistics, subprocess, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
SRC = os.path.dirname(HERE)
BENCHES = ["fib 30", "tak 6", "ack 3 7", "loop 8000000", "nqueens 9",
           "sieve 500000 2", "lists 1000 300", "binarytrees 13",
           "spectralnorm 120"]
CFLAGS = ("-O2 -fno-strict-aliasing -fwrapv -pthread -ffunction-sections "
          "-DCAMLDLLIMPORT= -DIN_CAML_RUNTIME").split()

p = argparse.ArgumentParser()
p.add_argument("--cc", default="cc")
p.add_argument("--layouts", type=int, default=8)
p.add_argument("--reps", type=int, default=3)
p.add_argument("--cpu", type=int, default=2)
p.add_argument("commits", nargs="+")
a = p.parse_args()
rng = random.Random(1)
tmp = tempfile.TemporaryDirectory()

def sh(*cmd):
    return subprocess.run(cmd, check=True, capture_output=True, text=True,
                          cwd=SRC).stdout

def build(i, commit):
    base = f"{tmp.name}/{i}"
    with open(base + ".c", "w") as f:
        f.write(sh("git", "show", f"{commit}:runtime/interp.c"))
    sh(a.cc, *CFLAGS, "-Iruntime", "-c", base + ".c", "-o", base + ".o")
    syms = [l.split()[-1] for l in sh("nm", base + ".o").splitlines()]
    syms = sorted(s for s in syms if s.startswith(("instr_", "block_")))
    if not syms:
        raise SystemExit(f"{commit}: not a tail-call interpreter")
    for k in range(a.layouts):
        rng.shuffle(syms)
        with open(f"{base}.{k}.order", "w") as f:
            f.write("\n".join(syms) + "\n")
        sh("clang", "-fuse-ld=lld", "-pthread", "-Wl,-E",
           f"-Wl,--symbol-ordering-file={base}.{k}.order",
           "-Wl,--no-warn-symbol-ordering", "-o", f"{base}.{k}",
           "runtime/prims.o", base + ".o", "runtime/libcamlrun.a",
           *sh("sed", "-n", "s/^BYTECCLIBS *= *//p", "Makefile.config",
               "Makefile.build_config").split())

def cpu_time(i, k, bench):
    name, *args = bench.split()
    r0 = resource.getrusage(resource.RUSAGE_CHILDREN)
    out = subprocess.run([f"{tmp.name}/{i}.{k}", f"{HERE}/build/{name}.byte",
                          *args], check=True, capture_output=True).stdout
    r1 = resource.getrusage(resource.RUSAGE_CHILDREN)
    if outputs.setdefault(bench, out) != out:
        raise SystemExit(f"outputs differ on {bench}")
    return r1.ru_utime + r1.ru_stime - r0.ru_utime - r0.ru_stime

versions = range(len(a.commits))
layouts = range(a.layouts)
for i in versions:
    build(i, a.commits[i])

os.sched_setaffinity(0, {a.cpu})
os.environ["OCAMLRUNPARAM"] = "s=1M"
outputs, best = {}, {}
for _ in range(a.reps):
    jobs = [(i, k, b) for i in versions for k in layouts for b in BENCHES]
    rng.shuffle(jobs)
    for j in jobs:
        best[j] = min(best.get(j, math.inf), cpu_time(*j))

def speedup(i, benches):
    """Speed-up of version i over the previous one, with 95% interval"""
    x, y = ([statistics.mean(math.log(best[v, k, b]) for b in benches)
             for k in layouts] for v in (i - 1, i))
    mean = statistics.mean
    boot = sorted(mean(rng.choices(x, k=len(x))) - mean(rng.choices(y, k=len(y)))
                  for _ in range(4000))
    return "%.3fx [%.3f, %.3f]" % tuple(
        map(math.exp, (mean(x) - mean(y), boot[100], boot[3900])))

for i in versions[1:]:
    print(f"{a.commits[i]} vs {a.commits[i-1]}: speed-up [95% interval]")
    for b in BENCHES:
        print(f"  {b:16} {speedup(i, [b])}")
    print(f"  {'geomean':16} {speedup(i, BENCHES)}")
    print(f"  {'without loop':16} "
          + speedup(i, [b for b in BENCHES if not b.startswith("loop")]))
