"""End-to-end fuzz: generate -> structural check -> GnuCOBOL compile -> run."""
import os, random, subprocess, sys, tempfile, time
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from cobsmith import Cobsmith, check_program

ROOT = r"C:\Users\iladi\.unsloth\studio\sandbox\__LOCALID_Xkjdy5N\unsloth-tmp\gnucobol-dl\out\gnucobol-3.1.2-windows-mingw-x64"
env = dict(os.environ)
# Windows env keys are case-insensitive; keep a single PATH entry that
# includes the GnuCOBOL bin dir (needed at compile time and for the
# runtime DLLs of the generated executables).
_path_key = next((k for k in env if k.upper() == "PATH"), "Path")
env[_path_key] = os.path.join(ROOT, "bin") + ";" + env.get(_path_key, "")
env["COB_CONFIG_DIR"] = ROOT + "/share/gnucobol/config"
env["COB_COPY_DIR"] = ROOT + "/share/gnucobol/copy"
env["COB_LIBRARY_PATH"] = ROOT + "/lib"

N = int(sys.argv[1]) if len(sys.argv) > 1 else 100
start = int(sys.argv[2]) if len(sys.argv) > 2 else 1
ok = cfail = rfail = to = 0
work = tempfile.mkdtemp(prefix="cobfuzz")
for seed in range(start, start + N):
    rng = random.Random(seed)
    stmts = rng.choice([10, 25, 40, 80, 150, 300])
    gen = Cobsmith(rng, stmts, tables=rng.random() < 0.85)
    text = gen.generate(f"COBRAND-{seed:08d}", f"seed={seed}")
    cbl = os.path.join(work, f"p{seed}.cbl")
    with open(cbl, "w", newline="") as f:
        f.write(text)
    err = check_program(text)
    if err:
        print(f"seed {seed}: STRUCT {err}"); cfail += 1; continue
    cobc = os.path.join(ROOT, "bin", "cobc.exe")
    r = subprocess.run([cobc, "-x", "-o", os.path.join(work, f"p{seed}.exe"), cbl],
                       capture_output=True, text=True, env=env, timeout=120)
    if r.returncode != 0:
        cfail += 1
        print(f"seed {seed}: COMPILE\n{r.stdout[:600]}{r.stderr[:600]}")
        continue
    ok += 1
    try:
        rr = subprocess.run([os.path.join(work, f"p{seed}.exe")],
                            capture_output=True, text=True, env=env, timeout=15)
        rfail += 0 if rr.returncode == 0 else 1
        if rr.returncode != 0:
            print(f"seed {seed}: RUN rc={rr.returncode} {rr.stderr[:200]}")
    except subprocess.TimeoutExpired:
        to += 1
        print(f"seed {seed}: TIMEOUT (run exceeded 15s)")
print(f"\nOK={ok} COMPILE_FAIL={cfail} RUN_FAIL={rfail} TIMEOUT={to} / {N}")
