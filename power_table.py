"""Power table from runs/hits_*.csv (power_sim.R, one row per simulated study). Usage: python3 power_table.py [runs_dir]
Refuses (exit 1) while any runs/log_*.log lacks its EXIT line or has a non-zero one. Each cell: power with its Monte Carlo
standard error and the number of simulated studies."""
import csv, glob, os, re, sys, collections, math
d = sys.argv[1] if len(sys.argv) > 1 else os.path.join(os.path.dirname(os.path.abspath(__file__)), "runs")
bad = []
for f in sorted(glob.glob(os.path.join(d, "log_*.log"))):
    m = re.findall(r"^EXIT (\d+)$", open(f).read(), re.M)
    if not m: bad.append(f"{os.path.basename(f)}: still running")
    elif m[-1] != "0": bad.append(f"{os.path.basename(f)}: exit {m[-1]}")
if bad: print("INCOMPLETE:\n" + "\n".join(bad)); sys.exit(1)
cells = collections.defaultdict(lambda: collections.defaultdict(list))   # (P, h3, ctrl) -> column -> [0/1]
for f in glob.glob(os.path.join(d, "hits_*.csv")):
    _, P, h3, ctrl, _ = os.path.basename(f)[:-4].split("_")
    for r in csv.DictReader(open(f)):
        for k, v in r.items():
            if v in ("TRUE", "FALSE"): cells[(int(P), h3, ctrl)][k].append(v == "TRUE")
            elif k.endswith("dropped"): cells[(int(P), h3, ctrl)][k].append(int(v) > 0)
if not cells: print("no hits_*.csv in", d); sys.exit(1)
def fmt(x):
    if not x: return "not run"
    p = sum(x) / len(x); return f"{100*p:.0f}% ± {100*math.sqrt(p*(1-p)/len(x)):.1f} (n={len(x)})"
cols = [("H1", "H1"), ("H2a_llama", "H2a Llama vs gpt-5.5"), ("H2a_gemma", "H2a Gemma vs gpt-5.5"), ("H2a_both", "H2a both"),
        ("H2b_llama", "H2b Llama"), ("H2b_gemma", "H2b Gemma"), ("H3", "H3 (LRT, 100 bootstrap draws)"),
        ("h1_dropped", "H1 fits with a dropped term"), ("h2_dropped", "studies with a dropped H2 term")]
print("| Participants | Controls | " + " | ".join(c[1] for c in cols) + " |")
print("|---" * (len(cols) + 2) + "|")
for (P, h3, ctrl) in sorted(cells, key=lambda k: (k[2], k[0], k[1])):
    c = cells[(P, h3, ctrl)]
    print(f"| {P} | {'60% (prereg)' if ctrl == 'default' else f'{float(ctrl):.0%}'} | " + " | ".join(fmt(c.get(k, [])) for k, _ in cols) + " |")
print("\n± is one Monte Carlo standard error. H3 rows come from separate runs at 260 only.")
