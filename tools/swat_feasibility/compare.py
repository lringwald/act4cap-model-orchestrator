"""Compare the reference and re-weighted SWAT+ runs of the HRU re-weighting feasibility test.

Checks, written to <out>/comparison.json and <out>/comparison.md:
  1 untouched HRUs: HRU outputs of every HRU outside units A, B and C, test vs reference (expected identical)
  2 clone: the cloned HRU has output rows in the test run
  3 aggregation: landscape-unit outputs vs the sub_frac-weighted sum of their HRUs' outputs, per run, for units
    A, B, C and 20 control units; shows whether SWAT+ uses the edited weights, and what it does with unit C's
    reference fractions that sum to less than 1
  4 routing units: routing-unit outputs test / reference for A, B, C and the controls

SWAT+ output CSV: line 1 title, line 2 column names, line 3 units, then data; numeric columns follow `name`.
No value is filled: a missing file or column is reported as missing.

usage: python compare.py <run_ref> <run_test> <changes.json> <out folder>
"""
import json, sys
from pathlib import Path
import numpy as np
import pandas as pd

REF, TEST, CHG, OUT = map(Path, sys.argv[1:5])
chg = json.loads(CHG.read_text())
A, B, C = chg["unit_A"], chg["unit_B"], chg["unit_C"]
CLONE = chg["clone"]["id"]
HRU_FILES = ["hru_wb_aa", "hru_nb_aa", "hru_ls_aa", "hru_pw_aa"]
LSU_FILES = {"lsunit_wb_aa": "hru_wb_aa", "lsunit_nb_aa": "hru_nb_aa", "lsunit_ls_aa": "hru_ls_aa", "lsunit_pw_aa": "hru_pw_aa"}
RU_FILE = "ru_aa"
result = {"units": {"A": A, "B": B, "C": C}, "clone": CLONE, "missing": []}


def ru_ids(run):
    """routing-unit name -> id from that run's rout_unit.def."""
    m = {}
    for ln in (run / "rout_unit.def").read_text().splitlines()[2:]:
        p = ln.split()
        if len(p) >= 2 and p[0].isdigit():
            m[p[1]] = int(p[0])
    return m


def out_csv(run, name):
    f = run / f"{name}.csv"
    if not f.exists() or f.stat().st_size == 0:
        result["missing"].append(f"{run.name}/{f.name}")
        return None
    d = pd.read_csv(f, skiprows=[0, 2], skipinitialspace=True)
    d.columns = [c.strip() for c in d.columns]
    if "name" not in d.columns:
        raise SystemExit(f"{f}: no name column: {list(d.columns)[:10]}")
    if "unit" not in d.columns:
        # ru_aa.csv has no unit column: map its names to ids with that run's rout_unit.def (rtu00010 is id 1)
        ids = d["name"].astype(str).str.strip().map(ru_ids(run))
        if ids.isna().any():
            raise SystemExit(f"{f}: names not in rout_unit.def: {d['name'][ids.isna()].head().tolist()}")
        d.insert(0, "unit", ids.astype(int))
    num = list(d.columns[list(d.columns).index("name") + 1:])
    d[num] = d[num].apply(pd.to_numeric, errors="coerce")
    return d.set_index("unit")[num]


def expand(tokens):
    out, prev = [], None
    for t in map(int, tokens):
        if t < 0 and prev is not None:
            out.extend(range(prev + 1, -t + 1))
        else:
            out.append(t)
        prev = t if t > 0 else None
    return out


def members(run):
    """ls unit id -> [(hru id, sub_frac)] from that run's ls_unit.def and ls_unit.ele."""
    ele = pd.read_csv(run / "ls_unit.ele", sep=r"\s+", skiprows=1, engine="python").set_index("id")
    m = {}
    for ln in (run / "ls_unit.def").read_text().splitlines()[3:]:
        p = ln.split()
        if len(p) >= 5 and p[0].isdigit():
            m[int(p[0])] = [(e, float(ele.at[e, "sub_frac"])) for e in expand(p[4:])]
    return m


m_ref, m_test = members(REF), members(TEST)
touched = {h for u in (A, B, C) for h, _ in m_test[u]} | {CLONE}
controls = [u for u in sorted(m_ref) if u not in (A, B, C) and abs(sum(f for _, f in m_ref[u]) - 1) < 1e-3][:20]
result["control_units"] = controls

# 1 untouched HRUs, 2 clone
result["untouched_hrus"], result["clone_rows"] = {}, {}
for name in HRU_FILES:
    r, t = out_csv(REF, name), out_csv(TEST, name)
    if r is None or t is None:
        continue
    keep = [u for u in r.index if u not in touched]
    diff = (t.loc[keep, r.columns] - r.loc[keep]).abs()
    result["untouched_hrus"][name] = {"hrus": len(keep), "hrus_differing": int((diff.max(axis=1) > 0).sum()),
                                      "max_abs_diff": float(np.nanmax(diff.values)) if len(diff) else None}
    result["clone_rows"][name] = int((t.index == CLONE).sum())

# 3 aggregation: SWAT+ landscape-unit value vs sum(sub_frac * HRU value)
rows = []
for run, mem in (("ref", m_ref), ("test", m_test)):
    path = REF if run == "ref" else TEST
    for lname, hname in LSU_FILES.items():
        lsu, hru = out_csv(path, lname), out_csv(path, hname)
        if lsu is None or hru is None:
            continue
        cols = [c for c in lsu.columns if c in hru.columns and c != "area"]
        for u in [A, B, C] + controls:
            if u not in lsu.index:
                result["missing"].append(f"{run}/{lname} unit {u}")
                continue
            ids = [h for h, _ in mem[u]]
            w = np.array([f for _, f in mem[u]])
            pred = (hru.loc[ids, cols].values * w[:, None]).sum(axis=0)
            pred_norm = pred / w.sum()
            obs = lsu.loc[u, cols].values.astype(float)
            ok = np.abs(pred) > 1e-6
            rows.append({"run": run, "file": lname, "unit": u, "role": {A: "A", B: "B", C: "C"}.get(u, "control"),
                         "frac_sum": float(w.sum()), "n_vars": int(ok.sum()),
                         "max_rel_err_vs_weighted_sum": float(np.max(np.abs(obs[ok] / pred[ok] - 1))) if ok.any() else None,
                         "max_rel_err_vs_normalised": float(np.max(np.abs(obs[ok] / pred_norm[ok] - 1))) if ok.any() else None})
agg = pd.DataFrame(rows)
result["aggregation"] = rows

# 4 routing units: test / reference
ru_r, ru_t = out_csv(REF, RU_FILE), out_csv(TEST, RU_FILE)
ru_rows = []
if ru_r is not None and ru_t is not None:
    for u in [A, B, C] + controls:
        if u in ru_r.index and u in ru_t.index:
            r, t = ru_r.loc[u].astype(float), ru_t.loc[u].astype(float)
            ok = r.abs() > 1e-9
            ratio = (t[ok] / r[ok])
            ru_rows.append({"unit": u, "role": {A: "A", B: "B", C: "C"}.get(u, "control"),
                            "ratio_min": float(ratio.min()) if ok.any() else None,
                            "ratio_max": float(ratio.max()) if ok.any() else None,
                            "ratios": {k: float(v) for k, v in ratio.items()} if u in (A, B, C) else None})
result["routing_units"] = ru_rows

OUT.mkdir(parents=True, exist_ok=True)
(OUT / "comparison.json").write_text(json.dumps(result, indent=1))
md = ["# HRU re-weighting feasibility test: comparison", "",
      f"Units A {A}, B {B} (clone {CLONE}), C {C}; {len(controls)} control units.", "",
      "## 1 Untouched HRUs (test vs reference)", ""]
md += [f"- {k}: {v['hrus_differing']} of {v['hrus']} HRUs differ, max abs diff {v['max_abs_diff']}" for k, v in result["untouched_hrus"].items()]
md += ["", "## 2 Clone rows in the test run", ""] + [f"- {k}: {v}" for k, v in result["clone_rows"].items()]
md += ["", "## 3 Landscape-unit output vs sub_frac-weighted HRU outputs", ""]
if len(agg):
    md += [agg.to_string(index=False)]
md += ["", "## 4 Routing units, test / reference", ""] + [f"- {r['role']} {r['unit']}: {r['ratio_min']} to {r['ratio_max']}" for r in ru_rows]
md += ["", "## Missing", ""] + [f"- {m}" for m in result["missing"]]
(OUT / "comparison.md").write_text("\n".join(md) + "\n")
print("\n".join(md))
