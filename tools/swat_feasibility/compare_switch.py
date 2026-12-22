"""Compare a land-use switch run with the static re-weighted run (state-carrying test, 2026-12-21).

The switch run starts with units A and B at reference fractions and switches to the static run's fractions on
1 January of the switch year (make_switch.py). Expected, if SWAT+ carries every HRU's state through the switch:
  1 HRU outputs (per hectare) identical to the static run in every year, for every HRU including the clone
    (reported separately for the switched HRUs of units A and B with the clone, and for all other HRUs; job 28873
    found 6,763 wetland HRUs among the others, the hru_fr_change wetland defect that make_switch.py wetfix avoids)
  2 landscape-unit outputs of A and B: before the switch, the sub_frac-weighted sum of HRU outputs with the
    reference fractions; from the switch year on, identical to the static run
  3 routing-unit outputs: A and B differ before the switch and match after it; control units match in every year
  4 lu_change_out.txt: exactly one HRU_FRACTION_CHANGE line, on 1 January of the switch year
  5 the clone's per-hectare outputs from the switch year on, switch / static. Pass criterion, set on 2026-12-22 before the
    run: sediment (sedyld) within 5% of the static run in the switch year (3.55 times without make_switch.py roughfix,
    job 28880). The other columns are reported, not judged.
Writes <out>/comparison_<switch run name>.json and .md. No value is filled: missing files are reported.

usage: python compare_switch.py <static run> <switch run> <changes.json> <out folder>
"""
import json, sys
from pathlib import Path
import numpy as np
import pandas as pd

STATIC, SWITCH, CHG, OUT = map(Path, sys.argv[1:5])
chg = json.loads(CHG.read_text())
sw = json.loads((SWITCH / "switch.json").read_text())
A, B, C, CLONE, YEAR = chg["unit_A"], chg["unit_B"], chg["unit_C"], chg["clone"]["id"], sw["switch_year"]
ROLE = {A: "A", B: "B", C: "C"}
SWITCHED = {int(h) for h in chg["area_ref"]} | {CLONE}  # HRUs whose area the switch changes
res = {"switch_run": SWITCH.name, "switch": sw, "missing": []}


def ru_ids(run):
    m = {}
    for ln in (run / "rout_unit.def").read_text().splitlines()[2:]:
        p = ln.split()
        if len(p) >= 2 and p[0].isdigit():
            m[p[1]] = int(p[0])
    return m


def out_csv(run, name):
    """SWAT+ yearly output: line 1 title, 2 column names, 3 units; indexed by (unit id, year)."""
    f = run / f"{name}.csv"
    if not f.exists() or f.stat().st_size == 0:
        res["missing"].append(f"{run.name}/{f.name}")
        return None
    d = pd.read_csv(f, skiprows=[0, 2], skipinitialspace=True)
    d.columns = [c.strip() for c in d.columns]
    if "unit" not in d.columns:
        ids = d["name"].astype(str).str.strip().map(ru_ids(run))
        if ids.isna().any():
            raise SystemExit(f"{f}: names not in rout_unit.def: {d['name'][ids.isna()].head().tolist()}")
        d.insert(0, "unit", ids.astype(int))
    num = list(d.columns[list(d.columns).index("name") + 1:])
    d[num] = d[num].apply(pd.to_numeric, errors="coerce")
    return d.set_index(["unit", "yr"])[num]


def expand(tokens):
    out, prev = [], None
    for t in map(int, tokens):
        if t < 0 and prev is not None:
            out.extend(range(prev + 1, -t + 1))
        else:
            out.append(t)
        prev = t if t > 0 else None
    return out


def members(run, ele_name):
    ele = pd.read_csv(run / ele_name, sep=r"\s+", skiprows=1, engine="python").set_index("id")
    m = {}
    for ln in (run / "ls_unit.def").read_text().splitlines()[3:]:
        p = ln.split()
        if len(p) >= 5 and p[0].isdigit():
            m[int(p[0])] = [(e, float(ele.at[e, "sub_frac"])) for e in expand(p[4:])]
    return m


m_before, m_after = members(SWITCH, "ls_unit.ele"), members(SWITCH, sw["lsu_file"])
controls = [u for u in sorted(m_after) if u not in ROLE and abs(sum(f for _, f in m_after[u]) - 1) < 1e-3][:20]
res["control_units"] = controls


def rel(a, b):
    a, b = np.asarray(a, float), np.asarray(b, float)
    ok = np.abs(b) > 1e-6
    return float(np.max(np.abs(a[ok] / b[ok] - 1))) if ok.any() else None


# 1 HRU outputs, per year
res["hru"] = []
for name in ["hru_wb_yr", "hru_nb_yr", "hru_ls_yr", "hru_pw_yr"]:
    s, w = out_csv(STATIC, name), out_csv(SWITCH, name)
    if s is None or w is None:
        continue
    for yr in sorted(s.index.get_level_values("yr").unique()):
        ss, ww = s.xs(yr, level="yr"), w.xs(yr, level="yr")
        common = ss.index.intersection(ww.index)
        diff = (ww.loc[common, ss.columns] - ss.loc[common]).abs()
        differs = diff.max(axis=1) > 0
        res["hru"].append({"file": name, "yr": int(yr), "hrus": len(common),
                           "hrus_only_in_one_run": int(len(ss.index.symmetric_difference(ww.index))),
                           "hrus_differing": int(differs.sum()),
                           "switched_differing": int(differs[differs.index.isin(SWITCHED)].sum()),
                           "others_differing": int(differs[~differs.index.isin(SWITCHED)].sum()),
                           "max_abs_diff": float(np.nanmax(diff.values)),
                           "clone_present": bool(CLONE in common),
                           "clone_max_abs_diff": float(np.nanmax(diff.loc[CLONE].values)) if CLONE in common else None})

# 2 landscape units, per year: switch vs static, and switch vs the weighted sum with the fractions in force
res["lsunit"] = []
for lname, hname in [("lsunit_wb_yr", "hru_wb_yr"), ("lsunit_nb_yr", "hru_nb_yr"), ("lsunit_ls_yr", "hru_ls_yr"),
                     ("lsunit_pw_yr", "hru_pw_yr")]:
    ls_s, ls_w, h_w = out_csv(STATIC, lname), out_csv(SWITCH, lname), out_csv(SWITCH, hname)
    if ls_s is None or ls_w is None or h_w is None:
        continue
    cols = [c for c in ls_w.columns if c in h_w.columns and c != "area"]
    for yr in sorted(ls_w.index.get_level_values("yr").unique()):
        mem = m_before if yr < YEAR else m_after
        hy = h_w.xs(yr, level="yr")
        for u in [A, B, C] + controls:
            if (u, yr) not in ls_w.index or (u, yr) not in ls_s.index:
                res["missing"].append(f"{lname} unit {u} {yr}")
                continue
            ids = [h for h, _ in mem[u]]
            wts = np.array([f for _, f in mem[u]])
            pred = (hy.loc[ids, cols].values * wts[:, None]).sum(axis=0)
            obs = ls_w.loc[(u, yr), cols].values.astype(float)
            res["lsunit"].append({"file": lname, "yr": int(yr), "unit": u, "role": ROLE.get(u, "control"),
                                  "max_rel_diff_vs_static": rel(obs, ls_s.loc[(u, yr), cols].values),
                                  "max_rel_err_vs_weighted_sum": rel(obs, pred)})

# 3 routing units, per year: switch / static
res["ru"] = []
s, w = out_csv(STATIC, "ru_yr"), out_csv(SWITCH, "ru_yr")
if s is not None and w is not None:
    for (u, yr) in w.index:
        if u in ROLE or u in controls:
            r = (w.loc[(u, yr)] / s.loc[(u, yr)])[s.loc[(u, yr)].abs() > 1e-9]
            res["ru"].append({"unit": int(u), "yr": int(yr), "role": ROLE.get(u, "control"),
                              "ratio_min": float(r.min()), "ratio_max": float(r.max()),
                              "flo": float(r.get("flo", np.nan)), "no3": float(r.get("no3", np.nan)),
                              "sed": float(r.get("sed", np.nan))})

# 5 the clone, per hectare: switch / static from the switch year on
res["clone"] = []
for name in ["hru_wb_yr", "hru_nb_yr", "hru_ls_yr", "hru_pw_yr"]:
    s, w = out_csv(STATIC, name), out_csv(SWITCH, name)
    if s is None or w is None:
        continue
    for yr in sorted(y for y in s.index.get_level_values("yr").unique() if y >= YEAR):
        for c in s.columns:
            a, b = float(w.at[(CLONE, yr), c]), float(s.at[(CLONE, yr), c])
            if a != b:
                res["clone"].append({"file": name, "yr": int(yr), "column": c, "static": b, "switch": a,
                                     "ratio": a / b if b else None})
            if c == "sedyld" and yr == YEAR:
                res["clone_sediment"] = {"static_t_ha": b, "switch_t_ha": a, "ratio": a / b,
                                         "pass_within_5pct": abs(a / b - 1) <= 0.05}

# 4 switch log
f = SWITCH / "lu_change_out.txt"
if f.exists():
    hits = [l.strip() for l in f.read_text(errors="replace").splitlines() if "HRU_FRACTION_CHANGE" in l]
    res["switch_log"] = {"lines": len(hits), "first": hits[:3]}
else:
    res["missing"].append(f"{SWITCH.name}/lu_change_out.txt")
for run in (STATIC, SWITCH):
    st = run / "run_status.txt"
    res.setdefault("run_status", {})[run.name] = st.read_text().strip() if st.exists() else None

OUT.mkdir(parents=True, exist_ok=True)
stem = f"comparison_{SWITCH.name}"
(OUT / f"{stem}.json").write_text(json.dumps(res, indent=1))
md = [f"# Land-use switch test: {SWITCH.name} vs {STATIC.name}", "",
      f"Switch on {YEAR}-01-01, triggered by HRU {sw['trigger_hru']}; clone {CLONE} starts at "
      f"{sw['clone_area_start_ha']} ha. Units A {A}, B {B}, C {C}; {len(controls)} control units.", "",
      f"Run status: {res['run_status']}", "", f"Switch log: {res.get('switch_log')}", "",
      "## 1 HRU outputs, switch vs static", ""]
md += [pd.DataFrame(res["hru"]).to_string(index=False) if res["hru"] else "(none)", "",
       "## 2 Landscape units", ""]
if res["lsunit"]:
    d = pd.DataFrame(res["lsunit"])
    md += [d.groupby(["yr", "role"])[["max_rel_diff_vs_static", "max_rel_err_vs_weighted_sum"]].max().to_string()]
md += ["", "## 3 Routing units, switch / static", ""]
if res["ru"]:
    d = pd.DataFrame(res["ru"])
    md += [d[d.role != "control"].to_string(index=False), "",
           "controls: " + d[d.role == "control"].groupby("yr")[["ratio_min", "ratio_max"]].agg(["min", "max"]).to_string()]
md += ["", "## 5 Clone per hectare, switch / static (differing columns only)", "",
       f"Sediment criterion (within 5%): {res.get('clone_sediment')}", "",
       pd.DataFrame(res["clone"]).to_string(index=False) if res["clone"] else "(no differences)"]
md += ["", "## Missing", ""] + [f"- {m}" for m in res["missing"]]
(OUT / f"{stem}.md").write_text("\n".join(md) + "\n")
print("\n".join(md))
