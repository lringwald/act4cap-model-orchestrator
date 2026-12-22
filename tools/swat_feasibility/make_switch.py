"""Build a land-use switch run for the SWAT+ state-carrying test (decision 4 of the SWAT+ redesign, 2026-12-21).

SWAT+ rev 61 can change HRU areas during a run: the scenario decision table (scen_lu.dtl, switched on by
scen_dtl.upd) has an action hru_fr_update that reads new ls_unit.ele and rout_unit.ele files and resets every HRU
area to bsn_frac * the land area in object.cnt (src/hru_fr_change.f90). HRUs keep their own soil, water and
nutrient state, so a scenario can switch land use inside one continuous run instead of restarting from a state.

This script copies the static re-weighted run (reweight.py output) and puts units A and B back to their reference
fractions, with the cloned HRU at <clone area> ha. On 1 January of <switch year> the table switches every HRU to the
static run's fractions. Unit C is renormalised from the start in both runs (a template repair, not a switch).

The table is evaluated for every HRU every day (time_control.f90), and scen_dtl.upd's max_hits is not used, so it
is tied to one HRU through a land_use condition on a management name that only that HRU has; it fires once.

Optional 7th argument wetfix: works around a SWAT+ defect (rev 61.0.1 and main 6dfbf9b, job 28873). hru_fr_change
resets every wetland HRU's volumes from wet_hyd(ihyd), ihyd being the hydrology.wet entry number, while wet_hyd is a
per-HRU array (wet_initial.f90 fills wet_hyd(ihru)); a wetland whose entry number is the number of a non-wetland HRU
gets zero volume. With wetfix every wetland.wet row points to one hydrology.wet entry whose number is a wetland HRU's.
It is applied only when all hydrology.wet entries have identical values, so no parameter changes.

Optional argument roughfix: works around a second SWAT+ limitation (rev 61.0.1). Time of concentration (tc) and surface
runoff lag are computed once at the start from the HRU area then (time_conc_init.f90) and not after hru_fr_change, so a
clone started at 0.01 ha keeps a far too short tc and 3.55 times the static run's sediment per ha (job 28880). With
roughfix the clone gets its own landuse.lum and ovn_table.lum rows, identical to its land use's rows except for the
overland roughness n, which is solved so that tc at the start area equals tc at the area after the switch with the real n.
In rev 61.0.1 n is used only for time of concentration. The solved n is a numerical correction, not a physical roughness.

usage: python make_switch.py <ref run> <static run> <out run> <changes.json> <clone area ha> <switch year> [wetfix] [roughfix]
"""
import json, math, shutil, sys
from pathlib import Path
import pandas as pd

REF, STATIC, OUT, CHG = map(Path, sys.argv[1:5])
CLONE_AREA, YEAR = float(sys.argv[5]), int(sys.argv[6])
OPTS = sys.argv[7:]
if set(OPTS) - {"wetfix", "roughfix"} or len(set(OPTS)) != len(OPTS):
    sys.exit(f"unknown or repeated option in {OPTS}; the options are wetfix and roughfix")
WETFIX, ROUGHFIX = "wetfix" in OPTS, "roughfix" in OPTS
chg = json.loads(CHG.read_text())
A, B = chg["unit_A"], chg["unit_B"]
CLONE = chg["clone"]["id"]
ref_area = {int(k): v for k, v in chg["area_ref"].items()}  # every HRU of units A and B, reference areas
assert CLONE not in ref_area
LSU_UPD, RU_UPD = f"lsu_{YEAR}.ele", f"ru_{YEAR}.ele"  # hru_fr_change takes names of at most 25 characters

if OUT.exists():
    sys.exit(f"{OUT} exists; refusing to overwrite")


def lines(run, name):
    return (run / name).read_text().splitlines()


def by_id(ls):
    return {int(l.split()[0]): k for k, l in enumerate(ls) if l.split() and l.split()[0].isdigit()}


total = float(lines(STATIC, "object.cnt")[2].split()[1])  # ls_area, the land area hru_fr_change multiplies by
unit_b_area = float([l for l in lines(STATIC, "ls_unit.def") if l.split() and l.split()[0] == str(B)][0].split()[2])

shutil.copytree(STATIC, OUT)

# 1 start state: units A and B at reference fractions, the clone at CLONE_AREA
for name in ("hru.con", "ls_unit.ele", "rout_unit.ele"):
    out, ref = lines(OUT, name), lines(REF, name)
    io, ir = by_id(out), by_id(ref)
    for h in ref_area:
        out[io[h]] = ref[ir[h]]
    p = out[io[CLONE]].split()
    if name == "hru.con":
        p[3] = f"{CLONE_AREA:.5f}"
    elif name == "ls_unit.ele":
        p[4], p[5] = f"{CLONE_AREA / total:.8E}", f"{CLONE_AREA / unit_b_area:.8f}"
    else:
        p[4] = f"{CLONE_AREA / unit_b_area:.8E}"
    out[io[CLONE]] = "  ".join(p)
    (OUT / name).write_text("\n".join(out) + "\n")

# 2 switch files: the static run's fractions; bsn_frac recomputed from hru.con areas at 8 digits, because after the
#   switch SWAT+ takes every HRU's area from bsn_frac (the template writes it with 5)
con = pd.read_csv(STATIC / "hru.con", sep=r"\s+", skiprows=1, engine="python").set_index("id").area
lsu = lines(STATIC, "ls_unit.ele")
for k, l in enumerate(lsu):
    p = l.split()
    if p and p[0].isdigit() and p[2] == "hru":
        p[4] = f"{con[int(p[3])] / total:.8E}"
        lsu[k] = "  ".join(p)
(OUT / LSU_UPD).write_text("\n".join(lsu) + "\n")
shutil.copy2(STATIC / "rout_unit.ele", OUT / RU_UPD)

# 3 trigger HRU: the first HRU outside units A, B and C whose management name no other HRU has
hd = pd.read_csv(STATIC / "hru-data.hru", sep=r"\s+", skiprows=1, engine="python", keep_default_na=False)  # "null" stays text
touched = set(ref_area) | {CLONE} | set(chg["unit_C_hrus"])
counts = hd.lu_mgt.value_counts()
cand = hd[hd.lu_mgt.map(counts).eq(1) & ~hd.id.isin(touched)]
assert len(cand), "no HRU with a unique management name"
trig = cand.iloc[0]

dtl = [
    f"scen_lu.dtl: HRU fraction switch on {YEAR}-01-01 (act4cap feasibility test, make_switch.py)",
    "1",
    "",
    "name                     conds      alts      acts",
    f"fr_switch_{YEAR}              3         1         1",
    "var             obj   obj_num           lim_var    lim_op     lim_const      alt1",
    f"year_cal        hru         0              null         -    {YEAR:>10.1f}         =",
    "jday            hru         0              null         -           1.0         =",
    f"land_use        hru         0  {trig.lu_mgt:>16}         -           0.0         =",
    "act_typ         obj   obj_num              name    option         const    const2            fp   outcome",
    f"hru_fr_update   hru         0     fr_switch  {LSU_UPD:>16}           0.0       0.0  {RU_UPD:>16}         y",
    "",
]
(OUT / "scen_lu.dtl").write_text("\n".join(dtl) + "\n")
upd = ["scen_dtl.upd: scenario decision tables in use (make_switch.py)", "1",
       "max_hits   typ          dtbl", f"1          lu_change    fr_switch_{YEAR}"]
(OUT / "scen_dtl.upd").write_text("\n".join(upd) + "\n")

# 4 file.cio: the third decision-table file is the scenario table
cio = lines(OUT, "file.cio")
k = [i for i, l in enumerate(cio) if l.startswith("decision_table")]
assert len(k) == 1
p = cio[k[0]].split()
assert p[1:4] == ["lum.dtl", "res_rel.dtl", "null"], p
p[3] = "scen_lu.dtl"
cio[k[0]] = "".join(f"{t:<18}" for t in p)
(OUT / "file.cio").write_text("\n".join(cio) + "\n")

# 5 optional wetland workaround (see the docstring)
wetfix = None
if WETFIX:
    ids = hd.id.tolist()
    assert ids == list(range(1, len(ids) + 1)), "hru-data.hru ids are not 1..n, so HRU number != array index"
    hy = lines(OUT, "hydrology.wet")
    hyd = pd.read_csv(OUT / "hydrology.wet", sep=r"\s+", skiprows=1, engine="python")
    assert len(hyd) == len(hy) - 2, "hydrology.wet has lines that are not entries"
    vals = hyd.drop(columns="name")
    if not (vals == vals.iloc[0]).all().all():
        sys.exit("hydrology.wet entries differ; repointing would change parameters, so wetfix is refused")
    wet_hrus = set(hd.id[hd.surf_stor.ne("null")])
    wl_names = {l.split()[1] for l in lines(OUT, "wetland.wet")[2:] if l.split()}
    assert set(hd.surf_stor[hd.id.isin(wet_hrus)]) <= wl_names and len(wet_hrus) < len(hd), "wetland HRUs not as expected"
    k = next(i for i in range(1, len(hyd) + 1) if i in wet_hrus)  # entry number = per-HRU index of a wetland
    target = hyd.name.iloc[k - 1]
    wl = lines(OUT, "wetland.wet")
    col = wl[1].split().index("hyd")
    n = 0
    for i in range(2, len(wl)):
        p = wl[i].split()
        if p:
            n += p[col] != target
            p[col] = target
            wl[i] = "  ".join(p)
    (OUT / "wetland.wet").write_text("\n".join(wl) + "\n")
    wetfix = {"hydrology_entry": target, "entry_number": k, "rows_repointed": n, "wetland_hrus": len(wet_hrus)}
    print(f"wetfix: {n} wetland.wet rows now point to {target} (entry {k}, HRU {k} is a wetland); "
          f"all {len(hyd)} hydrology.wet entries are identical")

# 6 optional roughness correction for the clone (see the docstring)


def tconc(area_ha, n, slope, slope_len):
    """HRU time of concentration in hours, as in time_conc_init.f90 (rev 61.0.1)."""
    t_ov = .0556 * (slope_len * n) ** .6 / (slope + .0001) ** .3
    ch_l = .5 * math.sqrt(area_ha / 2)
    return t_ov + .31 * ch_l * n ** .75 / ((area_ha / 100) ** .125 * (.5 * slope + .001) ** .375)


roughfix = None
if ROUGHFIX:
    k = [l.split() for l in cio if l.startswith("lum ")]
    assert len(k) == 1 and {"landuse.lum", "ovn_table.lum"} <= set(k[0]), k
    row = hd[hd.id == CLONE].iloc[0]
    topo = pd.read_csv(OUT / "topography.hyd", sep=r"\s+", skiprows=1, engine="python").set_index("name").loc[row.topo]
    lum, ovn = lines(OUT, "landuse.lum"), lines(OUT, "ovn_table.lum")
    col = lum[1].split().index("ov_mann")
    src = [l.split() for l in lum[2:] if l.split() and l.split()[0] == row.lu_mgt]
    assert len(src) == 1, f"{row.lu_mgt}: {len(src)} rows in landuse.lum"
    base = [l.split() for l in ovn[2:] if l.split() and l.split()[0] == src[0][col]]
    assert len(base) == 1, f"{src[0][col]}: {len(base)} rows in ovn_table.lum"
    n0, final = float(base[0][1]), float(con[CLONE])
    goal = tconc(final, n0, topo.slp, topo.slp_len)
    lo, hi = 1e-4, 1e4
    assert tconc(CLONE_AREA, lo, topo.slp, topo.slp_len) < goal < tconc(CLONE_AREA, hi, topo.slp, topo.slp_len)
    for _ in range(200):  # tc rises with n, so bisection on log n
        n = math.sqrt(lo * hi)
        lo, hi = (n, hi) if tconc(CLONE_AREA, n, topo.slp, topo.slp_len) < goal else (lo, n)
    n = float(f"{n:.6f}")
    got = tconc(CLONE_AREA, n, topo.slp, topo.slp_len)
    assert abs(got / goal - 1) < 1e-4, (got, goal)
    lu_new, ovn_new = f"{row.lu_mgt}_c{CLONE}", f"ovn_c{CLONE}"
    assert not any(l.split()[:1] in ([lu_new], [ovn_new]) for l in lum + ovn)
    p = list(src[0])
    p[0], p[col] = lu_new, ovn_new
    (OUT / "landuse.lum").write_text("\n".join([l for l in lum if l.strip()] + ["  ".join(p)]) + "\n")
    (OUT / "ovn_table.lum").write_text("\n".join([l for l in ovn if l.strip()] + [
        f"{ovn_new}  {n:.6f}  {n:.6f}  {n:.6f}  tc_correction_not_physical"]) + "\n")
    h = lines(OUT, "hru-data.hru")
    k = by_id(h)[CLONE]
    p = h[k].split()
    assert p[5] == row.lu_mgt, p
    p[5] = lu_new
    h[k] = "  ".join(p)
    (OUT / "hru-data.hru").write_text("\n".join(h) + "\n")
    roughfix = {"land_use": lu_new, "n_real": n0, "n_corrected": n, "area_after_switch_ha": final,
                "tc_after_switch_h": goal, "tc_start_corrected_h": got,
                "tc_start_uncorrected_h": tconc(CLONE_AREA, n0, topo.slp, topo.slp_len)}
    print(f"roughfix: clone {CLONE} uses {lu_new} with n {n} instead of {n0}; tc at {CLONE_AREA} ha {got:.4f} h, target "
          f"{goal:.4f} h at {final:.0f} ha (uncorrected {roughfix['tc_start_uncorrected_h']:.4f} h)")

info = {"switch_year": YEAR, "clone_area_start_ha": CLONE_AREA, "trigger_hru": int(trig.id),
        "trigger_lu_mgt": trig.lu_mgt, "lsu_file": LSU_UPD, "ru_file": RU_UPD, "ls_area_ha": total,
        "wetfix": wetfix, "roughfix": roughfix}
(OUT / "switch.json").write_text(json.dumps(info, indent=1))
print(f"{OUT.name}: units {A}, {B} at reference fractions, clone {CLONE} at {CLONE_AREA} ha; switch to the static "
      f"fractions on {YEAR}-01-01, triggered by HRU {trig.id} ({trig.lu_mgt})")
