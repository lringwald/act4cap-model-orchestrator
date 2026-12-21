"""HRU re-weighting feasibility test (decision 2 of the SWAT+ redesign, 2026-12-18).

Copies a SWAT+ TxtInOut and changes three routing units consistently in every file that carries HRU areas:
  A  shift 20% of the unit area from forest (frsd_lum) HRUs to agricultural (agr_*) HRUs, in proportion to area
  B  clone one agricultural HRU as a new rangeland HRU (rngb_lum) taking 10% of the unit area from forest HRUs
  C  unit 314 (fractions summing to 0.48 in the template): renormalise its fractions to its remaining HRUs
Unit area stays the same for A and B. Writes changes.json describing every edit, for the comparison step.

usage: python reweight.py <ref TxtInOut> <test TxtInOut> <changes.json>
"""
import json, shutil, sys
from pathlib import Path
import pandas as pd

REF, OUT, LOG = Path(sys.argv[1]), Path(sys.argv[2]), Path(sys.argv[3])
UNIT_C = 314


def read_lines(name):
    return (REF / name).read_text().splitlines()


def table(name):
    return pd.read_csv(REF / name, sep=r"\s+", skiprows=1, engine="python")


def expand(tokens):
    out, prev = [], None
    for t in map(int, tokens):
        if t < 0 and prev is not None:
            out.extend(range(prev + 1, -t + 1))
        else:
            out.append(t)
        prev = t if t > 0 else None
    return out


def parse_def(lines, has_area):
    """Unit rows of rout_unit.def / ls_unit.def: {line index: (id, name, area, elements)}."""
    rows = {}
    for k, ln in enumerate(lines):
        p = ln.split()
        if len(p) < 4 or not p[0].isdigit():
            continue
        if has_area:
            rows[k] = (int(p[0]), p[1], float(p[2]), expand(p[4:]))
        else:
            rows[k] = (int(p[0]), p[1], None, expand(p[3:]))
    return rows


con, hd = table("hru.con"), table("hru-data.hru")
assert (con.id.values == hd.id.values).all(), "hru.con and hru-data.hru rows differ"
ls_lines = read_lines("ls_unit.def")
ru_lines = read_lines("rout_unit.def")
ls_def, ru_def = parse_def(ls_lines, True), parse_def(ru_lines, False)
unit_of = {}
for _, (uid, _, _, els) in ru_def.items():
    for e in els:
        unit_of[e] = uid
con["unit"] = con.id.map(unit_of)
con["lu"] = hd.lu_mgt.values
unit_area = {uid: a for _, (uid, _, a, _) in ls_def.items()}
ru_e, ls_e = table("rout_unit.ele"), table("ls_unit.ele")
frac_sum = ru_e.assign(unit=ru_e.id.map(unit_of)).groupby("unit").frac.sum()

# --- choose units A and B: consistent fractions, 2-6 agr HRUs, at least one forest HRU, small
g = con.groupby("unit")
cand = []
for uid, d in g:
    if abs(frac_sum[uid] - 1) > 1e-3 or abs(d.area.sum() - unit_area[uid]) > 1e-6 * unit_area[uid]:
        continue
    n_agr = d.lu.str.startswith("agr_").sum()
    n_for = (d.lu == "frsd_lum").sum()
    if 2 <= n_agr <= 6 and n_for >= 1 and len(d) <= 25:
        cand.append((len(d), uid))
cand.sort()
UNIT_A, UNIT_B = cand[0][1], cand[1][1]

area = con.set_index("id").area.copy()
changes = {"unit_A": int(UNIT_A), "unit_B": int(UNIT_B), "unit_C": UNIT_C, "area_ref": {}, "area_test": {}, "clone": None}


def shift(uid, share, to_ids):
    d = con[con.unit == uid]
    forest = d[d.lu == "frsd_lum"]
    move = share * unit_area[uid]
    assert move < forest.area.sum(), f"unit {uid}: not enough forest"
    for i, a in zip(forest.id, forest.area):
        area[i] = a - move * a / forest.area.sum()
    if to_ids is not None:
        tgt = d[d.id.isin(to_ids)]
        for i, a in zip(tgt.id, tgt.area):
            area[i] = a + move * a / tgt.area.sum()
    return move


dA = con[con.unit == UNIT_A]
shift(UNIT_A, 0.20, dA[dA.lu.str.startswith("agr_")].id)
dB = con[con.unit == UNIT_B]
src = dB[dB.lu.str.startswith("agr_")].sort_values("area").iloc[-1]
new_id = int(con.id.max()) + 1
new_area = shift(UNIT_B, 0.10, None)
changes["clone"] = {"id": new_id, "source_hru": int(src.id), "unit": int(UNIT_B), "lu_mgt": "rngb_lum", "area": new_area}
for i in con[con.unit.isin([UNIT_A, UNIT_B])].id:
    changes["area_ref"][int(i)] = float(con.set_index("id").area[i])
    changes["area_test"][int(i)] = float(area[i])
changes["area_test"][new_id] = new_area

# --- write the test TxtInOut
if OUT.exists():
    sys.exit(f"{OUT} exists; refusing to overwrite")
shutil.copytree(REF, OUT)


def write(name, lines):
    (OUT / name).write_text("\n".join(lines) + "\n")


# hru.con: areas, plus the clone (copy of its source HRU's line)
lines = read_lines("hru.con")
out = []
for ln in lines:
    p = ln.split()
    if p and p[0].isdigit() and int(p[0]) in changes["area_test"]:
        p[3] = f"{area[int(p[0])]:.5f}"
        ln = "  ".join(p)
    out.append(ln)
p = [l for l in lines if l.split() and l.split()[0] == str(src.id)][0].split()
p[0], p[1], p[2], p[3], p[7] = str(new_id), f"hru{new_id:05d}", str(new_id), f"{new_area:.5f}", str(new_id)
out.append("  ".join(p))
write("hru.con", out)

# hru-data.hru: clone row with rangeland land use, same soil/topo/hydro as the source HRU
lines = read_lines("hru-data.hru")
p = [l for l in lines if l.split() and l.split()[0] == str(src.id)][0].split()
p[0], p[1], p[5] = str(new_id), f"hru{new_id:05d}", "rngb_lum"
write("hru-data.hru", lines + ["  ".join(p)])

# per-unit areas after the change (unit C: the HRUs it still has)
new_unit_area = dict(unit_area)
dC = con[con.unit == UNIT_C]
new_unit_area[UNIT_C] = float(dC.area.sum())
changes["unit_C_area_ref"], changes["unit_C_area_test"] = unit_area[UNIT_C], new_unit_area[UNIT_C]
changes["unit_C_hrus"] = [int(i) for i in dC.id]
# bsn_frac denominator: ls_area in object.cnt (the template's bsn_frac = HRU area / ls_area, e.g. 42200 / 3.3643E-5)
total = float(read_lines("object.cnt")[2].split()[1])


def frac_of(i):
    u = UNIT_B if i == new_id else unit_of[i]
    a = new_area if i == new_id else area[i]
    return a / new_unit_area[u]


touched = set(changes["area_test"]) | set(dC.id)

# rout_unit.ele: frac = HRU area / unit area
lines = read_lines("rout_unit.ele")
out = []
for ln in lines:
    p = ln.split()
    if p and p[0].isdigit() and int(p[0]) in touched:
        p[4] = f"{frac_of(int(p[0])):.6E}"
        ln = "  ".join(p)
    out.append(ln)
out.append("  ".join([str(new_id), f"hru{new_id:05d}", "hru", str(new_id), f"{frac_of(new_id):.6E}", "0"]))
write("rout_unit.ele", out)

# ls_unit.ele: sub_frac = HRU area / unit area, bsn_frac = HRU area / total area
lines = read_lines("ls_unit.ele")
out = []
for ln in lines:
    p = ln.split()
    if p and p[0].isdigit() and int(p[0]) in touched:
        i = int(p[0])
        p[4], p[5] = f"{area[i] / total:.6E}", f"{frac_of(i):.6f}"
        ln = "  ".join(p)
    out.append(ln)
out.append("  ".join([str(new_id), f"hru{new_id:05d}", "hru", str(new_id), f"{new_area / total:.6E}", f"{frac_of(new_id):.6f}", "0.00000"]))
write("ls_unit.ele", out)


# unit definitions: add the clone to unit B; unit C's area in ls_unit.def
def edit_def(lines, rows, has_area):
    out = list(lines)
    for k, (uid, name, a, els) in rows.items():
        if uid == UNIT_B:
            els = els + [new_id]
        elif uid != UNIT_C:
            continue
        toks = [str(e) for e in els]
        if has_area:
            out[k] = "  ".join([str(uid), name, f"{new_unit_area[uid]:.5f}", str(len(toks))] + toks)
        else:
            out[k] = "  ".join([str(uid), name, str(len(toks))] + toks)
    return out


write("ls_unit.def", edit_def(ls_lines, ls_def, True))
write("rout_unit.def", edit_def(ru_lines, ru_def, False))

# object.cnt: one more object and HRU
lines = read_lines("object.cnt")
p = lines[2].split()
p[3], p[4] = str(int(p[3]) + 1), str(int(p[4]) + 1)
lines[2] = "  ".join(p)
write("object.cnt", lines)

LOG.write_text(json.dumps(changes, indent=1))
print(json.dumps({k: v for k, v in changes.items() if not k.startswith("area_")}, indent=1))
for u in (UNIT_A, UNIT_B):
    d = con[con.unit == u]
    print(f"unit {u}: {len(d)} HRUs, area {unit_area[u]:.0f}, land uses {d.lu.where(~d.lu.str.startswith('agr_'), 'agr_*').value_counts().to_dict()}")
