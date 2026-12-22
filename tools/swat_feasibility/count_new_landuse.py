"""Count SWAT+ landscape-unit x land-use pairs that downscaled scenarios would add (decision 4 follow-up, 2026-12-22).

Why: a land use new to a landscape unit needs a cloned HRU. A clone present from the start of the run (2020 state)
gets its area at start; a clone that appears after 2020 must start at 0.01 ha and be switched in with hru_fr_update,
and SWAT+ does not recompute its time of concentration and surface-lag fraction (job 28873: 3.5 times the sediment
per ha). This script measures how common each case is.

Method (stated assumptions, no value filled):
  - Landscape-unit polygons: HRU polygons of hrus1.shp (EPSG:3395) dissolved by landscape unit, the unit of each HRU
    taken from ls_unit.ele; reprojected to the downscaling grid (EPSG:3035, 10 km) and rasterised at 500 m, so a 10 km
    pixel's class areas are shared among units by the share of its 400 sub-cells each unit covers (class areas are
    assumed uniform within a pixel).
  - Class groups. Downscaled: CRP (all CRP|* bands), FOR (FOR|*), RNG (GRS + ONV), BUI, OLD. Template land uses:
    agr_* -> CRP, frsd_lum -> FOR, rnge_lum and rngb_lum -> RNG, urml_lum -> BUI, bsvg_lum -> OLD, wetw_lum -> none
    (no downscaled class). GRS and ONV are pooled because the mapping of grassland and other natural vegetation to
    rnge/rngb is not decided. Crops: each CRP|* band is its own crop (model-specific).
  - A pair is present when its area exceeds THRESH of the unit's area on the 3035 grid (reported for each threshold).
  - unit_area_check.csv compares that area with the template's (hru.con) unit area against latitude.

Outputs in <out>: unit_class_area.parquet (unit, model, scenario, year, class, area_ha), summary.csv, summary.md.
usage: python count_new_landuse.py <run with ls_unit.ele, hru-data.hru, hru.con> <hrus1.shp> <out> <run folder>...
  each run folder holds DS_*_lu_<scenario>_<year>.tif files
"""
import re, sys
from pathlib import Path
import numpy as np
import pandas as pd
import geopandas as gpd
import rasterio
from rasterio import features
from scipy import sparse

RUN, SHP, OUT = Path(sys.argv[1]), Path(sys.argv[2]), Path(sys.argv[3])
FOLDERS = [Path(p) for p in sys.argv[4:]]
THRESH = [0.0, 0.001, 0.01]  # share of unit area; 0 = any area above 0
SUB = 20                      # 10 km / 20 = 500 m sub-cells
OUT.mkdir(parents=True, exist_ok=True)
TEMPLATE_GROUP = {"frsd_lum": "FOR", "rnge_lum": "RNG", "rngb_lum": "RNG", "urml_lum": "BUI", "bsvg_lum": "OLD"}


def table(f):
    L = f.read_text().splitlines()
    h = L[1].split()
    return pd.DataFrame([l.split()[:len(h)] for l in L[2:] if l.split()], columns=h)


# 1 template: HRU -> unit, land use, area
ele = table(RUN / "ls_unit.ele")
ele = ele[ele.obj_typ == "hru"] if "obj_typ" in ele.columns else ele[ele.iloc[:, 2] == "hru"]
hru_col = "obj_typ_no" if "obj_typ_no" in ele.columns else ele.columns[3]
lsdef = (RUN / "ls_unit.def").read_text().splitlines()[3:]


def expand(tokens):
    out, prev = [], None
    for t in map(int, tokens):
        if t < 0 and prev is not None:
            out.extend(range(prev + 1, -t + 1))
        else:
            out.append(t)
        prev = t if t > 0 else None
    return out


ele_hru = dict(zip(ele.iloc[:, 0].astype(int), ele[hru_col].astype(int)))
hru_unit = {}
for ln in lsdef:
    p = ln.split()
    if len(p) >= 5 and p[0].isdigit():
        for e in expand(p[4:]):
            hru_unit[ele_hru[e]] = int(p[0])
hd = table(RUN / "hru-data.hru")
hd["id"] = hd.id.astype(int)
hd["unit"] = hd.id.map(hru_unit)
assert hd.unit.notna().all(), "HRUs without a landscape unit"
hd["group"] = np.where(hd.lu_mgt.str.startswith("agr_"), "CRP", hd.lu_mgt.map(TEMPLATE_GROUP))
unmapped = sorted(set(hd.lu_mgt[hd.group.isna()]) - {"wetw_lum"})
assert not unmapped, f"template land uses without a group: {unmapped}"
con = table(RUN / "hru.con")
hd["area_ha"] = hd.id.map(dict(zip(con.id.astype(int), con.area.astype(float))))
unit_area = hd.groupby("unit").area_ha.sum()
tmpl_pairs = set(zip(hd.unit[hd.group.notna()], hd.group[hd.group.notna()]))
print(f"template: {len(hd)} HRUs, {hd.unit.nunique()} units, {len(tmpl_pairs)} unit x group pairs")

# 2 unit polygons on a 500 m grid aligned with the 10 km downscaling grid
first = next(iter(sorted(FOLDERS[0].glob("*_lu_*_20[0-9][0-9].tif"))))
with rasterio.open(first) as r:
    tr, shape, crs = r.transform, r.shape, r.crs
g = gpd.read_file(SHP)
g = g[g.HRUS.astype(str).str.isdigit()].copy()
g["id"] = g.HRUS.astype(int)
g = g[g.id.isin(hru_unit)]
assert g.id.nunique() == len(hd), f"{g.id.nunique()} HRU polygons for {len(hd)} HRUs"
g["unit"] = g.id.map(hru_unit)
u = g[["unit", "geometry"]].dissolve(by="unit").to_crs(crs)
fine_tr = rasterio.Affine(tr.a / SUB, tr.b, tr.c, tr.d, tr.e / SUB, tr.f)
fine = features.rasterize(((geom, int(k)) for k, geom in zip(u.index, u.geometry)),
                          out_shape=(shape[0] * SUB, shape[1] * SUB), transform=fine_tr, fill=0, dtype="int32")
rows, cols = np.nonzero(fine)
pix = (rows // SUB) * shape[1] + cols // SUB
key = pd.DataFrame({"unit": fine[rows, cols], "pix": pix}).value_counts().reset_index(name="n")
units = np.sort(key.unit.unique())
ui = {k: i for i, k in enumerate(units)}
W = sparse.csr_matrix((key.n / SUB ** 2, (key.unit.map(ui), key.pix)), shape=(len(units), shape[0] * shape[1]))
cover = pd.Series(np.asarray(W.sum(axis=1)).ravel() * 1e4, index=units)  # ha of the unit on the grid
print(f"units on grid: {len(units)} of {len(unit_area)}; grid area / template area, median "
      f"{float((cover / unit_area.reindex(units)).median()):.3f}")
missing_units = sorted(set(unit_area.index) - set(units))
uc = u.geometry.centroid.to_crs(4326)  # centroid in the equal-area grid CRS, then to lon/lat
chk = pd.DataFrame({"unit": units, "grid_ha": cover.values, "template_ha": unit_area.reindex(units).values,
                    "lat": uc.reindex(units).y.values})
chk["ratio"] = chk.grid_ha / chk.template_ha
chk["cos2_lat"] = np.cos(np.radians(chk.lat)) ** 2
chk.to_csv(OUT / "unit_area_check.csv", index=False)
print("grid/template area ratio vs cos^2(lat): corr", round(float(chk.ratio.corr(chk.cos2_lat)), 3),
      "; median ratio / cos^2(lat)", round(float((chk.ratio / chk.cos2_lat).median()), 3))

# 3 downscaled class areas per unit
recs = []
pat = re.compile(r"DS_ACT4CAP_AgMIP_([A-Z]+)_10km_\d+_lu_(.+)_(20\d\d)\.tif$")
for fol in FOLDERS:
    for f in sorted(fol.glob("*_lu_*_20[0-9][0-9].tif")):
        m = pat.search(f.name)
        if not m:
            continue
        model, scen, yr = m.group(1), m.group(2), int(m.group(3))
        with rasterio.open(f) as r:
            assert r.transform == tr and r.shape == shape, f"{f.name}: grid differs"
            names = list(r.descriptions)
            arr = r.read(masked=True).astype("float64").filled(np.nan)  # nodata -> NaN
        assert all(names), f"{f.name}: unnamed bands"
        if np.nanmin(arr) < 0:
            sys.exit(f"{f.name}: negative class area {np.nanmin(arr)} after masking nodata {r.nodata}")
        arr = np.nan_to_num(arr, nan=0.0).reshape(len(names), -1)  # no class area outside the downscaled land
        a = (W @ arr.T) * 100.0  # km2 -> ha, per unit x band
        df = pd.DataFrame(a, index=units, columns=names)
        for b in names:
            recs.append(pd.DataFrame({"unit": units, "model": model, "folder": fol.name, "scenario": scen,
                                      "year": yr, "band": b, "area_ha": df[b].values}))
        print(f"  {fol.name} {scen} {yr}: {len(names)} bands")
A = pd.concat(recs, ignore_index=True)
top = A.band.str.split("|").str[0].str.split("_").str[0]  # MAGNET has FOR_other etc.
A["group"] = top.map({"CRP": "CRP", "FOR": "FOR", "GRS": "RNG", "ONV": "RNG", "BUI": "BUI", "OLD": "OLD"})
assert A.group.notna().all(), f"bands without a group: {sorted(set(A.band[A.group.isna()]))}"
A.to_parquet(OUT / "unit_class_area.parquet", index=False)

# 4 counts
G = A.groupby(["folder", "model", "scenario", "year", "unit", "group"], as_index=False).area_ha.sum()
C = A[A.group == "CRP"].rename(columns={"band": "crop"})
G["share"] = G.area_ha / G.unit.map(cover)  # unit area on the equal-area grid (the template areas are checked
C["share"] = C.area_ha / C.unit.map(cover)  # separately in unit_area_check.csv)
out = []
for thr in THRESH:
    gp = G[G.share > thr]
    cp = C[C.share > thr]
    for (fol, model, scen), d in gp.groupby(["folder", "model", "scenario"]):
        base = set(zip(d.unit[d.year == 2020], d.group[d.year == 2020]))
        cbase_d = cp[(cp.folder == fol) & (cp.scenario == scen)]
        cbase = set(zip(cbase_d.unit[cbase_d.year == 2020], cbase_d.crop[cbase_d.year == 2020]))
        for yr, dy in d.groupby("year"):
            pairs = set(zip(dy.unit, dy.group))
            new_t = pairs - tmpl_pairs
            new_20 = pairs - base
            area = dy.set_index(["unit", "group"]).area_ha
            cy = cbase_d[cbase_d.year == yr]
            cpairs = set(zip(cy.unit, cy.crop))
            carea = cy.set_index(["unit", "crop"]).area_ha
            new_c = cpairs - cbase
            out.append({"threshold_share": thr, "folder": fol, "model": model, "scenario": scen, "year": yr,
                        "pairs": len(pairs),
                        "new_vs_template": len(new_t),
                        "new_vs_template_area_share": float(area.loc[list(new_t)].sum() / area.sum()) if new_t else 0.0,
                        "units_with_new_vs_template": len({k for k, _ in new_t}),
                        "new_vs_2020": len(new_20),
                        "new_vs_2020_area_share": float(area.loc[list(new_20)].sum() / area.sum()) if new_20 else 0.0,
                        "units_with_new_vs_2020": len({k for k, _ in new_20}),
                        "crop_pairs": len(cpairs), "new_crops_vs_2020": len(new_c),
                        "new_crops_vs_2020_area_share_of_crp": float(carea.loc[list(new_c)].sum() / carea.sum())
                        if new_c else 0.0})
S = pd.DataFrame(out)
S.to_csv(OUT / "summary.csv", index=False)
md = ["# Land uses new to SWAT+ landscape units", "",
      f"Template {RUN}; {len(hd)} HRUs in {len(unit_area)} units; {len(units)} units on the 10 km grid"
      f" (missing: {missing_units[:10]}{' ...' if len(missing_units) > 10 else ''}).",
      "Groups CRP, FOR, RNG (GRS+ONV), BUI, OLD; crops = CRP|* bands. A pair is present when its area exceeds the "
      "threshold share of the unit's area. new_vs_template: no template HRU of that group in the unit (needs a clone "
      "from the start). new_vs_2020: absent in the 2020 map of the same run and scenario (needs a clone switched in "
      "after 2020, hit by the time-of-concentration defect). Area shares are of all downscaled area in the units.", ""]
for thr, d in S.groupby("threshold_share"):
    md += [f"## threshold {thr:g}", "", d.drop(columns="threshold_share").to_string(index=False, float_format=lambda x: f"{x:.4f}"), ""]
(OUT / "summary.md").write_text("\n".join(md) + "\n")
print("\n".join(md))
