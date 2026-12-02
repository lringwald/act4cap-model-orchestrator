"""
Assign a dominant land use to every SWAT+ HRU for each ACT4CAP model and
write an updated hru-data.hru into each model folder.

For every model folder in <models_root>:
    <models_root>/
        DS_ACT4CAP_AgMIP_CAPRI_10km_20261001/
            landuse_input/
                ..._lu_base_2020.tif     <- used (first year found in YEARS)
            TxtInOut/                    <- copied from COPY_FROM (COPY_TO_MODEL)
            scenario_files/
                hru-data.hru             <- written here
                landuse.lum, plant.ini,  <- copied from COPY_FROM (COPY_FILES)
                hru.con, SWAT+ executables, plant_harvest_dates/
        DS_ACT4CAP_AgMIP_GLOBIOM_10km_20261001/
        ...

Steps (per model)
1. Find the land-use raster for the first available year in YEARS
   (LANDUSE_YEARS in config.py, e.g. 2020, else 2010, else 2000).
   If none exists, the model is skipped.
   Vectorise it.
2. Intersect it with the HRU polygons (equal-area CRS, multi-part HRUs are
   summed by HRUS id) and pick the class covering the largest area of each HRU.
   If NODATA_THRESHOLD or more of an HRU lies on raster no-data (or outside
   the raster), the HRU keeps the lu_mgt it has in the default file.
3. Map class -> lu_mgt name and replace the lu_mgt column of the default
   hru-data file for the matching 'id', keeping the fixed-width layout.

The shapefile and the default hru-data file are read only once.

Requires: geopandas, rasterio, shapely, numpy
"""
import re
import shutil
from collections import Counter
from pathlib import Path

import geopandas as gpd
import numpy as np
import rasterio
from rasterio.features import shapes
from shapely.geometry import shape

import config   # shared project paths (config.py in the same folder)

# ============================================================================
# SETTINGS - EDIT THESE
# ============================================================================
# paths come from config.py - change the project location there
MODELS_ROOT = config.MODELS_ROOT
HRU_IN = config.HRU_DEFAULT
SHAPEFILE = config.HRU_SHAPEFILE

# Land-use map year(s) to use, in order of preference (first one found is
# used) - set LANDUSE_YEARS in config.py
YEARS = list(config.LANDUSE_YEARS)
LU_SUBFOLDER = "landuse_input"
OUT_SUBFOLDER = "scenario_files"       # created in each model folder
HRU_OUT_NAME = "hru-data.hru"

ID_FIELD = "HRUS"                      # id column in the shapefile

# Land-use classes from prepare_swatplus_inputs.py -> SWAT+ lu_mgt
LU_MAP = {
    1: "agrl_lum",   # CRP  cropland
    2: "frsd_lum",   # FOR  forest
    3: "past_lum",   # GRS  grassland
    4: "rnge_lum",   # ONV  other natural vegetation
    5: "urml_lum",   # BUI  built-up
    6: "bsvg_lum",   # OLD  other land
    7: "wetm_lum",   # wetland
    8: "rngb_lum",   # valid pixel, all fractions zero
    9: "agrr_lum",   # irrigated cropland
}

# lu_mgt values in the default hru-data that should NOT be changed
KEEP_UNCHANGED = {"wetw_lum", "agrr_lum"}

# No-data handling: if this fraction (or more) of an HRU's area falls on
# raster no-data (or outside the raster), the HRU keeps its default lu_mgt.
# 0.5 = "mostly no data". Use 1.0 to keep only HRUs that are entirely no-data.
NODATA_THRESHOLD = 0.5

# Extra raster classes to treat as no-data (e.g. {8} to also ignore
# "valid pixel with all fractions zero"). Empty = only real no-data.
NODATA_CLASSES = set({8})

OVERWRITE = True

# Extra files AND folders copied into scenario_files of every processed model
# (folders are copied with everything inside them)
COPY_FROM = config.DEFAULTS_DIR
COPY_FILES = [
    "landuse.lum",
    "plant.ini",
    "hru.con",
    "plant_harvest_dates",          # folder
] + config.EXE_FILES                # SWAT+ executables, set in config.py

# Files AND folders copied directly into each processed MODEL folder
# (next to landuse_input, Nfertilizer_input, scenario_files, ...)
COPY_TO_MODEL = [
    "TxtInOut",                     # folder
]
# ============================================================================


def copy_items(sources, dest_dir):
    """Copy files and folders (with their contents) into dest_dir.
    Existing files are overwritten."""
    dest_dir.mkdir(parents=True, exist_ok=True)
    for src in sources:
        if src.is_dir():
            shutil.copytree(src, dest_dir / src.name, dirs_exist_ok=True)
        else:
            shutil.copy2(src, dest_dir / src.name)


def existing_sources(names):
    """Split names into (existing source paths, missing names)."""
    paths = [COPY_FROM / n for n in names]
    return [p for p in paths if p.exists()], \
        [p.name for p in paths if not p.exists()]


def find_landuse_raster(lu_dir):
    """Return (year, path) of the first year in YEARS that has a
    *_lu_<scenario>_<year>.tif in lu_dir, or (None, None) if none is found."""
    if not lu_dir.is_dir():
        return None, None
    files = [p for p in lu_dir.iterdir() if p.is_file()]
    for year in YEARS:
        pat = config.lu_tiff_pattern(year)
        matches = sorted(p for p in files if pat.search(p.name))
        if matches:
            if len(matches) > 1:
                raise RuntimeError(
                    f"Ambiguous land-use rasters for year {year} in {lu_dir}: "
                    f"{[p.name for p in matches]}"
                )
            return year, matches[0]
    return None, None


# ----------------------------------------------------------------------------
# Inputs read once
# ----------------------------------------------------------------------------
def read_hrus():
    print(f"Reading shapefile: {SHAPEFILE}")
    gdf = gpd.read_file(SHAPEFILE)
    print(f"  Shapefile columns: {list(gdf.columns)}")
    # Find matching ID column (HRUS, HRU, HRU_ID, ID, etc.) case-insensitively
    target_id_col = ID_FIELD
    if target_id_col not in gdf.columns:
        match = [c for c in gdf.columns if c.strip().upper() == target_id_col.upper()]
        if match:
            target_id_col = match[0]
        else:
            candidates = [c for c in gdf.columns if c.strip().upper() in ["HRUS", "HRU", "HRU_ID"]]
            if candidates:
                target_id_col = candidates[0]
            else:
                raise KeyError(f"Could not find HRU identifier column '{ID_FIELD}' in shapefile columns: {list(gdf.columns)}")
    
    if target_id_col != ID_FIELD:
        gdf = gdf.rename(columns={target_id_col: ID_FIELD})
        
    gdf = gdf[[ID_FIELD, "geometry"]]
    # keep only real HRUs (drop reservoir polygons such as "RES 7075" or "NA")
    gdf = gdf[gdf[ID_FIELD].astype(str).str.strip().str.isdigit()].copy()
    gdf[ID_FIELD] = gdf[ID_FIELD].astype(int)
    print(f"  {len(gdf)} polygons, {gdf[ID_FIELD].nunique()} unique HRUs (using '{target_id_col}' as {ID_FIELD})")
    return gdf


def read_hru_file():
    with open(HRU_IN, newline="") as f:          # keep original line endings
        lines = f.readlines()
    header = lines[1].split()
    return lines, header.index("id"), header.index("lu_mgt")


# ----------------------------------------------------------------------------
# Dominant land use per HRU (area-weighted)
# ----------------------------------------------------------------------------
_hru_cache = {}


def hrus_in_crs(gdf, crs):
    """Reproject the HRUs once per raster CRS (all models normally share one)."""
    key = crs.to_string()
    if key not in _hru_cache:
        g = gdf.to_crs(crs)
        g["geometry"] = g.buffer(0)               # fix invalid geometries
        _hru_cache[key] = g
    return _hru_cache[key]


def dominant_landuse(raster_path, hrus):
    with rasterio.open(raster_path) as src:
        raster_crs = src.crs
        arr = src.read(1)
        affine = src.transform

    valid_classes = [c for c in LU_MAP if c not in NODATA_CLASSES]
    valid = np.isin(arr, valid_classes)
    cells = gpd.GeoDataFrame(
        [{"lu_class": int(v), "geometry": shape(geom)}
         for geom, v in shapes(arr, mask=valid, transform=affine,
                               connectivity=4)],
        crs=raster_crs,
    )
    print(f"    {len(cells)} land-use patches")

    g = hrus_in_crs(hrus, raster_crs)             # EPSG:3035 = equal-area

    # total area of each HRU (multi-part HRUs summed)
    hru_area = g.assign(a=g.area).groupby(ID_FIELD)["a"].sum()

    inter = gpd.overlay(g, cells, how="intersection", keep_geom_type=True)
    inter["area"] = inter.area
    area = inter.groupby([ID_FIELD, "lu_class"])["area"].sum().reset_index()
    dom = area.loc[area.groupby(ID_FIELD)["area"].idxmax()]

    # share of each HRU covered by valid land-use cells;
    # the rest is no-data (or outside the raster)
    valid_area = area.groupby(ID_FIELD)["area"].sum()
    nodata_frac = 1 - (valid_area / hru_area.reindex(valid_area.index))

    lookup, n_mostly_nodata = {}, 0
    for h, c in zip(dom[ID_FIELD], dom["lu_class"]):
        if nodata_frac[h] >= NODATA_THRESHOLD:
            n_mostly_nodata += 1                  # keep default lu_mgt
            continue
        lookup[int(h)] = LU_MAP[int(c)]

    n_all_nodata = g[ID_FIELD].nunique() - len(valid_area)
    print(f"    land use assigned to {len(lookup)} HRUs")
    print(f"    keep default lu_mgt: {n_all_nodata} HRUs entirely no-data, "
          f"{n_mostly_nodata} HRUs with >= {NODATA_THRESHOLD:.0%} no-data")
    return lookup


# ----------------------------------------------------------------------------
# Rewrite hru-data (fixed-width, replace only the lu_mgt field)
# ----------------------------------------------------------------------------
def write_hru_file(lines, id_col, lu_col, lookup, out_path):
    changed, unchanged, not_found = 0, 0, 0
    change_log = Counter()
    out = lines[:2]

    for line in lines[2:]:
        toks = list(re.finditer(r"\S+", line))
        if len(toks) <= lu_col:
            out.append(line)
            continue
        hru_id = int(toks[id_col].group())
        old = toks[lu_col].group()
        new = lookup.get(hru_id)
        if new is None:
            not_found += 1
        elif old in KEEP_UNCHANGED or new == old:
            unchanged += 1
        else:
            e = toks[lu_col].end()
            start = toks[lu_col - 1].end()
            width = e - start                     # field width incl. spaces
            line = line[:start] + new.rjust(width) + line[e:]
            changed += 1
            change_log[(old, new)] += 1
        out.append(line)

    with open(out_path, "w", newline="") as f:
        f.writelines(out)

    print(f"    wrote {out_path}")
    print(f"    changed: {changed}, unchanged: {unchanged}, "
          f"kept default (no-data): {not_found}")
    for (o, n), c in change_log.most_common(10):
        print(f"      {o:>10} -> {n:<10} {c}")


# ----------------------------------------------------------------------------
# Main
# ----------------------------------------------------------------------------
def main():
    for p in (MODELS_ROOT, HRU_IN, SHAPEFILE):
        if not p.exists():
            raise SystemExit(f"Not found: {p}")

    model_folders = sorted(
        p for p in MODELS_ROOT.iterdir()
        if p.is_dir() and config.selected(p.name)
    )
    if not model_folders:
        raise SystemExit(f"No matching model folders found in {MODELS_ROOT} (ONLY_MODELS={config.ONLY_MODELS})")

    hrus = read_hrus()
    lines, id_col, lu_col = read_hru_file()
    print(f"Default hru-data: {HRU_IN} ({len(lines) - 2} HRU rows)")
    print(f"{len(model_folders)} model folder(s), years tried: "
          f"{', '.join(map(str, YEARS))}")

    processed = []   # (model, year)
    skipped = []     # (model, reason)
    failed = []      # (model, error)

    for model in model_folders:
        print(f"\n=== {model.name} ===")
        out_dir = model / OUT_SUBFOLDER
        out_path = out_dir / HRU_OUT_NAME

        if out_path.exists() and not OVERWRITE:
            print(f"    skip (exists): {OUT_SUBFOLDER}/{HRU_OUT_NAME}")
            skipped.append((model.name, "output exists (OVERWRITE=False)"))
            continue

        year, raster = find_landuse_raster(model / LU_SUBFOLDER)
        if raster is None:
            years = "/".join(map(str, YEARS))
            print(f"    no *_lu_{config.LANDUSE_SCENARIO}_{years}.tif in {LU_SUBFOLDER}, skipping")
            skipped.append((model.name, f"no lu_{config.LANDUSE_SCENARIO} for {years}"))
            continue

        if year != YEARS[0]:
            print(f"    NOTE: {YEARS[0]} not available, using {year}")
        print(f"    raster ({year}): {raster.name}")

        try:
            lookup = dominant_landuse(raster, hrus)
            out_dir.mkdir(parents=True, exist_ok=True)
            write_hru_file(lines, id_col, lu_col, lookup, out_path)
            processed.append((model.name, year))
        except Exception as e:  # keep going if one model fails
            print(f"    !! FAILED: {e}")
            failed.append((model.name, str(e)))

    # ------------------------------------------------------------------
    # Copy the extra SWAT+ files:
    #   COPY_FILES    -> <model>/scenario_files/
    #   COPY_TO_MODEL -> <model>/
    # ------------------------------------------------------------------
    print("\n" + "=" * 70)
    print(f"Copying files from {COPY_FROM}")
    print("=" * 70)
    sources, missing = existing_sources(COPY_FILES)
    model_sources, model_missing = existing_sources(COPY_TO_MODEL)
    missing += model_missing
    if missing:
        print(f"    WARNING: not found, not copied: {', '.join(missing)}")

    copy_failed = []
    for name, _ in processed:
        model_dir = MODELS_ROOT / name
        try:
            copy_items(sources, model_dir / OUT_SUBFOLDER)
            copy_items(model_sources, model_dir)
            purged = config.purge_stale_swat_outputs(model_dir / "TxtInOut")
            print(f"    {name}: {len(sources)} item(s) -> {OUT_SUBFOLDER}, "
                  f"{len(model_sources)} item(s) -> model folder"
                  + (f" (purged {purged} template output file(s))" if purged else ""))
        except Exception as e:
            print(f"    !! {name}: copy FAILED: {e}")
            copy_failed.append(name)

    # ------------------------------------------------------------------
    # Summary
    # ------------------------------------------------------------------
    print("\n" + "=" * 70)
    print("SUMMARY")
    print("=" * 70)
    print(f"Processed ({len(processed)}):")
    for name, year in processed:
        print(f"    {name:<50} year {year}")
    print(f"Skipped ({len(skipped)}):")
    for name, reason in skipped:
        print(f"    {name:<50} {reason}")
    if failed:
        print(f"Failed ({len(failed)}):")
        for name, err in failed:
            print(f"    {name:<50} {err}")
    n_ok = len(processed) - len(copy_failed)
    print(f"Items copied into {OUT_SUBFOLDER}: {len(sources)} of "
          f"{len(COPY_FILES)}, into model folder: {len(model_sources)} of "
          f"{len(COPY_TO_MODEL)} ({n_ok} model(s))")
    if missing:
        print(f"    missing in source folder: {', '.join(missing)}")
    if copy_failed:
        print(f"    copy failed for: {', '.join(copy_failed)}")
    missing_lu_skips = [s for s in skipped if "OVERWRITE=False" not in s[1]]
    already_ok = sum(1 for _, r in skipped if "OVERWRITE=False" in r)
    if failed or copy_failed or missing_lu_skips or (n_ok == 0 and already_ok == 0):
        raise SystemExit(
            f"2_update_hru_landuse.py failed: ok={n_ok}, already_ok={already_ok}, "
            f"missing_lu={len(missing_lu_skips)}, failed={len(failed)}, copy_failed={len(copy_failed)}."
        )


if __name__ == "__main__":
    main()
