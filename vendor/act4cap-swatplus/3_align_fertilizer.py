"""
Harmonise the N and P fertilizer rasters of all ACT4CAP models to the same
set of years (TARGET_YEARS), using the GLOBIOM model as the reference.

For every model folder in MODELS_ROOT and every fertilizer folder
(Nfertilizer_input, Pfertilizer_input):

  1. Missing target years are filled with a copy of the raster of the
     NEAREST year the model has (e.g. 2010 missing, 2000 available -> 2010
     is a copy of 2000). On a tie (e.g. 2000 and 2020 for 2010) the earlier
     year is used (see TIE_PREFER).
  2. Years that are not in TARGET_YEARS (e.g. 2025, 2045) are deleted
     (after they have been used as a source for step 1).
  3. If the model has no fertilizer folder / no rasters at all, the six
     rasters are copied from the GLOBIOM model (renamed to this model).
  4. A report of the changes is appended to
     <fertilizer folder>/fertilizer_changes_report.txt
  5. Finally all fertilizer rasters are reprojected in place to TARGET_CRS
     (EPSG:4326). Rasters already in TARGET_CRS are skipped.

Requires: rasterio, numpy

File names are expected to end with _YYYY.tif, e.g.
  N_fert_DS_ACT4CAP_AgMIP_CAPRI_10km_20261001_indicators_hierarchical_base_2020.tif

Set DRY_RUN = True first to see what would happen without changing anything.
"""
import os
import re
import shutil
from datetime import datetime
from pathlib import Path

import numpy as np
import rasterio
from rasterio.crs import CRS
from rasterio.warp import Resampling, calculate_default_transform, reproject

import config   # shared project paths (config.py in the same folder)

# ============================================================================
# SETTINGS - EDIT THESE
# ============================================================================
MODELS_ROOT = config.MODELS_ROOT      # change the project location in config.py

REFERENCE_KEY = "GLOBIOM"          # model folder containing this = reference
FERT_FOLDERS = {                   # folder name -> file prefix
    "Nfertilizer_input": "N_fert",
    "Pfertilizer_input": "P_fert",
}
TARGET_YEARS = [2000, 2010, 2020, 2030, 2040, 2050]

TIE_PREFER = "earlier"             # "earlier" or "later" on equal distance
DELETE_EXTRA_YEARS = True          # delete years not in TARGET_YEARS
DRY_RUN = False                    # True = only print, change nothing

REPORT_NAME = "fertilizer_changes_report.txt"

# Reprojection (last step): rasters are overwritten in place in the target
# CRS. Files already in the target CRS are skipped (safe to re-run).
REPROJECT = True
TARGET_CRS = "EPSG:4326"
RESAMPLING = "bilinear"            # "bilinear" (smooth) or "nearest" (keeps
# original cell values)
# ============================================================================

YEAR_RE = re.compile(r"_(\d{4})\.tiff?$", re.IGNORECASE)


def rasters_by_year(folder):
    """{year: path} for all *_YYYY.tif in folder."""
    out = {}
    if not folder.is_dir():
        return out
    for p in sorted(folder.iterdir()):
        m = YEAR_RE.search(p.name) if p.is_file() else None
        if m:
            year = int(m.group(1))
            if year in out:
                raise RuntimeError(
                    f"Duplicate fertilizer rasters for year {year} in {folder}: "
                    f"{out[year].name} and {p.name}"
                )
            out[year] = p
    return out


def nearest_year(target, available):
    def key(y):
        tie = y if TIE_PREFER == "earlier" else -y
        return (abs(y - target), tie)
    return min(available, key=key)


def name_for_year(template, year):
    """Same file name as template, with the year at the end replaced."""
    return YEAR_RE.sub(lambda m: m.group(0).replace(m.group(1), str(year)),
                       template.name)


def copy(src, dst):
    if not DRY_RUN:
        shutil.copy2(src, dst)


def delete(path):
    if not DRY_RUN:
        path.unlink()


def write_report(folder, model_name, fert_folder, lines):
    header = [
        "=" * 70,
        f"Fertilizer harmonisation - {datetime.now():%Y-%m-%d %H:%M}"
        + ("  (DRY RUN, nothing changed)" if DRY_RUN else ""),
        f"Model     : {model_name}",
        f"Folder    : {fert_folder}",
        f"Target    : {', '.join(map(str, TARGET_YEARS))}",
        f"Reference : {REFERENCE_KEY}",
        "-" * 70,
    ]
    text = "\n".join(header + lines) + "\n\n"
    if not DRY_RUN:
        folder.mkdir(parents=True, exist_ok=True)
        with open(folder / REPORT_NAME, "a", encoding="utf-8") as f:
            f.write(text)


def harmonise(model, fert_folder, ref_files):
    """Process one fertilizer folder of one model. Returns a summary string."""
    folder = model / fert_folder
    files = rasters_by_year(folder)
    lines = []

    # ------------------------------------------------------------------
    # Strict integrity check: NEVER copy another model's fertilizer rasters
    # and NEVER fabricate missing target years by duplicating another year.
    # ------------------------------------------------------------------
    if not files:
        raise RuntimeError(
            f"No {fert_folder} rasters found for {model.name}. "
            f"Substituting {REFERENCE_KEY} reference rasters is strictly prohibited."
        )

    original_years = sorted(files)
    missing_years = [y for y in TARGET_YEARS if y not in files]
    if missing_years:
        raise RuntimeError(
            f"{model.name}/{fert_folder} is missing required target year(s) {missing_years} "
            f"(available: {original_years}). Duplicating another year is strictly prohibited."
        )

    lines.append(f"Years found: {', '.join(map(str, original_years))}")
    kept, deleted = list(TARGET_YEARS), []

    # ------------------------------------------------------------------
    # Delete years outside TARGET_YEARS
    # ------------------------------------------------------------------
    for year in original_years:
        if year not in TARGET_YEARS:
            if DELETE_EXTRA_YEARS:
                delete(files[year])
                deleted.append(year)
                lines.append(f"  DELETED  {year}  ({files[year].name})")
            else:
                lines.append(f"  EXTRA    {year}  kept (DELETE_EXTRA_YEARS = False)")

    lines.append(f"  VERIFIED {', '.join(map(str, kept))}")
    write_report(folder, model.name, fert_folder, lines)

    msg = f"verified {len(kept)} target years" + (f"; deleted {', '.join(map(str, deleted))}" if deleted else "")
    print(f"    {fert_folder}: {msg}")
    return msg


# ----------------------------------------------------------------------------
# Reprojection
# ----------------------------------------------------------------------------
def reproject_raster(path):
    """Reproject one raster in place to TARGET_CRS.
    Returns 'reprojected', 'skipped' (already in TARGET_CRS)."""
    dst_crs = CRS.from_user_input(TARGET_CRS)

    with rasterio.open(path) as src:
        if src.crs is not None and CRS.from_user_input(src.crs) == dst_crs:
            return "skipped"
        if src.crs is None:
            raise ValueError("raster has no CRS, cannot reproject")

        transform, width, height = calculate_default_transform(
            src.crs, dst_crs, src.width, src.height, *src.bounds)

        nodata = src.nodata
        if nodata is None and np.issubdtype(np.dtype(src.dtypes[0]),
                                            np.floating):
            nodata = np.nan

        profile = src.profile.copy()
        profile.update(crs=dst_crs, transform=transform, width=width,
                       height=height, nodata=nodata, driver="GTiff",
                       compress="deflate")
        for k in ("tiled", "blockxsize", "blockysize"):
            profile.pop(k, None)

        tmp = path.with_suffix(".tmp.tif")
        with rasterio.open(tmp, "w", **profile) as dst:
            for b in range(1, src.count + 1):
                reproject(
                    source=rasterio.band(src, b),
                    destination=rasterio.band(dst, b),
                    src_transform=src.transform, src_crs=src.crs,
                    dst_transform=transform, dst_crs=dst_crs,
                    src_nodata=src.nodata, dst_nodata=nodata,
                    resampling=getattr(Resampling, RESAMPLING),
                )
                dst.set_band_description(b, src.descriptions[b - 1])
                tags = {k: v for k, v in src.tags(b).items()
                        if not k.startswith("STATISTICS_")}
                if tags:
                    dst.update_tags(b, **tags)
            dst.update_tags(**src.tags())
            dst.update_tags(reprojected_from=str(src.crs))

    os.replace(tmp, path)       # overwrite original only after success
    return "reprojected"


def reproject_folder(model, fert_folder):
    folder = model / fert_folder
    files = rasters_by_year(folder)
    if not files:
        return "no rasters"
    if DRY_RUN:
        msg = f"would reproject {len(files)} raster(s) to {TARGET_CRS}"
        print(f"    {fert_folder}: {msg}")
        return msg

    done, skipped, errors = [], [], []
    for year, path in sorted(files.items()):
        try:
            res = reproject_raster(path)
            (done if res == "reprojected" else skipped).append(year)
        except Exception as e:
            errors.append(f"{year}: {e}")

    lines = [f"Reprojection to {TARGET_CRS} ({RESAMPLING}) - "
             f"{datetime.now():%Y-%m-%d %H:%M}"]
    if done:
        lines.append(f"  REPROJECTED {', '.join(map(str, done))}")
    if skipped:
        lines.append(f"  ALREADY {TARGET_CRS}: {', '.join(map(str, skipped))}")
    for e in errors:
        lines.append(f"  FAILED {e}")
    with open(folder / REPORT_NAME, "a", encoding="utf-8") as f:
        f.write("\n".join(lines) + "\n\n")

    msg = f"reprojected {len(done)}, already {TARGET_CRS} {len(skipped)}"
    if errors:
        msg += f", FAILED {len(errors)}"
    print(f"    {fert_folder}: {msg}")
    for e in errors:
        print(f"      !! {e}")
    return msg


def main():
    if not MODELS_ROOT.is_dir():
        raise SystemExit(f"Not found: {MODELS_ROOT}")

    all_models = sorted(p for p in MODELS_ROOT.iterdir() if p.is_dir())
    models = [p for p in all_models if config.selected(p.name)]
    if not models:
        raise SystemExit(
            f"No matching model folders found in {MODELS_ROOT} "
            f"(ONLY_MODELS={config.ONLY_MODELS})"
        )

    refs = [m for m in all_models if REFERENCE_KEY.upper() in m.name.upper()]
    ref = refs[0] if refs else None
    if len(refs) > 1:
        print(f"WARNING: several reference folders, using {ref.name}")

    print(f"Models root : {MODELS_ROOT}")
    print(f"Reference   : {ref.name if ref else 'None (using each model own rasters)'}")
    print(f"Target years: {', '.join(map(str, TARGET_YEARS))}")
    if DRY_RUN:
        print("DRY RUN - nothing will be changed")

    # Reference rasters (read before anything is changed, if reference exists)
    ref_files = {ff: {} for ff in FERT_FOLDERS}
    if ref is not None:
        for fert_folder in FERT_FOLDERS:
            rf = rasters_by_year(ref / fert_folder)
            missing = [y for y in TARGET_YEARS if y not in rf]
            print(f"  {fert_folder}: {len(rf)} rasters"
                  + (f"  WARNING: missing {missing}" if missing else ""))
            ref_files[fert_folder] = {y: p for y, p in rf.items()
                                      if y in TARGET_YEARS} or rf

    summary = []
    for model in models:
        print(f"\n=== {model.name} ===")
        for fert_folder in FERT_FOLDERS:
            try:
                msg = harmonise(model, fert_folder, ref_files[fert_folder])
            except Exception as e:
                msg = f"FAILED: {e}"
                print(f"    {fert_folder}: {msg}")
            summary.append((model.name, fert_folder, msg))

    # ------------------------------------------------------------------
    # Reprojection (after all models are harmonised, so the GLOBIOM
    # reference files are still in their original CRS while being copied)
    # ------------------------------------------------------------------
    reproj = []
    if REPROJECT:
        print("\n" + "=" * 70)
        print(f"Reprojecting to {TARGET_CRS}")
        print("=" * 70)
        for model in models:
            print(f"\n=== {model.name} ===")
            for fert_folder in FERT_FOLDERS:
                try:
                    msg = reproject_folder(model, fert_folder)
                except Exception as e:
                    msg = f"FAILED: {e}"
                    print(f"    {fert_folder}: {msg}")
                reproj.append((model.name, fert_folder, msg))

    print("\n" + "=" * 70)
    print("SUMMARY" + ("  (DRY RUN)" if DRY_RUN else ""))
    print("=" * 70)
    for name, ff, msg in summary:
        print(f"  {name:<45} {ff:<18} {msg}")
    if reproj:
        print(f"\nReprojection to {TARGET_CRS}:")
        for name, ff, msg in reproj:
            print(f"  {name:<45} {ff:<18} {msg}")
    if not DRY_RUN:
        print(
            f"\nReports written to <model>/<fertilizer folder>/{REPORT_NAME}")
    bad = [
        f"{n}/{ff}: {m}"
        for n, ff, m in (summary + reproj)
        if m.startswith("FAILED") or ", FAILED " in m
    ]
    if bad:
        raise SystemExit(
            f"3_align_fertilizer.py failed ({len(bad)}): " + "; ".join(bad)
        )


if __name__ == "__main__":
    main()
