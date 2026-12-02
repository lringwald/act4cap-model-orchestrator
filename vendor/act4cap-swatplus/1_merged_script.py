"""
Prepare SWAT+ input rasters for all ACT4CAP models in one run:

  1. Land use  : reclassify ..._lu_base_YYYY.tif into SWAT+ land-use classes
                 (irrigated cropland as a separate class)
  2. Fertilizer: extract the N and P input bands from
                 ..._indicators_hierarchical_base_YYYY.tif

Input structure:
    <input_root>/
        DS_ACT4CAP_AgMIP_CAPRI_10km_20261001/
            ..._lu_base_2020.tif ...
            ..._indicators_hierarchical_base_2050.tif ...
        DS_ACT4CAP_AgMIP_GLOBIOM_10km_20261001/
        ...

Output structure:
    <output_root>/
        DS_ACT4CAP_AgMIP_CAPRI_10km_20261001/
            landuse_input/
                ..._lu_base_2020.tif          (1 band, uint8)
            Nfertilizer_input/
                N_fert_<original name>.tif    (1 band, float32)
            Pfertilizer_input/
                P_fert_<original name>.tif    (1 band, float32)
        ...

Land-use output classes (bands are grouped by the first code of their
hierarchical name, e.g. 'CRP|ARA|CGR|MAI' -> CRP, 'FOR|MAN' -> FOR):
    0 = NoData
    1 = CRP  cropland (rainfed-dominant)
    2 = FOR  forest
    3 = GRS  grassland
    4 = ONV  other natural vegetation
    5 = BUI  built-up
    6 = OLD  other land
    7 = wetland
    8 = valid pixel with all fractions zero
    9 = irrigated cropland (cropland dominant AND irrigated > rainfed)
    (7 and 9 are not in the final AgMIP template; they stay empty unless
     such bands appear)

Requires: rasterio, numpy
"""

import re
from pathlib import Path
import numpy as np
import rasterio

import config   # shared project paths (config.py in the same folder)


# =============================================================================
# PATHS / SETTINGS - EDIT THESE
# =============================================================================

# paths come from config.py - change the project location there
input_root = config.INPUT_ROOT
output_root = config.MODELS_ROOT

# Which parts to run
RUN_LANDUSE = True
RUN_FERTILIZER = True

# Overwrite output files that already exist?
OVERWRITE = True

# --- land use ---
LU_SUBFOLDER = "landuse_input"
# Only the land-use maps for the active scenario (does NOT match luc_*, inputs_*, indicators_*)
LU_PATTERN = config.lu_tiff_pattern()

# --- fertilizer ---
N_SUBFOLDER = "Nfertilizer_input"
P_SUBFOLDER = "Pfertilizer_input"
FERT_PATTERN = config.fert_tiff_pattern()

# Unit conversion applied to the fertilizer values before saving.
# kg/km2 -> kg/ha = 0.01 (1 km2 = 100 ha)
UNIT_FACTOR = 0.01
OUTPUT_UNITS = "kg/ha"

# =============================================================================


# -----------------------------------------------------------------------------
# Land-use class definitions
# -----------------------------------------------------------------------------
class_ids = {
    "CRP": 1,
    "FOR": 2,
    "GRS": 3,
    "ONV": 4,
    "BUI": 5,
    "OLD": 6,
    "wetland": 7
}
ZERO_ID = 8
IRRIGATED_CROP_ID = 9  # this and wetland are not in the final AgMIP template

# top-level code (upper case) -> key in class_ids
CLASS_LOOKUP = {k.upper(): k for k in class_ids}

# fertilizer band name -> (output subfolder, filename prefix)
FERT_TARGETS = {
    "total_n_input_kg_per_km2": (N_SUBFOLDER, "N_fert"),
    "total_p_input_kg_per_km2": (P_SUBFOLDER, "P_fert"),
}


# =============================================================================
# LAND USE
# =============================================================================

def band_class(desc):
    """Return the class key for a band name, based on its first code.
    'CRP|ARA|CGR|MAI' -> 'CRP', 'FOR|PRIM' -> 'FOR', 'BUI' -> 'BUI'.
    Returns None if the code is not in class_ids."""
    tokens = [t for t in re.split(r"[^A-Za-z0-9]+", desc.strip()) if t]
    if not tokens:
        return None
    return CLASS_LOOKUP.get(tokens[0].upper())


def is_irrigated(desc):
    """True if the band name contains 'IR' as a separate part of the name,
    e.g. 'cropland_IR', 'cropland_IR_wheat', 'IR_cropland'.
    (Avoids false hits on words that merely contain the letters 'ir'.)"""
    tokens = re.split(r"[^A-Za-z0-9]+", desc)
    return any(t.lower() == "ir" for t in tokens)


def reclassify_tif(input_tif: Path, output_tif: Path):

    with rasterio.open(input_tif) as src:

        data = src.read().astype(np.float32)
        descriptions = src.descriptions

        # group bands
        grouped = {
            k: np.zeros((src.height, src.width), dtype=np.float32)
            for k in class_ids
        }

        # irrigated part of cropland (also included in grouped["CRP"])
        crop_irrigated = np.zeros((src.height, src.width), dtype=np.float32)
        irrigated_bands = []
        unmatched_bands = []

        for i, desc in enumerate(descriptions):

            if desc is None:
                continue

            group = band_class(desc)

            if group is None:
                unmatched_bands.append(desc)
                continue

            grouped[group] += data[i]

            if group == "CRP" and is_irrigated(desc):
                crop_irrigated += data[i]
                irrigated_bands.append(desc)

        if unmatched_bands:
            print("      WARNING: bands not assigned to any class:",
                  unmatched_bands)
        print("      irrigated crop bands:",
              irrigated_bands if irrigated_bands else "none")

        # rainfed = all cropland minus irrigated cropland
        crop_rainfed = grouped["CRP"] - crop_irrigated

        # stack the 7 classes (CRP = ALL cropland, irrigated + rainfed)
        class_stack = np.stack([grouped[k] for k in class_ids], axis=0)

        # NoData mask
        mask = src.dataset_mask()
        nodata_pixels = mask == 0

        # winner class
        winner = np.argmax(class_stack, axis=0)
        output = (winner + 1).astype(np.uint8)

        # irrigated cropland = 9
        crop_wins = output == class_ids["CRP"]
        irrigated_wins = crop_irrigated > crop_rainfed
        output[crop_wins & irrigated_wins] = IRRIGATED_CROP_ID

        # all-zero valid pixels = 8
        total = np.sum(class_stack, axis=0)
        zero_pixels = (total == 0) & (~nodata_pixels)
        output[zero_pixels] = ZERO_ID

        # NoData = 0
        output[nodata_pixels] = 0

        n_crop = int(np.sum(output == class_ids["CRP"]))
        n_irr = int(np.sum(output == IRRIGATED_CROP_ID))
        print(f"      cropland pixels: rainfed (1) = {n_crop}, "
              f"irrigated (9) = {n_irr}")

        # save
        profile = src.profile.copy()
        profile.update(count=1, dtype=rasterio.uint8, nodata=0)

        with rasterio.open(output_tif, "w", **profile) as dst:
            dst.write(output, 1)


def process_landuse(model_in: Path, model_out: Path, stats: dict):

    files = sorted(p for p in model_in.iterdir()
                   if p.is_file() and LU_PATTERN.search(p.name))

    print(f"   [land use] {len(files)} lu_base file(s)")
    if not files:
        return

    out_dir = model_out / LU_SUBFOLDER
    out_dir.mkdir(parents=True, exist_ok=True)

    for f in files:
        out_path = out_dir / f.name

        if out_path.exists() and not OVERWRITE:
            print("    skip (exists):", f.name)
            stats["lu_skipped"] += 1
            continue

        print("    Processing:", f.name)
        try:
            reclassify_tif(f, out_path)
            stats["lu_done"] += 1
        except Exception as e:  # keep going if one file fails
            print(f"    !! FAILED: {f.name}: {e}")
            stats["failed"] += 1


# =============================================================================
# FERTILIZER
# =============================================================================

def extract_fertilizer(raster_path: Path, model_out: Path):
    """Extract the N/P bands of one raster into the model's output folders.
    Returns the number of bands written."""
    n_written = 0

    with rasterio.open(raster_path) as src:
        names = [(d or "").strip() for d in src.descriptions]
        found = False

        for band_name, (subfolder, prefix) in FERT_TARGETS.items():
            if band_name not in names:
                raise ValueError(
                    f"Required fertilizer band '{band_name}' not found in {raster_path.name} "
                    f"(available bands: {names})"
                )
            found = True
            band_idx = names.index(band_name) + 1

            out_dir = model_out / subfolder
            out_dir.mkdir(parents=True, exist_ok=True)
            out_path = out_dir / f"{prefix}_{raster_path.stem}.tif"

            if out_path.exists() and not OVERWRITE:
                print(f"      skip (exists): {out_path.name}")
                continue

            data = src.read(band_idx).astype("float32")
            nodata = src.nodatavals[band_idx - 1]

            # scale valid cells only; keep NaN / nodata cells unchanged
            if nodata is None or np.isnan(nodata):
                valid = ~np.isnan(data)
            else:
                valid = (data != nodata) & ~np.isnan(data)
            data[valid] *= UNIT_FACTOR

            profile = src.profile.copy()
            profile.update(driver="GTiff", count=1, compress="deflate",
                           interleave="band", dtype="float32")
            for k in ("tiled", "blockxsize", "blockysize"):
                profile.pop(k, None)
            if nodata is not None:
                profile["nodata"] = nodata

            with rasterio.open(out_path, "w", **profile) as dst:
                dst.write(data, 1)
                dst.set_band_description(1, band_name)
                # copy band tags, but not the cached STATISTICS_* (the source
                # has placeholder -9999 means that would mislead QGIS styling)
                tags = {k: v for k, v in src.tags(band_idx).items()
                        if not k.startswith("STATISTICS_")}
                if tags:
                    dst.update_tags(1, **tags)
                dst.update_tags(1, units=OUTPUT_UNITS,
                                scale_applied=str(UNIT_FACTOR))
                dst.update_tags(source_file=raster_path.name)

            print(f"      {band_name} (band {band_idx}) -> "
                  f"{subfolder}/{out_path.name}")
            n_written += 1

        if not found:
            print("      WARNING: no N/P fertilizer bands found in this file")

    return n_written


def process_fertilizer(model_in: Path, model_out: Path, stats: dict):

    files = sorted(p for p in model_in.iterdir()
                   if p.is_file() and FERT_PATTERN.search(p.name))

    print(f"   [fertilizer] {len(files)} indicators_hierarchical_base file(s)")
    if not files:
        return

    for f in files:
        print("    Processing:", f.name)
        try:
            stats["fert_bands"] += extract_fertilizer(f, model_out)
        except Exception as e:  # keep going if one file fails
            print(f"    !! FAILED: {f.name}: {e}")
            stats["failed"] += 1


# =============================================================================
# MAIN
# =============================================================================

def main():
    if not input_root.is_dir():
        raise SystemExit(f"Input folder not found: {input_root}")

    model_folders = config.input_model_dirs(filter_selected=True)
    if not model_folders:
        raise SystemExit(
            f"No matching model folders found in {input_root} "
            f"(ONLY_MODELS={config.ONLY_MODELS})"
        )

    output_root.mkdir(parents=True, exist_ok=True)

    print(f"Input : {input_root}")
    print(f"Output: {output_root}")
    print(f"Land use scenario: {config.LANDUSE_SCENARIO}")
    print(f"Land use: {RUN_LANDUSE} | Fertilizer: {RUN_FERTILIZER}")
    print(f"{len(model_folders)} model folder(s) selected: "
          f"{', '.join(p.name for p in model_folders)}")

    stats = {"lu_done": 0, "lu_skipped": 0, "fert_bands": 0, "failed": 0}

    for model_in in model_folders:

        model_out = output_root / model_in.name
        print(f"\n=== {model_in.name} ===")

        if RUN_LANDUSE:
            process_landuse(model_in, model_out, stats)

        if RUN_FERTILIZER:
            process_fertilizer(model_in, model_out, stats)

    print("\nFinished!")
    print(f"  land-use maps written   : {stats['lu_done']} "
          f"(skipped {stats['lu_skipped']})")
    print(f"  fertilizer bands written: {stats['fert_bands']}")
    print(f"  files failed            : {stats['failed']}")
    print("Output folder:", output_root)
    if stats["failed"] > 0:
        raise SystemExit(f"1_merged_script.py failed on {stats['failed']} file(s).")
    if RUN_LANDUSE and (stats["lu_done"] + stats["lu_skipped"]) == 0:
        raise SystemExit(
            f"1_merged_script.py produced 0 land-use rasters for scenario "
            f"'{config.LANDUSE_SCENARIO}' in {input_root}."
        )
    if RUN_FERTILIZER and stats["fert_bands"] == 0:
        raise SystemExit(
            f"1_merged_script.py produced 0 fertilizer bands for scenario "
            f"'{config.LANDUSE_SCENARIO}' in {input_root}. Cross-model fertilizer fallback is prohibited."
        )


if __name__ == "__main__":
    main()
