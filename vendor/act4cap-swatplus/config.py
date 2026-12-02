r"""
Shared settings for the ACT4CAP -> SWAT+ workflow (scripts 0-6).

Folder layout
-------------
    swatplus_toolkit\                 <- this folder: scripts + default files
        config.py, 0_run_pipeline.py ... 6_run_swatplus.py
        default_hru_shp\              <- DEFAULTS_DIR (automatic)

    <anywhere>\outputs\               <- INPUT_ROOT  : land-use model outputs
    <anywhere>\re_organization\       <- CLIMATE_ROOT
        ssp1rcp26\
            gfdl-esm4\   weather files (*.pcp, *.tmp, *.cli, ...)
            ipsl-cm6a-lr\ ...
        ssp3rcp70\ ...
        ssp5rcp85\ ...

    <anywhere>\act4cap_swatplus\      <- ACT4CAP_ROOT
        climate_baseline_landuse_baseline\         SCENARIO = baseline
            DS_ACT4CAP_AgMIP_CAPRI_...\            one folder per model
            DS_ACT4CAP_AgMIP_GLOBIOM_...\
        climate_scenarios_landuse_baseline\        SCENARIO = climate
            _shared_models\                        steps 1-4, built ONCE
                DS_ACT4CAP_AgMIP_CAPRI_...\        landuse_input, ...,
                DS_ACT4CAP_AgMIP_GLOBIOM_...\      management_tables, TxtInOut
            ssp1rcp26\
                gfdl-esm4\                         steps 5-6, per SSP/GCM
                    DS_ACT4CAP_AgMIP_CAPRI_...\TxtInOut\
                    DS_ACT4CAP_AgMIP_GLOBIOM_...\TxtInOut\
                ipsl-cm6a-lr\ ...
            ssp3rcp70\ ...

How it works
------------
* Baseline: every script works on ACT4CAP_ROOT\climate_baseline_landuse_baseline
  (exactly the old behaviour, just one folder deeper).
* Climate scenarios: 0_run_pipeline.py runs steps 1-4 ONCE into _shared_models
  (land use, fertilizer and management are the same for every GCM). Then, for
  every SSP/GCM (3 x 5 = 15), step 5 copies each model's TxtInOut from
  _shared_models to <ssp>\<gcm>\<model>\TxtInOut, adds that GCM's weather,
  the management tables, the exe and time.sim, and step 6 runs SWAT+ there.
  Which SSP-RCPs and GCMs are created / run: ONLY_SSPS and ONLY_GCMS below.
  With SKIP_EXISTING = True nothing that is already done is redone, so you
  can add SSPs/GCMs step by step.
  Steps 1-4 can be run alone as usual. To run step 5 or 6 alone, choose the
  SSP/GCM first, e.g.
      set ACT4CAP_GCM=ssp1rcp26/gfdl-esm4
      python 5_prepapre_txtinout.py

Check the setup any time with:
    python config.py
"""
import os
import re
from pathlib import Path

# ============================================================================
# 1. WHICH SCENARIO TO BUILD  -  CHANGE THIS
# ============================================================================
SCENARIOS = (
    "climate_baseline_landuse_baseline",    # original set-up
    "climate_scenarios_landuse_baseline",   # one model set per GCM
)
SCENARIO = "climate_baseline_landuse_baseline"

# Macro / land-use policy scenario suffix in downscaled filenames
# (*_lu_<LANDUSE_SCENARIO>_<year>.tif, *_indicators_hierarchical_<LANDUSE_SCENARIO>_<year>.tif)
LANDUSE_SCENARIO = "base"

# ============================================================================
# 2. CLIMATE SCENARIOS: WHICH SSP-RCP AND GCMs TO CREATE / RUN
#    (only used when SCENARIO = "climate_scenarios_landuse_baseline")
#    Folder names in CLIMATE_ROOT, exact or part of the name, not case
#    sensitive. Empty list = all.
# ============================================================================
ONLY_SSPS = ["ssp1rcp26"]
#   e.g. ["ssp1rcp26"]   ["ssp1rcp26", "ssp5rcp85"]   [] = all ssp* folders
ONLY_GCMS = ["gfdl-esm4", "ipsl-cm6a-lr", "mpi-esm1-2-hr", "mri-esm2-0", "ukesm1-0-ll"]
#   e.g. ["gfdl-esm4", "mpi-esm1-2-hr"]   ["ukesm"]   [] = all GCMs
#   Available: gfdl-esm4, ipsl-cm6a-lr, mpi-esm1-2-hr, mri-esm2-0, ukesm1-0-ll

# Only folders of CLIMATE_ROOT matching this are SSPs (so e.g. old_txt is
# ignored)
SSP_FOLDER_PATTERN = "ssp*"

# ============================================================================
# 3. DO NOT RECREATE WHAT IS ALREADY THERE
# ============================================================================
# True  = skip work that is already done and up to date:
#   steps 1-4 : skipped if the models were already built (with the same
#               land-use map setting and the same land-use models)
#   step 5    : skips models whose TxtInOut is already set up for that
#               SSP/GCM (redone if the shared models or the weather changed)
#   step 6    : skips models that already ran successfully (redone if
#               step 5 set the TxtInOut up again)
# False = always redo. (One-off: python 0_run_pipeline.py --force)
SKIP_EXISTING = True

# ============================================================================
# 4. LAND-USE MAP USED TO SET THE HRU LAND USE (step 2)
# ============================================================================
# Year of the *_lu_<scenario>_<year>.tif in landuse_input. The first year in the
# list that a model has is used, e.g. [2040, 2030, 2020, 2010, 2000].
# Use one year only, e.g. [2050], to force that map (models without it are
# skipped). Changing this rebuilds steps 2-4 automatically.
LANDUSE_YEARS = [2040, 2030, 2020, 2010, 2000]

# ============================================================================
# 5. PATHS - AUTO-RESOLVED ACROSS CLUSTER (/mnt/wdrv), WORKSTATION (W:/) & LOCAL
# ============================================================================
def _first_existing_path(candidates, fallback):
    for c in candidates:
        p = Path(c)
        try:
            if p.exists():
                return p
        except OSError:
            continue
    return Path(fallback)


# Outputs of the downscaled land-use models (one sub-folder per model, e.g.
# DS_ACT4CAP_AgMIP_CAPRI_10km_20261001\..._lu_base_2020.tif)
INPUT_ROOT = _first_existing_path([
    "T:/ACT4CAP-model-pipeline/01_downscaling",
    "/mnt/wdrv/ACT4CAP-model-pipeline/01_downscaling",
    "W:/ACT4CAP-model-pipeline/01_downscaling",
    "Q:/ACT4CAP-model-pipeline/01_downscaling",
    "T:/cascade_gamble_outputs",
    "/mnt/wdrv/cascade_gamble_outputs",
    "W:/cascade_gamble_outputs",
    "Q:/cascade_gamble_outputs",
    r"C:\working_space\from_leo\outputs",
], "T:/ACT4CAP-model-pipeline/01_downscaling")

# Top folder; the scenario folders are created inside it
ACT4CAP_ROOT = _first_existing_path([
    "T:/ACT4CAP-model-pipeline/02_postmodels/swatplus",
    "/mnt/wdrv/ACT4CAP-model-pipeline/02_postmodels/swatplus",
    "W:/ACT4CAP-model-pipeline/02_postmodels/swatplus",
    "Q:/ACT4CAP-model-pipeline/02_postmodels/swatplus",
    "T:/act4cap/swatplus_staging",
    "/mnt/wdrv/act4cap/swatplus_staging",
    "/mnt/wdrv/swatplus_runs/act4cap_swatplus",
    "W:/act4cap/swatplus_staging",
    "W:/swatplus_runs/act4cap_swatplus",
    r"C:\working_space\from_leo\swatplus_runs\act4cap_swatplus",
], "T:/ACT4CAP-model-pipeline/02_postmodels/swatplus")

# Climate scenarios: CLIMATE_ROOT\<ssp>\<gcm>\ weather files
CLIMATE_ROOT = _first_existing_path([
    "T:/ACT4CAP-model-pipeline/00_inputs/swatplus_assets/climate_forcing",
    "/mnt/wdrv/ACT4CAP-model-pipeline/00_inputs/swatplus_assets/climate_forcing",
    "W:/ACT4CAP-model-pipeline/00_inputs/swatplus_assets/climate_forcing",
    "Q:/ACT4CAP-model-pipeline/00_inputs/swatplus_assets/climate_forcing",
    "T:/re_organization",
    "/mnt/wdrv/re_organization",
    "/mnt/wdrv/swatplus_runs/re_organization",
    "W:/re_organization",
    "W:/swatplus_runs/re_organization",
    r"C:\working_space\from_leo\re_organization",
], "T:/ACT4CAP-model-pipeline/00_inputs/swatplus_assets/climate_forcing")

# Climate scenarios: steps 1-4 are run ONCE into this sub-folder of
# climate_scenarios_landuse_baseline; steps 5-6 then copy from it into every
# <ssp>\<gcm>\<model>\TxtInOut and add that GCM's weather.
SHARED_FOLDER = "_shared_models"

# Where the weather files sit inside each GCM folder ("" = the GCM folder
# itself, e.g. "TxtInOut" if they are in <GCM>\TxtInOut)
CLIMATE_SUBFOLDER = ""

# Which files of the GCM folder step 5 copies into each model's TxtInOut.
# ["*"] = every file. Narrow it if needed, e.g.
# ["*.pcp", "*.tmp", "*.slr", "*.hmd", "*.wnd", "*.cli", "weather-sta.cli"]
CLIMATE_PATTERNS = ["*"]

# ============================================================================
# 6. SIMULATION PERIOD per scenario, written to TxtInOut/time.sim by step 5
#    (day_start, year_start, day_end, year_end); None = keep what is in
#    time.sim (e.g. when the GCM folder brings its own time.sim).
# ============================================================================
SIM_PERIODS = {
    "climate_baseline_landuse_baseline": (1, 1985, 365, 2019),
    # SET THIS to the period covered by the GCM weather files
    "climate_scenarios_landuse_baseline": (1, 2015, 365, 2050),
}
STEP = None            # 0 = daily; None = keep existing

# ============================================================================
# 7. SWAT+ executable / model selection
# ============================================================================
# EXE_NAME is the program that step 6 runs. It must be in default_hru_shp;
# step 2 copies it to scenario_files and step 5 copies it to TxtInOut.
EXE_NAME = os.environ.get("ACT4CAP_SWAT_EXE") or "Rev_61_0_1_64rel.exe"
# Other executables that are copied along (if present in default_hru_shp). [] for none.
OTHER_EXES = ["swatplus-61.0.1-win-amd64.exe", "swatplus"]
EXE_FILES = [EXE_NAME] + [e for e in OTHER_EXES if e != EXE_NAME]

# Land-use models to process (steps 1-6). Empty list = all.
# Otherwise part of the folder name, e.g. ["CAPRI", "GLOBIOM"].
ONLY_MODELS = []
# ============================================================================


# --- optional overrides without editing this file (environment variables) --
if os.environ.get("ACT4CAP_LANDUSE_SCENARIO"):
    LANDUSE_SCENARIO = os.environ["ACT4CAP_LANDUSE_SCENARIO"].strip().lower()
    if LANDUSE_SCENARIO == "baseline":
        LANDUSE_SCENARIO = "base"

if os.environ.get("ACT4CAP_SCENARIO"):
    _raw_scen = os.environ["ACT4CAP_SCENARIO"].strip()
    SCENARIO = _raw_scen
    # If orchestrator passed a macro policy scenario (e.g. base, mitigation, diet, biodiversity)
    # and ACT4CAP_LANDUSE_SCENARIO was not set separately, capture it as LANDUSE_SCENARIO
    if not os.environ.get("ACT4CAP_LANDUSE_SCENARIO"):
        _low = _raw_scen.lower()
        if _low in ("base", "baseline"):
            LANDUSE_SCENARIO = "base"
        elif "_landuse_" in _low:
            _lu_part = _low.split("_landuse_", 1)[1]
            LANDUSE_SCENARIO = "base" if _lu_part in ("base", "baseline") else _lu_part
        elif _low not in SCENARIOS and "climate" not in _low:
            LANDUSE_SCENARIO = _low

if os.environ.get("ACT4CAP_INPUT_ROOT"):
    INPUT_ROOT = Path(os.environ["ACT4CAP_INPUT_ROOT"])
if os.environ.get("ACT4CAP_ROOT"):
    ACT4CAP_ROOT = Path(os.environ["ACT4CAP_ROOT"])
if os.environ.get("ACT4CAP_CLIMATE_ROOT"):
    CLIMATE_ROOT = Path(os.environ["ACT4CAP_CLIMATE_ROOT"])
if os.environ.get("ACT4CAP_FORCE") in ("1", "true", "TRUE", "yes"):
    SKIP_EXISTING = False
elif os.environ.get("FORCE") in ("1", "true", "TRUE", "yes"):
    SKIP_EXISTING = False

# Model filter from orchestrator (ACT4CAP_MODELS or ACT4CAP_MODEL or MACRO_MODEL)
_env_models = (os.environ.get("ACT4CAP_MODELS")
               or os.environ.get("ACT4CAP_MODEL")
               or "")
if _env_models:
    _tokens = [t.strip().upper() for t in re.split(r"[,|+;\s]+", _env_models) if t.strip()]
    if _tokens and "ALL" not in _tokens:
        ONLY_MODELS = _tokens

# Years filter from orchestrator (ACT4CAP_LANDUSE_YEARS or ACT4CAP_YEARS)
_env_years = (os.environ.get("ACT4CAP_LANDUSE_YEARS")
              or os.environ.get("ACT4CAP_YEARS")
              or "")
if _env_years and _env_years.strip().lower() != "all":
    _yr_tokens = [int(y) for y in re.findall(r"\d{4}", _env_years)]
    if _yr_tokens:
        # Strictly honor requested years (no silent fallback to older years)
        LANDUSE_YEARS = _yr_tokens

# 0_run_pipeline.py --ssps / --gcms ("|"-separated)
if os.environ.get("ACT4CAP_SSPS"):
    ONLY_SSPS = os.environ["ACT4CAP_SSPS"].split("|")
if os.environ.get("ACT4CAP_GCMS"):
    ONLY_GCMS = os.environ["ACT4CAP_GCMS"].split("|")

SCENARIO_ALIASES = {
    "base": "climate_baseline_landuse_baseline",
    "baseline": "climate_baseline_landuse_baseline",
    "climate": "climate_scenarios_landuse_baseline",
}
if SCENARIO.lower() in SCENARIO_ALIASES:
    SCENARIO = SCENARIO_ALIASES[SCENARIO.lower()]
elif SCENARIO not in SCENARIOS and "climate" not in SCENARIO.lower():
    # Policy scenario under baseline climate (e.g. 'mitigation' -> 'climate_baseline_landuse_mitigation')
    SCENARIO = f"climate_baseline_landuse_{SCENARIO.lower()}"

if SCENARIO not in SCENARIOS:
    CLIMATE_SCENARIOS = "climate_scenarios" in SCENARIO.lower() or SCENARIO.lower().startswith("climate") and "baseline" not in SCENARIO.lower()
else:
    CLIMATE_SCENARIOS = SCENARIO == "climate_scenarios_landuse_baseline"

# --- toolkit folder: scripts + default files (automatic) --------------------
TOOLKIT_DIR = Path(__file__).resolve().parent
if os.environ.get("ACT4CAP_DEFAULTS_DIR"):
    DEFAULTS_DIR = Path(os.environ["ACT4CAP_DEFAULTS_DIR"])
else:
    DEFAULTS_DIR = _first_existing_path([
        "T:/ACT4CAP-model-pipeline/00_inputs/swatplus_assets/default_hru_shp",
        "/mnt/wdrv/ACT4CAP-model-pipeline/00_inputs/swatplus_assets/default_hru_shp",
        "W:/ACT4CAP-model-pipeline/00_inputs/swatplus_assets/default_hru_shp",
        "Q:/ACT4CAP-model-pipeline/00_inputs/swatplus_assets/default_hru_shp",
        TOOLKIT_DIR / "default_hru_shp",
        "T:/swatplus_runs/default_hru_shp",
        "/mnt/wdrv/swatplus_runs/default_hru_shp",
        "W:/swatplus_runs/default_hru_shp",
        "Q:/swatplus_runs/default_hru_shp",
    ], "T:/ACT4CAP-model-pipeline/00_inputs/swatplus_assets/default_hru_shp")

HRU_DEFAULT = DEFAULTS_DIR / "hru-data_default.hru"
HRU_SHAPEFILE = DEFAULTS_DIR / "hrus1.shp"

# --- scenario -> folders (automatic) ----------------------------------------
SCENARIO_ROOT = ACT4CAP_ROOT / SCENARIO

_default_period = (1, 2015, 365, 2050) if CLIMATE_SCENARIOS else (1, 1985, 365, 2019)
DAY_START, YEAR_START, DAY_END, YEAR_END = SIM_PERIODS.get(SCENARIO, _default_period)


def lu_tiff_pattern(year=None):
    """Compiled regex matching downscaled land-use GeoTIFFs strictly for LANDUSE_SCENARIO."""
    yr_pat = str(year) if year is not None else r"\d{4}"
    sc_pat = re.escape(LANDUSE_SCENARIO)
    return re.compile(rf"_lu_{sc_pat}_{yr_pat}\.tiff?$", re.IGNORECASE)


def fert_tiff_pattern(year=None):
    """Compiled regex matching downscaled hierarchical indicator GeoTIFFs strictly for LANDUSE_SCENARIO."""
    yr_pat = str(year) if year is not None else r"\d{4}"
    sc_pat = re.escape(LANDUSE_SCENARIO)
    return re.compile(rf"_indicators_hierarchical_{sc_pat}_{yr_pat}\.tiff?$", re.IGNORECASE)


def _match(name, keys):
    return not keys or any(k.upper() in name.upper() for k in keys)


def list_gcms():
    """All climate runs as "<ssp>/<gcm>", e.g. "ssp1rcp26/gfdl-esm4"
    (CLIMATE_ROOT/<ssp>/<gcm>), filtered by ONLY_SSPS and ONLY_GCMS."""
    if not CLIMATE_ROOT.is_dir():
        return []
    runs = []
    for ssp in sorted(p for p in CLIMATE_ROOT.glob(SSP_FOLDER_PATTERN)
                      if p.is_dir()):
        if not _match(ssp.name, ONLY_SSPS):
            continue
        for gcm in sorted(p for p in ssp.iterdir() if p.is_dir()):
            if _match(gcm.name, ONLY_GCMS):
                runs.append(f"{ssp.name}/{gcm.name}")
    return runs


def selection_warnings():
    """Names in ONLY_SSPS / ONLY_GCMS that match no folder (typos)."""
    if not CLIMATE_ROOT.is_dir():
        return [f"CLIMATE_ROOT not found: {CLIMATE_ROOT}"]
    ssps = [p for p in CLIMATE_ROOT.glob(SSP_FOLDER_PATTERN) if p.is_dir()]
    gcms = {g.name for s in ssps for g in s.iterdir() if g.is_dir()}
    out = [f"ONLY_SSPS '{k}' matches no folder in {CLIMATE_ROOT}"
           for k in ONLY_SSPS if not any(k.upper() in s.name.upper()
                                         for s in ssps)]
    out += [f"ONLY_GCMS '{k}' matches no GCM folder"
            for k in ONLY_GCMS if not any(k.upper() in g.upper()
                                          for g in gcms)]
    return out


def climate_dir(run):
    """Folder with the weather files of one run ("<ssp>/<gcm>")."""
    d = CLIMATE_ROOT.joinpath(*run.split("/"))
    return d / CLIMATE_SUBFOLDER if CLIMATE_SUBFOLDER else d


def run_dir(run):
    """Folder where the models of one climate run are set up and run."""
    return SCENARIO_ROOT.joinpath(*run.split("/"))


# MODELS_ROOT = where steps 1-4 build the models (land use, fertilizer,
#               scenario_files, management_tables, template TxtInOut).
#   baseline : climate_baseline_landuse_baseline\
#   climate  : climate_scenarios_landuse_baseline\<SHARED_FOLDER>\  - built
#              ONCE and reused for every SSP/GCM (land use is the same)
# run_root()  = where steps 5-6 set up TxtInOut and run SWAT+
#   baseline : same as MODELS_ROOT
#   climate  : climate_scenarios_landuse_baseline\<ssp>\<gcm>\
GCM = None             # climate run "<ssp>/<gcm>" (climate scenarios only)
SSP = None
CLIMATE_DIR = None     # its weather files; None = keep baseline weather
SHARED_ROOT = SCENARIO_ROOT / SHARED_FOLDER if CLIMATE_SCENARIOS else None
if CLIMATE_SCENARIOS:
    MODELS_ROOT = SHARED_ROOT
    GCM = os.environ.get("ACT4CAP_GCM") or None      # set by the pipeline
    if GCM is not None:
        GCM = GCM.replace("\\", "/").strip("/")
        if "/" not in GCM:
            raise SystemExit(
                f"config.py: ACT4CAP_GCM must be <ssp>/<gcm>, e.g. "
                f"ssp1rcp26/gfdl-esm4 (got '{GCM}')")
        SSP = GCM.split("/")[0]
        CLIMATE_DIR = climate_dir(GCM)
else:
    MODELS_ROOT = SCENARIO_ROOT


def run_root():
    """Folder with the model TxtInOuts that SWAT+ runs in (steps 5, 6)."""
    if not CLIMATE_SCENARIOS:
        return SCENARIO_ROOT
    if GCM is None:
        raise SystemExit(
            "config.py: steps 5 and 6 need an SSP/GCM in "
            "climate_scenarios_landuse_baseline.\n  Run them with "
            "0_run_pipeline.py, or pick one first, e.g.\n"
            "      set ACT4CAP_GCM=ssp1rcp26/gfdl-esm4\n"
            f"  Runs in {CLIMATE_ROOT}: {', '.join(list_gcms()) or 'none found'}")
    return run_dir(GCM)


OUTPUT_ROOT = MODELS_ROOT       # old name, kept for compatibility


# --- "already done" markers (SKIP_EXISTING) ---------------------------------
# steps 1-4 : MODELS_ROOT\_steps1-4_done.txt         (written by the pipeline)
# step 5    : <model>\TxtInOut\_act4cap_prepared.txt (written by step 5)
# step 6    : <model>\TxtInOut\_act4cap_swat_done.txt (written by step 6)
SHARED_MARKER_NAME = "_steps1-4_done.txt"
PREPARED_MARKER_NAME = "_act4cap_prepared.txt"
SWAT_DONE_MARKER_NAME = "_act4cap_swat_done.txt"
SHARED_MARKER = MODELS_ROOT / SHARED_MARKER_NAME

# Pre-existing simulation output patterns inside default_hru_shp/TxtInOut that
# MUST be purged whenever a fresh model TxtInOut is staged, so un-simulated
# template outputs can never masquerade as fresh SWAT+ simulation results.
STALE_SWAT_OUTPUT_GLOBS = (
    "*_aa.csv", "*_yr.csv", "*_mon.csv", "*_day.csv",
    "basin_*.csv", "hru_*.csv", "lsunit_*.csv", "channel_*.csv",
    "aquifer_*.csv", "reservoir_*.csv", "recall_*.csv", "ru_*.csv",
    "water_allocation_*.csv", "hydout_*.csv", "deposition_*.csv",
    "mgt_out.txt", "files_out.fin", "diagnostics.out", "swatplus_run.log",
    SWAT_DONE_MARKER_NAME,
)


def purge_stale_swat_outputs(txt_dir):
    """Delete pre-existing SWAT+ output tables, logs, and done markers in txt_dir."""
    txt_path = Path(txt_dir)
    if not txt_path.is_dir():
        return 0
    removed = 0
    seen = set()
    for pat in STALE_SWAT_OUTPUT_GLOBS:
        for p in txt_path.glob(pat):
            if p.is_file() and p not in seen:
                seen.add(p)
                p.unlink(missing_ok=True)
                removed += 1
    return removed


def selected(name):
    """True if a model folder name matches ONLY_MODELS (or the list is empty)."""
    return not ONLY_MODELS or any(k.upper() in name.upper() for k in ONLY_MODELS)


def input_model_dirs(filter_selected=True):
    """List of Path objects for land-use model folders in INPUT_ROOT.
    Supports both INPUT_ROOT containing model subfolders (e.g. DS_ACT4CAP_AgMIP_CAPRI_...)
    and INPUT_ROOT pointing directly to a single model folder."""
    if not INPUT_ROOT.is_dir():
        return []
    lu_pat = lu_tiff_pattern()
    # Check if INPUT_ROOT itself is a model directory containing *_lu_*.tif files
    has_direct_lu = any(p.is_file() and lu_pat.search(p.name) for p in INPUT_ROOT.iterdir())
    if has_direct_lu:
        return [INPUT_ROOT] if (not filter_selected or selected(INPUT_ROOT.name)) else []
    dirs = sorted(p for p in INPUT_ROOT.iterdir() if p.is_dir())
    if filter_selected:
        dirs = [d for d in dirs if selected(d.name)]
    return dirs


def input_models(filter_selected=False):
    """Land-use model folder names in INPUT_ROOT."""
    return [p.name for p in input_model_dirs(filter_selected=filter_selected)]


def shared_signature():
    """Settings that steps 1-4 depend on; a change means: rebuild."""
    active_models = input_models(filter_selected=True)
    return (f"INPUT_ROOT={INPUT_ROOT}\n"
            f"LANDUSE_SCENARIO={LANDUSE_SCENARIO}\n"
            f"LANDUSE_YEARS={LANDUSE_YEARS}\n"
            f"MODELS={','.join(active_models)}\n")


def shared_status():
    """(True, why) if steps 1-4 are done and up to date, else (False, why)."""
    if not SHARED_MARKER.is_file():
        return False, "not built yet"
    text = SHARED_MARKER.read_text(encoding="utf-8", errors="replace")
    active_models = input_models(filter_selected=True)
    if not active_models:
        return False, f"no matching models in {INPUT_ROOT}"
    missing = [m for m in active_models
               if not (MODELS_ROOT / m / "management_tables").is_dir()
               or not any((MODELS_ROOT / m / "management_tables").glob("*"))]
    if missing:
        return False, f"no management tables for {', '.join(missing)}"
    expected_sig = shared_signature().strip()
    saved_sig = "\n".join(text.splitlines()[1:]).strip()
    if saved_sig != expected_sig:
        return False, "settings changed (INPUT_ROOT / LANDUSE_SCENARIO / LANDUSE_YEARS / MODELS)"
    return True, f"built {text.splitlines()[0]}"


def write_shared_marker():
    from datetime import datetime
    SHARED_MARKER.parent.mkdir(parents=True, exist_ok=True)
    SHARED_MARKER.write_text(f"{datetime.now():%Y-%m-%d %H:%M}\n"
                             + shared_signature(), encoding="utf-8")


def _mtime(p):
    return p.stat().st_mtime if p.exists() else 0.0


def run_status(run):
    """(n prepared, n SWAT+ done, n models) for one SSP/GCM run."""
    root = run_dir(run)
    models = input_models(filter_selected=True)
    prep = sum((root / m / "TxtInOut" / PREPARED_MARKER_NAME).is_file()
               for m in models)
    done = sum((root / m / "TxtInOut" / SWAT_DONE_MARKER_NAME).is_file()
               for m in models)
    return prep, done, len(models)


if __name__ == "__main__":
    def show(label, p, note=""):
        state = "ok     " if p.exists() else "MISSING"
        print(f"  {label:<14} {state} {p}{note}")

    print(f"SCENARIO         : {SCENARIO}")
    print(f"LANDUSE_SCENARIO : {LANDUSE_SCENARIO}")
    print("Toolkit (scripts + defaults):")
    show("TOOLKIT_DIR", TOOLKIT_DIR)
    show("DEFAULTS_DIR", DEFAULTS_DIR)
    show("HRU_DEFAULT", HRU_DEFAULT)
    show("HRU_SHAPEFILE", HRU_SHAPEFILE)
    print("Data:")
    show("INPUT_ROOT", INPUT_ROOT)
    show("SCENARIO_ROOT", SCENARIO_ROOT,
         "" if SCENARIO_ROOT.exists() else "   (created by step 1)")
    ok, why = shared_status()
    print(f"  steps 1-4      {'done   ' if ok else 'TO DO  '} {MODELS_ROOT}"
          f"   ({why})")
    print(f"  land-use map   *_lu_{LANDUSE_SCENARIO}_<year>.tif, first of {LANDUSE_YEARS}")
    print(f"  SKIP_EXISTING  {SKIP_EXISTING}")
    if CLIMATE_SCENARIOS:
        show("CLIMATE_ROOT", CLIMATE_ROOT)
        for w in selection_warnings():
            print(f"  WARNING: {w}")
        gcms = list_gcms()
        print(f"  selected SSPs  : {ONLY_SSPS or 'all'}")
        print(f"  selected GCMs  : {ONLY_GCMS or 'all'}")
        print(f"  SSP/GCM runs ({len(gcms)}):  climate files | TxtInOut set up"
              f" | SWAT+ done")
        for g in gcms:
            d = climate_dir(g)
            n = len({p for pat in CLIMATE_PATTERNS for p in d.glob(pat)
                     if p.is_file()}) if d.is_dir() else 0
            prep, done, tot = run_status(g)
            print(f"      {g:<30} {n:>5} | {prep}/{tot} | {done}/{tot}"
                  f"   -> {run_dir(g)}")
    print("SWAT+:")
    show("EXE_NAME", DEFAULTS_DIR / EXE_NAME, "   (run by step 6)")
    for e in OTHER_EXES:
        show("other exe", DEFAULTS_DIR / e)
    _sim_p = SIM_PERIODS.get(SCENARIO, _default_period)
    print(f"  simulation     day {DAY_START} {YEAR_START} -> "
          f"day {DAY_END} {YEAR_END}"
          + ("" if STEP is None else f", step {STEP}")
          + ("   (None = keep time.sim)" if None in _sim_p else ""))
    print(f"ONLY_MODELS      : {ONLY_MODELS or 'all models'}")
    print(f"MATCHED FOLDERS  : {input_models(filter_selected=True)}")
