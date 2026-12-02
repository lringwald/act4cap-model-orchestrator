r"""
Prepare the TxtInOut folder of each ACT4CAP model for a SWAT+ run.

Source models (built by steps 1-4): config.MODELS_ROOT
Target (where SWAT+ runs)         : config.run_root()
    baseline : both are climate_baseline_landuse_baseline\
    climate  : source = climate_scenarios_landuse_baseline\_shared_models\
               target = climate_scenarios_landuse_baseline\<ssp>\<gcm>\

For every model (or only those in ONLY_MODELS):
  0. Climate scenarios only: copy <source model>/TxtInOut
     -> <target>/<model>/TxtInOut
  1. Climate scenarios only: copy the GCM weather files
     (config.CLIMATE_DIR, filtered by config.CLIMATE_PATTERNS) -> TxtInOut.
     Done before the management files, so those always win on a name clash.
  2. Copy all files from <source model>/management_tables -> TxtInOut
     (lum.dtl, management.sch, hru-data.hru, landuse.lum, plant.ini, ...)
  3. Copy the SWAT+ executables from <source model>/scenario_files -> TxtInOut
  4. Update the simulation period in TxtInOut/time.sim
     (SIM_PERIODS in config.py; layout is kept)

Existing files in TxtInOut with the same name are overwritten.

SKIP_EXISTING (config.py): a model whose TxtInOut was already set up (marker
_act4cap_prepared.txt) is skipped, unless the shared models, the weather
files, the management tables or the simulation period changed since.
"""
import re
import shutil
from pathlib import Path

import config   # shared project paths (config.py in the same folder)

# ============================================================================
# SETTINGS - EDIT THESE (most come from config.py)
# ============================================================================
SOURCE_ROOT = config.MODELS_ROOT      # models built by steps 1-4
TARGET_ROOT = config.run_root()       # where TxtInOut is set up for SWAT+
ONLY_MODELS = config.ONLY_MODELS
SKIP_EXISTING = config.SKIP_EXISTING  # skip models already set up

MGT_SUBFOLDER = "management_tables"
SCEN_SUBFOLDER = "scenario_files"
TXTINOUT = "TxtInOut"

EXE_FILES = config.EXE_FILES

# climate scenarios: weather files of the current GCM (None = baseline)
CLIMATE_DIR = config.CLIMATE_DIR
CLIMATE_PATTERNS = config.CLIMATE_PATTERNS

DAY_START = config.DAY_START
YEAR_START = config.YEAR_START
DAY_END = config.DAY_END
YEAR_END = config.YEAR_END
STEP = config.STEP
# ============================================================================

NEW_VALUES = {
    "day_start": DAY_START,
    "yrc_start": YEAR_START,
    "day_end": DAY_END,
    "yrc_end": YEAR_END,
    "step": STEP,
}


def copy_files(sources, dest):
    """Copy a list of files into dest; return names copied."""
    copied = []
    for src in sources:
        shutil.copy2(src, dest / src.name)
        copied.append(src.name)
    return copied


def find_climate_files():
    """Weather files of the current GCM ([] for the climate baseline)."""
    if CLIMATE_DIR is None:
        return []
    if not CLIMATE_DIR.is_dir():
        raise SystemExit(f"Climate folder not found: {CLIMATE_DIR}")
    files = {p for pat in CLIMATE_PATTERNS for p in CLIMATE_DIR.glob(pat)
             if p.is_file()}
    if not files:
        raise SystemExit(f"No files matching {CLIMATE_PATTERNS} in "
                         f"{CLIMATE_DIR}")
    return sorted(files)


def update_time_sim(path):
    """Replace the values in time.sim, keeping the column positions.
    Returns a description of the change."""
    with open(path, newline="") as f:
        lines = f.readlines()

    hdr_idx = next((i for i, l in enumerate(lines)
                    if l.split()[:1] == ["day_start"]), None)
    if hdr_idx is None or hdr_idx + 1 >= len(lines):
        raise ValueError(
            "could not find the 'day_start ...' header in time.sim")
    header = lines[hdr_idx].split()
    val_line = lines[hdr_idx + 1]
    toks = list(re.finditer(r"\S+", val_line))
    if len(toks) < len(header):
        raise ValueError("time.sim value line has fewer values than headers")

    old = {h: toks[i].group() for i, h in enumerate(header)}

    # rebuild the line: each value starts where the old one started
    eol = val_line[len(val_line.rstrip("\r\n")):]
    new_line = ""
    for i, h in enumerate(header):
        value = NEW_VALUES.get(h)
        text = str(value) if value is not None else toks[i].group()
        start = toks[i].start()
        if len(new_line) < start:
            new_line = new_line.ljust(start)
        elif new_line:
            new_line += " "            # keep at least one space
        new_line += text
    new_line += val_line[toks[-1].end():].rstrip("\r\n") + eol

    lines[hdr_idx + 1] = new_line
    with open(path, "w", newline="") as f:
        f.writelines(lines)

    new = {h: re.findall(r"\S+", new_line)[i] for i, h in enumerate(header)}
    changes = [f"{h} {old[h]}->{new[h]}" for h in header if old[h] != new[h]]
    period = (f"day {new.get('day_start')} {new.get('yrc_start')} -> "
              f"day {new.get('day_end')} {new.get('yrc_end')}")
    return (", ".join(changes) if changes else "no change") + f" [{period}]"


def process_model(src_model, climate_files):
    mgt_dir = src_model / MGT_SUBFOLDER
    scen_dir = src_model / SCEN_SUBFOLDER
    src_txt = src_model / TXTINOUT
    txt_dir = TARGET_ROOT / src_model.name / TXTINOUT

    if not src_txt.is_dir():
        raise FileNotFoundError(f"no {TXTINOUT} folder in {src_model} "
                                "(run 2_update_hru_landuse.py first)")
    if not mgt_dir.is_dir():
        raise FileNotFoundError(f"no {MGT_SUBFOLDER} folder "
                                "(run 4_prepare_mgt_files.py first)")
    mgt_files = sorted(p for p in mgt_dir.iterdir() if p.is_file())
    if not mgt_files:
        raise FileNotFoundError(f"{MGT_SUBFOLDER} is empty")

    # already set up and nothing changed since? -> skip
    marker = txt_dir / config.PREPARED_MARKER_NAME
    signature = prepared_signature(climate_files)
    if SKIP_EXISTING and marker.is_file():
        newest_source = max([config._mtime(config.SHARED_MARKER)]
                            + [config._mtime(p) for p in climate_files]
                            + [config._mtime(p) for p in mgt_files])
        if (marker.read_text(encoding="utf-8", errors="replace") == signature
                and config._mtime(marker) >= newest_source):
            print("    already set up - skipped (SKIP_EXISTING = True)")
            return "already set up (skipped)", [], True
        print("    set up before, but inputs changed - setting up again")

    # 0. template TxtInOut from the shared model (climate scenarios only)
    if txt_dir.resolve() != src_txt.resolve():
        shutil.copytree(src_txt, txt_dir, dirs_exist_ok=True)
        print(f"    {TXTINOUT} copied from {SOURCE_ROOT.name}")

    # 1. climate (GCM) files
    if climate_files:
        copy_files(climate_files, txt_dir)
        print(f"    {len(climate_files)} climate file(s) "
              f"{config.GCM} -> {TXTINOUT}")

    # 2. management tables
    copied = copy_files(mgt_files, txt_dir)
    print(f"    {len(copied)} file(s) {MGT_SUBFOLDER} -> {TXTINOUT}: "
          f"{', '.join(copied)}")

    # 3. executables
    exes = [scen_dir / n for n in EXE_FILES]
    missing = [p.name for p in exes if not p.is_file()]
    copied = copy_files([p for p in exes if p.is_file()], txt_dir)
    print(f"    {len(copied)} executable(s) {SCEN_SUBFOLDER} -> {TXTINOUT}")
    if missing:
        print(
            f"    WARNING: not found in {SCEN_SUBFOLDER}: {', '.join(missing)}")

    # 4. time.sim
    time_sim = txt_dir / "time.sim"
    if not time_sim.is_file():
        raise FileNotFoundError(f"no time.sim in {TXTINOUT}")
    change = update_time_sim(time_sim)
    print(f"    time.sim: {change}")

    marker.write_text(signature, encoding="utf-8")
    # a new set-up means SWAT+ has to run again: purge any pre-existing outputs and done marker
    purged = config.purge_stale_swat_outputs(txt_dir)
    if purged:
        print(f"    purged {purged} pre-existing output/marker file(s) from {TXTINOUT}")
    return change, missing, False


def prepared_signature(climate_files):
    return (f"scenario={config.SCENARIO}\nrun={config.GCM}\n"
            f"landuse_scenario={config.LANDUSE_SCENARIO}\n"
            f"landuse_years={config.LANDUSE_YEARS}\n"
            f"climate_files={','.join(p.name for p in climate_files)}\n"
            f"period={DAY_START} {YEAR_START} {DAY_END} {YEAR_END} {STEP}\n"
            f"exe={','.join(EXE_FILES)}\n")


def main():
    if not SOURCE_ROOT.is_dir():
        raise SystemExit(f"Not found: {SOURCE_ROOT} (run steps 1-4 first)")
    models = sorted(
        p for p in SOURCE_ROOT.iterdir() if p.is_dir()
        and (not ONLY_MODELS
             or any(k.upper() in p.name.upper() for k in ONLY_MODELS)))
    if not models:
        raise SystemExit("No model folders found / matched ONLY_MODELS")

    climate_files = find_climate_files()

    print(f"Scenario    : {config.SCENARIO}"
          + (f"  ({config.GCM})" if config.GCM else ""))
    print(f"Models from : {SOURCE_ROOT}")
    print(f"Set up in   : {TARGET_ROOT}")
    if climate_files:
        print(f"Climate     : {len(climate_files)} file(s) from {CLIMATE_DIR}")
    else:
        print("Climate     : baseline (weather files in TxtInOut unchanged)")
    print(f"Simulation  : day {DAY_START} {YEAR_START} -> "
          f"day {DAY_END} {YEAR_END}  (None = keep time.sim)")

    done, skipped, failed = [], [], []
    for model in models:
        print(f"\n=== {model.name} ===")
        try:
            change, missing, was_skipped = process_model(model, climate_files)
            (skipped if was_skipped else done).append(
                (model.name, change, missing))
        except Exception as e:
            print(f"    !! SKIPPED: {e}")
            failed.append((model.name, str(e)))

    print("\n" + "=" * 70)
    print("SUMMARY")
    print("=" * 70)
    if skipped:
        print(f"Already set up, not redone ({len(skipped)}):")
        for name, _, _ in skipped:
            print(f"    {name}")
    print(f"Prepared ({len(done)}):")
    for name, change, missing in done:
        extra = f"  (missing exe: {', '.join(missing)})" if missing else ""
        print(f"    {name:<45} time.sim: {change}{extra}")
    print(f"Skipped ({len(failed)}):")
    for name, why in failed:
        print(f"    {name:<45} {why}")
    if failed or (len(done) == 0 and len(skipped) == 0):
        raise SystemExit(
            f"5_prepapre_txtinout.py failed: prepared={len(done)}, "
            f"already_setup={len(skipped)}, failed={len(failed)}."
        )


if __name__ == "__main__":
    main()
