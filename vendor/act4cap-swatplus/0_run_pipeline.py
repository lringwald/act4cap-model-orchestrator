"""
Run the ACT4CAP -> SWAT+ workflow scripts one after another.

The scenario (climate baseline or climate scenarios) is chosen in config.py
(SCENARIO) or on the command line with --scenario.

  * climate_baseline_landuse_baseline : steps run once
  * climate_scenarios_landuse_baseline: steps 1-4 run ONCE into
    climate_scenarios_landuse_baseline/_shared_models; steps 5-6 then run
    once per SSP/GCM folder CLIMATE_ROOT/<ssp>/<gcm>, set up in
    climate_scenarios_landuse_baseline/<ssp>/<gcm>/<model>/TxtInOut

With SKIP_EXISTING = True (config.py) work that is already done is not
redone: steps 1-4 are skipped when the shared models are up to date, step 5
skips models already set up for that SSP/GCM, step 6 skips models that
already ran OK. Check what is done with:  python 0_run_pipeline.py --list

Each step is started as its own Python process (exactly as if you ran it
yourself), so the six scripts stay unchanged and can still be run alone.
Put this file in the same folder as the six scripts.

Usage:
    python 0_run_pipeline.py                        # steps switched on below
    python 0_run_pipeline.py --list                 # show plan, run nothing
    python 0_run_pipeline.py --scenario climate     # climate scenarios
    python 0_run_pipeline.py --scenario baseline    # climate baseline
    python 0_run_pipeline.py --ssps ssp1rcp26 --gcms gfdl-esm4 mpi-esm1-2-hr
                                     # these SSP/GCMs instead of ONLY_SSPS /
                                     # ONLY_GCMS in config.py
    python 0_run_pipeline.py --force                # redo, even if done
    python 0_run_pipeline.py --from 3               # step 3 to the end
    python 0_run_pipeline.py --from 2 --to 5        # steps 2..5
    python 0_run_pipeline.py --only 4 5             # only steps 4 and 5

Everything printed by the steps is also saved to pipeline_log_<date>.txt.
"""
import argparse
import os
import subprocess
import sys
import time
from datetime import datetime
from pathlib import Path

# ============================================================================
# SETTINGS - EDIT THESE
# ============================================================================
SCRIPT_DIR = Path(__file__).resolve().parent     # folder with the 6 scripts

# (step number, script file, run it?, extra command-line arguments)
STEPS = [
    (1, "1_merged_script.py",        True, []),  # land use + fertilizer rasters
    (2, "2_update_hru_landuse.py",   True, []),  # hru-data + copy default files
    # 6 fertilizer years + EPSG:4326
    (3, "3_align_fertilizer.py",     True, []),
    (4, "4_prepare_mgt_files.py",    True, []),  # management tables
    (5, "5_prepapre_txtinout.py",    True, []),  # TxtInOut + climate + time.sim
    (6, "6_run_swatplus.py",         True, ["--hide"]),  # run SWAT+ executable
]

# Climate scenarios: these steps run once per SSP/GCM; all other steps run
# once into _shared_models (land use / fertilizer / management are the same)
PER_RUN_STEPS = {5, 6}

STOP_ON_ERROR = True      # stop the remaining steps of a GCM if a step fails
NEXT_GCM_ON_ERROR = True  # ...but still go on with the next GCM
SAVE_LOG = True           # save all output to pipeline_log_<date>.txt
# ============================================================================

SHORT_NAMES = {
    "base": "climate_baseline_landuse_baseline",
    "baseline": "climate_baseline_landuse_baseline",
    "climate": "climate_scenarios_landuse_baseline",
}


def fmt_time(seconds):
    m, s = divmod(int(seconds), 60)
    h, m = divmod(m, 60)
    return f"{h:d}:{m:02d}:{s:02d}"


class Tee:
    """Print to screen and (optionally) to the log file."""

    def __init__(self, log_path):
        self.log = open(log_path, "a", encoding="utf-8") if log_path else None

    def write(self, text):
        sys.stdout.write(text)
        sys.stdout.flush()
        if self.log:
            self.log.write(text)
            self.log.flush()

    def close(self):
        if self.log:
            self.log.close()


def run_step(num, script, extra_args, out, env_extra, label):
    path = SCRIPT_DIR / script
    banner = "#" * 78
    out.write(f"\n{banner}\n# {label}STEP {num}: {script}  "
              f"(started {datetime.now():%H:%M:%S})\n{banner}\n")
    if not path.is_file():
        out.write(f"!! script not found: {path}\n")
        return 1, 0.0

    env = dict(os.environ, PYTHONUNBUFFERED="1", PYTHONIOENCODING="utf-8",
               **env_extra)
    start = time.time()
    proc = subprocess.Popen(
        [sys.executable, str(path)] + list(extra_args),
        cwd=str(SCRIPT_DIR), env=env,
        stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
    )
    try:
        for raw in proc.stdout:                      # live output
            out.write(raw.decode("utf-8", errors="replace"))
        code = proc.wait()
    except KeyboardInterrupt:
        proc.kill()
        raise
    secs = time.time() - start
    out.write(f"\n# {label}STEP {num} finished with exit code {code} "
              f"in {fmt_time(secs)}\n")
    return code, secs


def main():
    ap = argparse.ArgumentParser(description="Run the SWAT+ workflow steps")
    ap.add_argument("--scenario",
                    help="baseline | climate (or macro scenario / folder name); "
                         "default: SCENARIO in config.py")
    ap.add_argument("--landuse-scenario", dest="landuse_scenario",
                    help="macro policy scenario suffix in *_lu_<scen>_<year>.tif "
                         "(e.g. base, mitigation, diet, biodiversity)")
    ap.add_argument("--models", nargs="+",
                    help="only process these macro models (e.g. CAPRI GLOBIOM)")
    ap.add_argument("--years", nargs="+",
                    help="land-use map year preference (e.g. 2030 2020)")
    ap.add_argument("--ssps", nargs="+",
                    help="climate scenarios: only these SSP-RCPs "
                         "(default: ONLY_SSPS in config.py)")
    ap.add_argument("--gcms", nargs="+",
                    help="climate scenarios: only these GCMs "
                         "(default: ONLY_GCMS in config.py)")
    ap.add_argument("--from", dest="first", type=int, help="first step")
    ap.add_argument("--to", dest="last", type=int, help="last step")
    ap.add_argument("--only", nargs="+", type=int, help="run only these steps")
    ap.add_argument("--force", action="store_true",
                    help="redo everything, ignore SKIP_EXISTING")
    ap.add_argument("--list", action="store_true", help="list plan and exit")
    args = ap.parse_args()

    # settings must be known before config is imported; the child scripts
    # get them through the same environment variables
    if args.landuse_scenario:
        os.environ["ACT4CAP_LANDUSE_SCENARIO"] = args.landuse_scenario
    if args.scenario:
        if not args.landuse_scenario and args.scenario.lower() not in SHORT_NAMES and "climate" not in args.scenario.lower():
            os.environ["ACT4CAP_LANDUSE_SCENARIO"] = args.scenario.lower()
        os.environ["ACT4CAP_SCENARIO"] = SHORT_NAMES.get(args.scenario.lower(),
                                                         args.scenario)
    if args.models:
        os.environ["ACT4CAP_MODELS"] = "|".join(args.models)
    if args.years:
        os.environ["ACT4CAP_LANDUSE_YEARS"] = ",".join(map(str, args.years))
    if args.ssps:
        os.environ["ACT4CAP_SSPS"] = "|".join(args.ssps)
    if args.gcms:
        os.environ["ACT4CAP_GCMS"] = "|".join(args.gcms)
    if args.force:
        os.environ["ACT4CAP_FORCE"] = "1"
    os.environ["ACT4CAP_PIPELINE"] = "1"
    sys.path.insert(0, str(SCRIPT_DIR))
    import config

    # choose the steps: command line wins over ACT4CAP_SWAT_STEPS / STEPS
    env_steps = os.environ.get("ACT4CAP_SWAT_STEPS", "")
    if args.only:
        selected = [s for s in STEPS if s[0] in args.only]
    elif args.first or args.last:
        lo, hi = args.first or 1, args.last or max(s[0] for s in STEPS)
        selected = [s for s in STEPS if lo <= s[0] <= hi]
    elif env_steps:
        step_nums = {int(x) for x in env_steps.replace(",", " ").split() if x.isdigit()}
        selected = [s for s in STEPS if s[0] in step_nums]
    else:
        selected = [s for s in STEPS if s[2]]
    shared = [s for s in selected if s[0] not in PER_RUN_STEPS]
    per_run = [s for s in selected if s[0] in PER_RUN_STEPS]

    # what to loop over: one run (baseline) or one run per SSP/GCM
    if config.CLIMATE_SCENARIOS:
        for w in config.selection_warnings():
            print(f"WARNING: {w}")
        runs = config.list_gcms()          # "<ssp>/<gcm>", filtered
        if not runs and per_run:
            raise SystemExit(f"No SSP/GCM folders found/matched in "
                             f"{config.CLIMATE_ROOT} (ONLY_SSPS="
                             f"{config.ONLY_SSPS}, ONLY_GCMS="
                             f"{config.ONLY_GCMS})")
    else:
        runs = [None]

    # steps 1-4 already built and up to date? (not when asked for with --only)
    shared_ok, shared_why = config.shared_status()
    skip_shared = bool(shared) and config.SKIP_EXISTING and shared_ok \
        and not args.only

    print(f"Scenario : {config.SCENARIO}")
    print(f"Folder   : {config.SCENARIO_ROOT}")
    print(f"Steps 1-4: {config.MODELS_ROOT}   "
          f"[{'done' if shared_ok else 'to do'}: {shared_why}]")
    print(f"Land use : *_lu_base_<year>.tif, first of {config.LANDUSE_YEARS}")
    print(f"Skip existing: {config.SKIP_EXISTING}"
          + ("  (--force)" if args.force else ""))
    if config.CLIMATE_SCENARIOS:
        print(f"Climate  : {config.CLIMATE_ROOT}")
        print(f"SSPs     : {config.ONLY_SSPS or 'all'}")
        print(f"GCMs     : {config.ONLY_GCMS or 'all'}")
        print(f"SSP/GCM runs ({len(runs)}):   TxtInOut set up | SWAT+ done")
        for g in runs:
            prep, done, tot = config.run_status(g)
            print(f"    {g:<30} {prep}/{tot} | {done}/{tot}   -> "
                  f"{config.run_dir(g)}")
    print("Pipeline steps:")
    for num, script, on, extra in STEPS:
        mark = "RUN " if (num, script, on, extra) in selected else "skip"
        if mark == "RUN " and skip_shared and num not in PER_RUN_STEPS:
            mark = "done"
        exists = "" if (SCRIPT_DIR / script).is_file() else "   <- NOT FOUND"
        print(f"  [{mark}] {num}  {script} {' '.join(extra)}{exists}")
    if skip_shared:
        print("  (steps 1-4 already built - skipped. Use --force or "
              "SKIP_EXISTING = False to rebuild)")
    if args.list or not selected:
        return

    log_path = None
    if SAVE_LOG:
        log_path = SCRIPT_DIR / \
            f"pipeline_log_{datetime.now():%Y%m%d_%H%M%S}.txt"
    out = Tee(log_path)
    out.write(f"Scenario: {config.SCENARIO}\n")

    # Stages: (label, run, steps, is_shared)
    #   steps 1-4 once (shared models), then steps 5-6 per SSP/GCM
    #   (baseline: once)
    stages = []
    if shared:
        stages.append(("steps 1-4 (shared models)" if config.CLIMATE_SCENARIOS
                       else "steps 1-4", None, shared, True))
    if per_run:
        for g in runs:
            stages.append((g or "steps 5-6", g, per_run, False))

    results = []          # (stage label, num, script, code, secs)
    t0 = time.time()
    stopped = False
    try:
        for stage, gcm, steps, is_shared in stages:
            env_extra = {"ACT4CAP_SCENARIO": config.SCENARIO}
            label = f"[{stage}] "
            if gcm is not None:
                env_extra["ACT4CAP_GCM"] = gcm
            out.write(f"\n{'=' * 78}\n= {stage}\n{'=' * 78}\n")
            if is_shared and skip_shared:
                out.write(f"  already built ({shared_why}) - skipped\n")
                for num, script, _, _ in steps:
                    results.append((stage, num, script, "skip", 0.0))
                continue
            failed = False
            for num, script, _, extra in steps:
                code, secs = run_step(num, script, extra, out, env_extra,
                                      label)
                results.append((stage, num, script, code, secs))
                if code != 0 and STOP_ON_ERROR:
                    out.write(f"\n!! {label}Step {num} failed - remaining "
                              f"steps skipped (STOP_ON_ERROR = True).\n")
                    failed = True
                    break
            if is_shared and not failed and any(s[0] == 4 for s in steps):
                config.write_shared_marker()    # steps 1-4 now up to date
            # a failed shared/baseline stage stops everything
            if failed and (is_shared or gcm is None or not NEXT_GCM_ON_ERROR):
                stopped = True
                break
    except KeyboardInterrupt:
        out.write("\n!! Interrupted by user.\n")

    out.write("\n" + "=" * 78 + "\n")
    out.write(f"PIPELINE SUMMARY  {config.SCENARIO}  "
              f"(total {fmt_time(time.time() - t0)})\n")
    out.write("=" * 78 + "\n")
    for stage, _, steps, _ in stages:
        out.write(f"  {stage}\n")
        done = {r[1]: r for r in results if r[0] == stage}
        for num, script, _, _ in steps:
            if num in done:
                _, _, _, code, secs = done[num]
                status = ("already done" if code == "skip" else
                          "OK" if code == 0 else f"FAILED (exit {code})")
                out.write(f"    {num}  {script:<28} {status:<18} "
                          f"{fmt_time(secs)}\n")
            else:
                out.write(f"    {num}  {script:<28} NOT RUN\n")
    if stopped:
        out.write("\n!! Stopped early because a step failed.\n")
    if log_path:
        out.write(f"\nLog saved to {log_path}\n")
    out.close()

    if any(r[3] not in (0, "skip") for r in results):
        sys.exit(1)


if __name__ == "__main__":
    main()
