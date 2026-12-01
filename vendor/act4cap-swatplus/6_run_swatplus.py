"""
Run the SWAT+ executable in the TxtInOut folder of ACT4CAP models,
one by one (sequential) or several at the same time (parallel).

Settings below can also be overridden on the command line, e.g.:
    python 6_run_swatplus.py                         # use settings below
    python 6_run_swatplus.py --list                  # list models, run nothing
    python 6_run_swatplus.py --mode parallel --workers 3
    python 6_run_swatplus.py --mode sequential --models CAPRI GLOBIOM
    python 6_run_swatplus.py --show          # see the SWAT+ window(s)
    python 6_run_swatplus.py --hide          # run hidden, output to log

With SHOW_WINDOW = False (or --hide), each model's console output is written
to <model>/TxtInOut/swatplus_run.log.
With SHOW_WINDOW = True (or --show), each model runs in its own console
window so you can watch it; then only the exit code is checked.
A run counts as successful when the exe exits with code 0 and the log
contains "Execution successfully completed" (SWAT+'s final message).
"""
import argparse
import os
import shutil
import stat
import subprocess
import sys
import threading
import time
from concurrent.futures import ThreadPoolExecutor, as_completed
from datetime import datetime
from pathlib import Path

import config   # shared project paths (config.py in the same folder)

# ============================================================================
# SETTINGS - EDIT THESE
# ============================================================================
# where the TxtInOuts are (baseline folder, or <ssp>\<gcm> for climate runs)
MODELS_ROOT = config.run_root()
TXTINOUT = "TxtInOut"
EXE_NAME = config.EXE_NAME           # change the executable in config.py

# "sequential" = one model after the other
# "parallel"   = several models at the same time
MODE = "sequential"

# Max. number of models running at the same time in parallel mode.
# None = all selected models at once (capped at the number of CPU cores).
MAX_WORKERS = int(os.environ["ACT4CAP_CORES"]) if os.environ.get("ACT4CAP_CORES", "").isdigit() else None

# Which models to run: set ONLY_MODELS in config.py (empty = all models).
# Can still be overridden on the command line with --models CAPRI GLOBIOM.
ONLY_MODELS = config.ONLY_MODELS

# Skip models that already ran successfully (set SKIP_EXISTING in config.py;
# they run again automatically after step 5 set their TxtInOut up again)
SKIP_EXISTING = config.SKIP_EXISTING

# True  = every model opens its own console window showing the SWAT+ screen
#         live (like double-clicking the exe). Output is NOT written to the
#         log file; success is judged by the exit code only.
# False = runs hidden; output goes to <model>/TxtInOut/swatplus_run.log
SHOW_WINDOW = (os.name == "nt") and (os.environ.get("ACT4CAP_PIPELINE") != "1")

LOG_NAME = "swatplus_run.log"
SUCCESS_TEXT = "Execution successfully completed"
# ============================================================================

_print_lock = threading.Lock()
_running = {}                     # model name -> Popen (for Ctrl+C cleanup)


def say(msg):
    with _print_lock:
        print(msg, flush=True)


def find_models(only):
    models = sorted(p for p in MODELS_ROOT.iterdir() if p.is_dir())
    if only:
        models = [m for m in models
                  if any(k.upper() in m.name.upper() for k in only)]
    return models


REQUIRED_OUTPUT_CSVS = ("basin_wb_aa.csv", "basin_ls_aa.csv", "basin_nb_aa.csv")


def mark_done(txt, status, note, runner="", secs=0.0):
    """Write structured 'SWAT+ done' marker on success, remove it on failure."""
    marker = txt / config.SWAT_DONE_MARKER_NAME
    if status == "OK":
        marker.write_text(
            f"status=OK\n"
            f"runner={runner}\n"
            f"finished={datetime.now():%Y-%m-%dT%H:%M:%S}\n"
            f"elapsed_s={secs:.2f}\n"
            f"note={note}\n",
            encoding="utf-8",
        )
    else:
        marker.unlink(missing_ok=True)


def fmt_time(seconds):
    m, s = divmod(int(seconds), 60)
    h, m = divmod(m, 60)
    return f"{h:d}:{m:02d}:{s:02d}"


def already_done(model):
    """True if SWAT+ already ran OK since TxtInOut was last set up AND required CSVs exist."""
    txt = model / TXTINOUT
    done = txt / config.SWAT_DONE_MARKER_NAME
    prep = txt / config.PREPARED_MARKER_NAME
    if not (done.is_file() and config._mtime(done) >= config._mtime(prep)):
        return False
    return all((txt / fn).is_file() and (txt / fn).stat().st_size > 0 for fn in REQUIRED_OUTPUT_CSVS)


def resolve_swat_command(txt):
    """Resolve cross-platform command list + env overrides to run SWAT+ in txt.
    Returns (cmd_list, env_overrides_dict_or_None, runner_label_or_reason).
    """
    exe_candidate = Path(EXE_NAME) if Path(EXE_NAME).is_absolute() else (txt / EXE_NAME)
    if exe_candidate.is_file() and exe_candidate.suffix.lower() == ".py":
        return [sys.executable, str(exe_candidate)], None, f"python:{exe_candidate.name}"

    if os.name == "nt":
        if not exe_candidate.is_file():
            return None, None, f"{EXE_NAME} not found in {TXTINOUT}"
        return [str(exe_candidate)], None, f"win_native:{exe_candidate.name}"

    # POSIX / Linux container:
    # 1. Explicit non-.exe binary in TxtInOut or on PATH
    if not EXE_NAME.lower().endswith(".exe"):
        if exe_candidate.is_file():
            exe_candidate.chmod(exe_candidate.stat().st_mode | stat.S_IXUSR)
            return [str(exe_candidate)], None, f"posix_native:{exe_candidate.name}"
        which_custom = shutil.which(EXE_NAME)
        if which_custom:
            return [which_custom], None, f"posix_path:{Path(which_custom).name}"

    # 2. Native Linux 'swatplus' binary (in TxtInOut, /usr/local/bin/swatplus, or PATH)
    for linux_cand in (txt / "swatplus", Path("/usr/local/bin/swatplus")):
        if linux_cand.is_file():
            if linux_cand.parent == txt:
                linux_cand.chmod(linux_cand.stat().st_mode | stat.S_IXUSR)
            return [str(linux_cand)], None, f"linux_native:{linux_cand}"
    which_swat = shutil.which("swatplus")
    if which_swat:
        return [which_swat], None, f"linux_path:{which_swat}"

    # 3. Windows .exe executed via headless wine64 / wine
    if exe_candidate.is_file() and exe_candidate.suffix.lower() == ".exe":
        wine_bin = shutil.which("wine64") or shutil.which("wine")
        if not wine_bin:
            return (
                None,
                None,
                f"Linux host lacks native 'swatplus' and wine64/wine to run {exe_candidate.name}",
            )
        wine_prefix = os.environ.get("WINEPREFIX") or "/tmp/wineprefix_swatplus"
        Path(wine_prefix).mkdir(parents=True, exist_ok=True)
        env_extra = {
            "WINEDEBUG": os.environ.get("WINEDEBUG", "-all"),
            "WINEDLLOVERRIDES": os.environ.get("WINEDLLOVERRIDES", "mscoree,mshtml="),
            "WINEPREFIX": wine_prefix,
        }
        return [wine_bin, str(exe_candidate)], env_extra, f"{Path(wine_bin).name}:{exe_candidate.name}"

    return None, None, f"{EXE_NAME} (and native 'swatplus') not found in {TXTINOUT}"


def verify_fresh_outputs(txt, run_start):
    """Verify required SWAT+ output CSVs were freshly written during this run."""
    missing = []
    stale = []
    for fn in REQUIRED_OUTPUT_CSVS:
        p = txt / fn
        if not p.is_file() or p.stat().st_size == 0:
            missing.append(fn)
        elif p.stat().st_mtime < (run_start - 2.0):
            stale.append(fn)
    return missing, stale


def run_model(model, show_window=False):
    """Run SWAT+ for one model. Returns (model name, status, seconds, note)."""
    txt = model / TXTINOUT
    if SKIP_EXISTING and already_done(model):
        say(f"[{datetime.now():%H:%M:%S}] DONE   {model.name}  "
            f"(already ran OK - skipped, SKIP_EXISTING = True)")
        return model.name, "DONE", 0, "already ran OK (skipped)"

    cmd, env_extra, runner_info = resolve_swat_command(txt)
    if cmd is None:
        mark_done(txt, "SKIPPED", runner_info)
        say(f"[{datetime.now():%H:%M:%S}] SKIPPED {model.name}  ({runner_info})")
        return model.name, "SKIPPED", 0, runner_info

    # Purge any stale/template output CSVs before launching the SWAT+ binary
    config.purge_stale_swat_outputs(txt)

    proc_env = dict(os.environ)
    if env_extra:
        proc_env.update(env_extra)

    log_path = txt / LOG_NAME
    start = time.time()
    say(f"[{datetime.now():%H:%M:%S}] START  {model.name} [{runner_info}]"
        + ("  (own window)" if show_window else ""))

    # ------------------------------------------------------------------
    # Visible: own console window, SWAT+ screen shown live
    # ------------------------------------------------------------------
    if show_window:
        proc = subprocess.Popen(
            cmd, cwd=str(txt), env=proc_env,
            creationflags=getattr(subprocess, "CREATE_NEW_CONSOLE", 0),
        )
        _running[model.name] = proc
        code = proc.wait()
        _running.pop(model.name, None)
        with open(log_path, "w", encoding="utf-8") as log:
            log.write(f"{model.name}: run in its own window via {runner_info} (output not "
                      f"captured)\nfinished {datetime.now():%Y-%m-%d %H:%M:%S}"
                      f"  exit code {code}\n")
        secs = time.time() - start
        missing_out, stale_out = verify_fresh_outputs(txt, start)
        ok = (code == 0) and not missing_out and not stale_out
        status = "OK" if ok else "FAILED"
        note = f"exit code {code} (window mode, {runner_info})"
        if missing_out:
            note += f", missing outputs: {','.join(missing_out)}"
        if stale_out:
            note += f", stale outputs: {','.join(stale_out)}"
        mark_done(txt, status, note, runner=runner_info, secs=secs)
        say(f"[{datetime.now():%H:%M:%S}] {status:<6} {model.name}  "
            f"({fmt_time(secs)}, {note})")
        return model.name, status, secs, note

    # ------------------------------------------------------------------
    # Hidden: output written to the log file
    # ------------------------------------------------------------------
    with open(log_path, "w", encoding="utf-8", errors="replace") as log:
        log.write(f"{model.name}  started {datetime.now():%Y-%m-%d %H:%M:%S}  runner={runner_info}\n")
        log.flush()
        proc = subprocess.Popen(
            cmd, cwd=str(txt), env=proc_env,
            stdout=log, stderr=subprocess.STDOUT,
            # own process group so Ctrl+C can stop it cleanly on Windows
            creationflags=getattr(subprocess, "CREATE_NEW_PROCESS_GROUP", 0),
        )
        _running[model.name] = proc
        code = proc.wait()
        _running.pop(model.name, None)
        log.write(f"\n{model.name}  finished {datetime.now():%Y-%m-%d %H:%M:%S}"
                  f"  exit code {code}\n")

    secs = time.time() - start
    text = log_path.read_text(encoding="utf-8", errors="replace")
    has_success_banner = SUCCESS_TEXT.lower() in text.lower()
    missing_out, stale_out = verify_fresh_outputs(txt, start)
    ok = (code == 0) and has_success_banner and not missing_out and not stale_out
    status = "OK" if ok else "FAILED"
    note = f"exit code {code} ({runner_info})"
    if code == 0 and not has_success_banner:
        note += f", '{SUCCESS_TEXT}' not in log"
    if missing_out:
        note += f", missing outputs: {','.join(missing_out)}"
    if stale_out:
        note += f", stale outputs: {','.join(stale_out)}"
    mark_done(txt, status, note, runner=runner_info, secs=secs)
    say(f"[{datetime.now():%H:%M:%S}] {status:<6} {model.name}  "
        f"({fmt_time(secs)}, {note})")
    return model.name, status, secs, note


def main():
    ap = argparse.ArgumentParser(description="Run SWAT+ for ACT4CAP models")
    ap.add_argument("--mode", choices=["sequential", "parallel"], default=MODE)
    ap.add_argument("--workers", type=int, default=MAX_WORKERS,
                    help="max. models at the same time (parallel mode)")
    ap.add_argument("--models", nargs="*", default=ONLY_MODELS,
                    help="part of model folder names to run (default: all)")
    ap.add_argument("--list", action="store_true",
                    help="only list the models that would run")
    vis = ap.add_mutually_exclusive_group()
    vis.add_argument("--show", dest="show", action="store_true",
                     default=SHOW_WINDOW,
                     help="open a console window per model (live SWAT+ screen)")
    vis.add_argument("--hide", dest="show", action="store_false",
                     help="run hidden, output to log file")
    args = ap.parse_args()

    if not MODELS_ROOT.is_dir():
        raise SystemExit(f"Not found: {MODELS_ROOT}")
    models = find_models(args.models)
    if not models:
        raise SystemExit("No model folders found / matched")

    workers = 1
    if args.mode == "parallel":
        workers = args.workers or min(len(models), os.cpu_count() or 1)
        workers = max(1, min(workers, len(models)))

    print(f"Models root: {MODELS_ROOT}")
    print(f"Executable : {EXE_NAME}")
    print(f"Mode       : {args.mode}"
          + (f" ({workers} at a time)" if args.mode == "parallel" else ""))
    print(f"Display    : " + ("own window per model (live)" if args.show
                              else f"hidden, output in {LOG_NAME}"))
    print(f"Models ({len(models)}):")
    for m in models:
        has_exe = (m / TXTINOUT / EXE_NAME).is_file()
        note = ("   <- already ran OK, will skip"
                if SKIP_EXISTING and already_done(m)
                else "" if has_exe else "   <- no exe, will skip")
        print(f"    {m.name}{note}")
    if args.list:
        return
    print()

    results = []
    t0 = time.time()
    try:
        if workers == 1:
            for m in models:
                results.append(run_model(m, args.show))
        else:
            with ThreadPoolExecutor(max_workers=workers) as pool:
                futures = [pool.submit(run_model, m, args.show)
                           for m in models]
                for f in as_completed(futures):
                    results.append(f.result())
    except KeyboardInterrupt:
        say("\nInterrupted - stopping running models ...")
        for name, proc in list(_running.items()):
            proc.kill()
            say(f"    killed {name}")
        sys.exit(1)

    # ------------------------------------------------------------------
    print("\n" + "=" * 70)
    print(f"SUMMARY  (total {fmt_time(time.time() - t0)})")
    print("=" * 70)
    order = {m.name: i for i, m in enumerate(models)}
    for name, status, secs, note in sorted(results, key=lambda r: order[r[0]]):
        print(f"  {status:<8} {name:<45} {fmt_time(secs)}  {note}")
    n_ok = sum(r[1] == "OK" for r in results)
    n_done = sum(r[1] == "DONE" for r in results)
    print(f"\n{n_ok} of {len(results)} model(s) completed successfully"
          + (f", {n_done} already done before" if n_done else "") + ". "
          f"Logs: <model>/{TXTINOUT}/{LOG_NAME}")
    bad = [r for r in results if r[1] not in ("OK", "DONE")]
    if bad or not results:
        bad_desc = ", ".join(f"{r[0]}:{r[1]} ({r[3]})" for r in bad) or "0 models"
        raise SystemExit(
            f"6_run_swatplus.py failed: {len(bad)} of {len(results)} model(s) did not succeed [{bad_desc}]."
        )


if __name__ == "__main__":
    main()
