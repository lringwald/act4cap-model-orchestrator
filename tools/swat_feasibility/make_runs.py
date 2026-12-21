"""Build the reference run folder for the HRU re-weighting feasibility test (2026-12-19).

Copies every non-weather file of the template TxtInOut, points the five weather paths in file.cio at the
template folder (station files are not copied: 11.4 GB), sets time.sim to 1985-<end year> and print.prt nyskip to 0,
and copies the SWAT+ executable. The template folder is not modified.

usage: python make_runs.py <template TxtInOut> <run folder> <exe> <end year>
"""
import re, shutil, sys
from pathlib import Path

SRC, RUN, EXE, END = Path(sys.argv[1]), Path(sys.argv[2]), Path(sys.argv[3]), int(sys.argv[4])
assert 1985 <= END <= 2019, f"end year {END} outside the template weather 1985-2019"
WEATHER = {".pcp", ".tmp", ".slr", ".hmd", ".wnd"}
REL = "..\\" + SRC.name + "\\"  # list-directed Fortran read: no '/' allowed, so backslashes

if RUN.exists():
    sys.exit(f"{RUN} exists; refusing to overwrite")
RUN.mkdir()
n = 0
for f in SRC.iterdir():
    if f.is_file() and f.suffix.lower() not in WEATHER:
        shutil.copy2(f, RUN / f.name)
        n += 1
shutil.copy2(EXE, RUN / EXE.name)

cio = (RUN / "file.cio").read_text().splitlines()
done = 0
for k, ln in enumerate(cio):
    if re.match(r"^(pcp|tmp|slr|hmd|wnd)_path\s", ln):
        cio[k] = f"{ln.split()[0]:<18}{REL}"
        done += 1
assert done == 5, f"expected 5 weather path lines, found {done}"
(RUN / "file.cio").write_text("\n".join(cio) + "\n")

ts = (RUN / "time.sim").read_text().splitlines()
assert ts[2].split() == ["1", "1985", "365", "2019", "0"], ts[2]
ts[2] = f"1      1985         365      {END}         0"
(RUN / "time.sim").write_text("\n".join(ts) + "\n")

pp = (RUN / "print.prt").read_text().splitlines()
assert pp[2].split()[0] == "2", pp[2]
pp[2] = "0" + pp[2][1:]
(RUN / "print.prt").write_text("\n".join(pp) + "\n")
print(f"copied {n} files + exe to {RUN}; weather path {REL}; time.sim 1985-{END}; nyskip 0")
