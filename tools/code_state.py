#!/usr/bin/env python3
"""Code state of the orchestrator repository: one sha256 over every file (path and git blob sha1).

Written at image build time, right after `COPY . /app` and before anything else writes into /app:
    python3 tools/code_state.py /app > /app/.code_state.json
R/run_identity.R computes the same value from a git work tree (git ls-files -co --exclude-standard),
so a run outside the image gets the state of its checkout. Every stage stamp carries this value:
outputs are reused only by a run with the identical state (no stale results).

Left out: .git, the .rules-hub submodule (rulebooks, no pipeline code) and the generated
.code_state.json and .build_id.
"""
import hashlib
import json
import os
import subprocess
import sys

SKIP_DIRS = {".git", ".rules-hub"}
SKIP_FILES = {".code_state.json", ".build_id"}


def blob_sha1(path):
    h = hashlib.sha1()
    h.update(b"blob %d\0" % os.path.getsize(path))
    with open(path, "rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def main(root):
    files = []
    for d, dirs, names in os.walk(root):
        rel_d = os.path.relpath(d, root)
        dirs[:] = sorted(x for x in dirs if not (rel_d == "." and x in SKIP_DIRS))
        for n in names:
            rel = os.path.normpath(os.path.join(rel_d, n)).replace(os.sep, "/")
            if rel in SKIP_FILES or os.path.islink(os.path.join(d, n)):
                continue
            files.append(rel)
    if not files:
        sys.exit("code_state.py: no files under %s" % root)
    lines = "".join("%s\t%s\n" % (p, blob_sha1(os.path.join(root, p))) for p in sorted(files, key=lambda s: s.encode()))
    commit = None
    if os.path.isdir(os.path.join(root, ".git")):
        try:
            commit = subprocess.check_output(["git", "-C", root, "rev-parse", "HEAD"], text=True).strip()
        except Exception:
            commit = None
    json.dump({"state": hashlib.sha256(lines.encode()).hexdigest(), "n_files": len(files), "commit": commit,
               "source": "image build", "algorithm": "sha256 of sorted 'path<TAB>git-blob-sha1' lines"},
              sys.stdout, indent=2)
    sys.stdout.write("\n")


if __name__ == "__main__":
    main(sys.argv[1] if len(sys.argv) > 1 else ".")
