#!/usr/bin/env python3
"""Place the large (Git LFS) data files of the vendored gamble-cascade from the shared work drive.

The vendored bundle (vendor/gamble-cascade) holds every data file of its pinned gamble-cascade commit; large
files are Git LFS pointers, which name the sha256 and size of the content. For each pointer under DST, this
looks for the same relative path under SRC (the work drive's gamble-cascade/data) and links it in place of the
pointer only when its size and sha256 equal the pointer's. So the run reads exactly the data of the pinned
commit, never whatever vintage was last copied to the drive.

  mismatch (size or sha256)  -> exit 1, nothing is substituted
  absent on the drive        -> the pointer stays (reading it fails loudly) and the file is listed as absent
  files on the drive that the commit does not have are not linked.

Usage: place_lfs_data.py SRC_DATA_DIR DST_DATA_DIR [REPORT_JSON]
"""
import hashlib
import json
import os
import sys
import time

POINTER_HEAD = b"version https://git-lfs.github.com/spec/v1"


def read_pointer(path):
    if os.path.getsize(path) > 1024:
        return None
    with open(path, "rb") as fh:
        raw = fh.read()
    if not raw.startswith(POINTER_HEAD):
        return None
    fields = dict(line.split(" ", 1) for line in raw.decode("ascii").splitlines() if " " in line)
    oid = fields.get("oid", "")
    if not oid.startswith("sha256:"):
        raise ValueError(f"{path}: LFS pointer without a sha256 oid")
    return oid[len("sha256:"):], int(fields["size"])


def sha256(path, bufsize=8 << 20):
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(bufsize), b""):
            h.update(chunk)
    return h.hexdigest()


def main(src, dst, report_path=None):
    placed, absent, mismatched = [], [], []
    t0 = time.time()
    for root, _, files in os.walk(dst):
        for name in sorted(files):
            p = os.path.join(root, name)
            if os.path.islink(p):
                continue
            ptr = read_pointer(p)
            if ptr is None:
                continue
            oid, size = ptr
            rel = os.path.relpath(p, dst)
            s = os.path.join(src, rel)
            if not os.path.isfile(s):
                absent.append(rel)
                continue
            got_size = os.path.getsize(s)
            got = sha256(s) if got_size == size else None
            if got != oid:
                mismatched.append({"file": rel, "expected_sha256": oid, "expected_size": size,
                                   "found_sha256": got, "found_size": got_size})
                continue
            tmp = p + ".lfs_tmp"
            if os.path.lexists(tmp):
                os.remove(tmp)
            os.symlink(os.path.abspath(s), tmp)
            os.replace(tmp, p)   # the pointer is replaced only once the link exists
            placed.append({"file": rel, "sha256": oid, "size": size})
    report = {"source": os.path.abspath(src), "placed": placed, "absent": absent,
              "mismatched": mismatched, "seconds": round(time.time() - t0, 1)}
    if report_path:
        with open(report_path, "w") as fh:
            json.dump(report, fh, indent=1)
    print(f">>> LFS data: {len(placed)} placed and verified, {len(absent)} absent on the drive "
          f"(left as pointers), {len(mismatched)} mismatched, {report['seconds']} s")
    for rel in absent:
        print(f"    absent: {rel}")
    for m in mismatched:
        print(f"ERROR: {m['file']} on the drive is not the pinned version "
              f"(size {m['found_size']} vs {m['expected_size']}, sha256 {m['found_sha256']} vs {m['expected_sha256']})",
              file=sys.stderr)
    return 1 if mismatched else 0


if __name__ == "__main__":
    if len(sys.argv) not in (3, 4):
        sys.exit(__doc__)
    sys.exit(main(*sys.argv[1:]))
