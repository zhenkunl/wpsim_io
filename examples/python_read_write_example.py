#!/usr/bin/env python3
"""Example: reading and writing a single WPS Intermediate Format v5 file in Python."""

from __future__ import annotations

import os
import sys
import tempfile
from pathlib import Path

import wpsim_io as wps


def main() -> None:
    repo_root = Path(__file__).resolve().parent.parent
    sample_file = Path(
        sys.argv[1] if len(sys.argv) > 1 else os.environ.get("WPSIM_SAMPLE_FILE", repo_root / "data" / "FILE:2013-08-11_00")
    )

    # 1. Stream records from an existing WPS intermediate file
    with wps.WpsimFile(sample_file, mode="r") as f:
        print(f"Streaming first 3 records from {sample_file.name}:")
        for idx, rec in enumerate(f):
            val00 = float(rec.slab[0, 0] if wps.HAS_NUMPY else rec.slab[0][0])
            print(f"  [{idx}] {rec.field:8s} xlvl={rec.xlvl:9.1f} dims=({rec.ny},{rec.nx}) slab[0,0]={val00:.3f}")
            if idx == 2:
                break

    # 2. Write 2-D, 3-D, and soil fields, then read them back
    with tempfile.TemporaryDirectory() as tmp:
        out_path = Path(tmp) / "FILE:2026-11-03_18"
        proj = wps.Projection(
            iproj=wps.IPROJ_LATLON,
            startlat=90.0,
            startlon=0.0,
            deltalat=-1.0,
            deltalon=1.0,
        )
        slab2d = [[280.0, 281.0, 282.0], [283.0, 284.0, 285.0]]  # shape: (ny=2, nx=3)
        slab3d = [
            [[100.0, 101.0, 102.0], [103.0, 104.0, 105.0]],
            [[1500.0, 1501.0, 1502.0], [1503.0, 1504.0, 1505.0]],
        ]  # shape: (nz=2, ny=2, nx=3)

        with wps.WpsimFile(out_path, mode="w") as fw:
            fw.write_2d(proj, "TT", "2026-11-03_18", slab2d, xfcst=6.0)
            fw.write_3d(proj, "HGT", "2026-11-03_18", slab3d, levels=[100000.0, 85000.0], xfcst=6.0)
            fw.write_soil(proj, "ST", "2026-11-03_18", slab3d, layers=["000010", "010040"], xfcst=6.0)

        with wps.WpsimFile(out_path, mode="r") as fr:
            recs = fr.read_all()
            print(f"Wrote and read back {len(recs)} records: {[r.field for r in recs]}")


if __name__ == "__main__":
    main()
