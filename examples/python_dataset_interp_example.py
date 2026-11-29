#!/usr/bin/env python3
"""Example: multi-file WpsimDataset, 3D/4D assembly, and temporal interpolation in Python."""

from __future__ import annotations

import tempfile
from pathlib import Path

import wpsim_io as wps


def main() -> None:
    proj = wps.Projection(
        iproj=wps.IPROJ_LATLON,
        startlat=40.0,
        startlon=110.0,
        deltalat=-1.0,
        deltalon=1.0,
    )

    with tempfile.TemporaryDirectory() as tmp:
        # 1. Write two endpoint times (00Z and 06Z) via hdate-routed WpsimDataset
        with wps.WpsimDataset(dir=tmp, prefix="FILE:", date_len=13, mode="w") as dw:
            for t_idx, dt in enumerate(["2026-11-03_00", "2026-11-03_06"]):
                tt2m = [[280.0 + t_idx * 6.0, 281.0 + t_idx * 6.0]]  # (ny=1, nx=2)
                tt3d = [
                    [[275.0 + t_idx * 6.0, 276.0 + t_idx * 6.0]],
                    [[255.0 + t_idx * 6.0, 256.0 + t_idx * 6.0]],
                ]  # (nz=2, ny=1, nx=2)
                dw.write_2d(proj, "TT", dt, tt2m)
                dw.write_3d(proj, "TT", dt, tt3d, levels=[85000.0, 50000.0])
            print("Routed output files:", [Path(p).name for p in dw.written_files])

        # 2. Interpolate intermediate hourly timestamps (02Z, 03Z, 04Z) in one batch call
        f0 = Path(tmp) / "FILE:2026-11-03_00"
        f6 = Path(tmp) / "FILE:2026-11-03_06"
        wps.interpolate(
            f0,
            f6,
            ["2026-11-03_02", "2026-11-03_03", "2026-11-03_04"],
            out_dir=tmp,
            prefix="FILE:",
        )

        # 3. Open all 5 files, build lazy offset index, and read 2D-series / 3D / 4D arrays
        all_dates = ["2026-11-03_00", "2026-11-03_02", "2026-11-03_03", "2026-11-03_04", "2026-11-03_06"]
        with wps.WpsimDataset(dir=tmp, dates=all_dates, prefix="FILE:", mode="r") as dr:
            entries = dr.index()
            print(f"Indexed {len(entries)} records across {len(all_dates)} files")

            tt_sfc, hdates, _ = dr.read_field2d_series("TT", xlvl=wps.XLVL_SURFACE)
            tt_03z, levels, _ = dr.read_field3d("TT", hdate="2026-11-03_03")
            tt_4d, levels4, hdates4, _ = dr.read_field4d("TT")

            val_03z_850 = float(tt_03z[0, 0, 0] if wps.HAS_NUMPY else tt_03z[0][0][0])
            val_04z_500 = float(tt_4d[3, 1, 0, 1] if wps.HAS_NUMPY else tt_4d[3][1][0][1])
            print(f"2-m TT series timesteps: {len(hdates)} (numpy={wps.HAS_NUMPY})")
            print(f"03Z 3-D TT levels (Pa): {levels}, 850 hPa val={val_03z_850:.2f} K")
            print(f"4-D TT (nt={len(hdates4)}, nz={len(levels4)}), 04Z 500 hPa val={val_04z_500:.2f} K")


if __name__ == "__main__":
    main()
