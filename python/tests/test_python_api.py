"""Unit tests for the wpsim_io Python ctypes bindings."""

from __future__ import annotations

import os
import sys
import tempfile
import unittest
from pathlib import Path

from wpsim_io import (
    CENTER,
    HAS_NUMPY,
    HAS_XARRAY,
    IPROJ_LATLON,
    IPROJ_POLAR_STEREOGRAPHIC,
    XLVL_SURFACE,
    Projection,
    WpsimDataset,
    WpsimFile,
    WpsimInvalidArgError,
    WpsimNotFoundError,
    WpsimStateError,
    interpolate,
    open_xarray,
)
from wpsim_io.xarray_backend import WpsimBackendEntrypoint, _build_dataset_plan

REPO_ROOT = Path(__file__).resolve().parents[2]
SAMPLE_FILE = Path(os.environ.get("WPSIM_SAMPLE_FILE", str(REPO_ROOT / "data" / "FILE:2013-08-11_00")))


def _val2d(slab, j: int, i: int) -> float:
    return float(slab[j, i] if HAS_NUMPY else slab[j][i])


def _val3d(arr, k: int, j: int, i: int) -> float:
    return float(arr[k, j, i] if HAS_NUMPY else arr[k][j][i])


def _val4d(arr, t: int, k: int, j: int, i: int) -> float:
    return float(arr[t, k, j, i] if HAS_NUMPY else arr[t][k][j][i])


class TestWpsimPythonAPI(unittest.TestCase):
    def test_sample_file_streaming_and_random_access(self) -> None:
        self.assertTrue(SAMPLE_FILE.is_file(), f"Sample file missing: {SAMPLE_FILE}")

        with WpsimFile(SAMPLE_FILE, mode="r") as f:
            pos0 = f.tell()
            self.assertEqual(pos0, 1)
            first = f.read_next(read_slab=True)
            self.assertIsNotNone(first)
            assert first is not None
            self.assertEqual(first.field, "PMSL")
            self.assertEqual(first.units, "Pa")
            self.assertEqual(first.hdate, "2013-08-11_00:00:00")
            self.assertEqual((first.nx, first.ny), (360, 181))
            self.assertAlmostEqual(first.xlvl, 201300.0, delta=0.1)
            self.assertAlmostEqual(_val2d(first.slab, 0, 0), 99104.1016, delta=0.05)

            pos1 = f.tell()
            second_meta = f.read_next(read_slab=False)
            self.assertIsNotNone(second_meta)
            assert second_meta is not None
            self.assertIsNone(second_meta.slab)
            self.assertEqual(second_meta.field, "TT")

            reread = f.read_at(pos1, read_slab=True)
            self.assertEqual(reread.field, "TT")
            self.assertAlmostEqual(_val2d(reread.slab, 0, 0), 268.28, delta=0.05)

            all_recs = f.read_all(read_slab=False)
            self.assertEqual(len(all_recs), 162)
            self.assertEqual(len(f), 162)
            self.assertEqual(f[0].field, "PMSL")

    def test_single_file_write_2d_3d_soil_and_polar_proj(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "FILE:2026-11-03_18"
            proj = Projection(
                iproj=IPROJ_POLAR_STEREOGRAPHIC,
                startlat=60.0,
                startlon=-100.0,
                dx=15.0,
                dy=16.0,
                xlonc=-95.0,
                truelat1=60.0,
                is_wind_grid_rel=True,
                startloc=CENTER,
            )
            # Shape (ny=2, nx=3)
            s2 = [[1.0, 2.0, 3.0], [4.0, 5.0, 6.0]]
            # Shape (nz=2, ny=2, nx=3)
            s3 = [
                [[10.0, 11.0, 12.0], [13.0, 14.0, 15.0]],
                [[20.0, 21.0, 22.0], [23.0, 24.0, 25.0]],
            ]

            with WpsimFile(path, mode="w") as fw:
                fw.write_2d(proj, "TT", "2026-11-03_18", s2, units="K", xfcst=6.0)
                fw.write_3d(proj, "HGT", "2026-11-03_18", s3, levels=[85000.0, 50000.0], xfcst=6.0)

            with WpsimFile(path, mode="a") as fa:
                fa.write_soil(proj, "ST", "2026-11-03_18", s3, layers=["000010", "010040"], xfcst=6.0)

            with WpsimFile(path, mode="r") as fr:
                recs = list(fr)
                self.assertEqual(len(recs), 5)
                self.assertEqual([r.field for r in recs], ["TT", "HGT", "HGT", "ST000010", "ST010040"])
                r0 = recs[0]
                self.assertEqual(r0.hdate, "2026-11-03_18:00:00")
                self.assertAlmostEqual(r0.xfcst, 6.0, delta=1e-4)
                self.assertEqual(r0.proj.iproj, IPROJ_POLAR_STEREOGRAPHIC)
                self.assertAlmostEqual(r0.proj.dx or 0.0, 15.0, delta=1e-4)
                self.assertAlmostEqual(r0.proj.dy or 0.0, 16.0, delta=1e-4)
                self.assertTrue(r0.proj.is_wind_grid_rel)
                self.assertEqual(r0.proj.startloc, CENTER)
                # Verify (ny, nx) indexing matches Fortran (nx, ny) memory layout
                self.assertAlmostEqual(_val2d(r0.slab, 0, 2), 3.0, delta=1e-5)
                self.assertAlmostEqual(_val2d(r0.slab, 1, 0), 4.0, delta=1e-5)
                self.assertAlmostEqual(_val2d(recs[2].slab, 1, 2), 25.0, delta=1e-5)

    def test_dataset_routed_write_3d_4d_and_interpolation(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            proj = Projection(
                iproj=IPROJ_LATLON,
                startlat=40.0,
                startlon=110.0,
                deltalat=-1.0,
                deltalon=1.0,
            )
            dates = ["2026-11-03_00", "2026-11-03_06"]
            with WpsimDataset(dir=tmp, prefix="PY:", date_len=13, mode="w") as dw:
                for t_idx, d in enumerate(dates):
                    s2 = [[280.0 + t_idx * 6.0, 281.0 + t_idx * 6.0]]
                    s3 = [
                        [[270.0 + t_idx * 6.0, 271.0 + t_idx * 6.0]],
                        [[250.0 + t_idx * 6.0, 251.0 + t_idx * 6.0]],
                    ]
                    dw.write_2d(proj, "TT", d, s2)
                    dw.write_3d(proj, "TT", d, s3, levels=[85000.0, 50000.0])
                self.assertEqual(len(dw.written_files), 2)

            # Interpolate to 03Z (midpoint) and batch 02Z/04Z
            f0 = Path(tmp) / "PY:2026-11-03_00"
            f6 = Path(tmp) / "PY:2026-11-03_06"
            f3 = Path(tmp) / "PY:2026-11-03_03"
            interpolate(f0, f6, "2026-11-03_03", out_file=f3)
            interpolate(f0, f6, ["2026-11-03_02", "2026-11-03_04"], out_dir=tmp, prefix="PY:")

            all_dates = ["2026-11-03_00", "2026-11-03_02", "2026-11-03_03", "2026-11-03_04", "2026-11-03_06"]
            with WpsimDataset(dir=tmp, dates=all_dates, prefix="PY:", mode="r") as dr:
                entries = dr.index()
                self.assertEqual(len(entries), 15)

                # 2D surface TT series: (nt=5, ny=1, nx=2)
                s2d, hdates, _ = dr.read_field2d_series("TT", xlvl=XLVL_SURFACE)
                self.assertEqual(len(hdates), 5)
                self.assertAlmostEqual(_val3d(s2d, 2, 0, 0), 283.0, delta=1e-3)  # 03Z midpoint

                # 3D TT at 03Z: excludes 200100 by default
                s3d, levs, _ = dr.read_field3d("TT", hdate="2026-11-03_03")
                self.assertEqual(levs, [85000.0, 50000.0])
                self.assertAlmostEqual(_val3d(s3d, 0, 0, 0), 273.0, delta=1e-3)
                self.assertAlmostEqual(_val3d(s3d, 1, 0, 1), 254.0, delta=1e-3)

                # 4D TT: (nt=5, nz=2, ny=1, nx=2)
                s4d, levs4, hdates4, _ = dr.read_field4d("TT")
                self.assertEqual(levs4, [85000.0, 50000.0])
                self.assertEqual(len(hdates4), 5)
                self.assertAlmostEqual(_val4d(s4d, 1, 0, 0, 0), 272.0, delta=1e-3)  # 02Z 850 hPa
                self.assertAlmostEqual(_val4d(s4d, 3, 1, 0, 1), 255.0, delta=1e-3)  # 04Z 500 hPa

    def test_exceptions_do_not_abort_python(self) -> None:
        with self.assertRaises(WpsimNotFoundError):
            WpsimFile("nonexistent_file_99999.wpsim")

        with self.assertRaises(WpsimInvalidArgError):
            Projection(iproj=IPROJ_POLAR_STEREOGRAPHIC, startlat=60.0, startlon=0.0).validate()

        with tempfile.TemporaryDirectory() as tmp:
            p = Path(tmp) / "empty.wpsim"
            p.write_bytes(b"")
            with WpsimFile(p, mode="r") as f:
                self.assertIsNone(f.read_next())
                with self.assertRaises(WpsimStateError):
                    f.write_2d(
                        Projection(IPROJ_LATLON, 0.0, 0.0, deltalat=1.0, deltalon=1.0),
                        "TT",
                        "2026-11-03_00",
                        [[1.0]],
                    )

    def test_xarray_plan_and_backend(self) -> None:
        # Always verify dataset planning on real 162-record sample file (even without xarray installed)
        with WpsimDataset(files=[SAMPLE_FILE], mode="r") as ds:
            entries = ds.index()
            plan = _build_dataset_plan(entries)
            self.assertEqual((plan.nx, plan.ny), (360, 181))
            self.assertEqual(plan.hdates, ["2013-08-11_00:00:00"])

            vmap = {v.var_name: v for v in plan.variables}
            # TT has both 26 pressure levels and 200100 surface level
            self.assertIn("TT", vmap)
            self.assertIn("TT_sfc", vmap)
            self.assertEqual(vmap["TT"].dims, ("time", "level", "y", "x"))
            self.assertEqual(vmap["TT"].shape, (1, 26, 181, 360))
            self.assertEqual(vmap["TT_sfc"].dims, ("time", "y", "x"))
            self.assertEqual(vmap["TT_sfc"].shape, (1, 181, 360))
            # PMSL only has special level 201300 -> keeps clean name 'PMSL'
            self.assertIn("PMSL", vmap)
            self.assertEqual(vmap["PMSL"].dims, ("time", "y", "x"))
            # RH in this sample file shares the 26 pressure levels with TT
            self.assertIn("RH", vmap)
            self.assertEqual(vmap["RH"].dims, ("time", "level", "y", "x"))
            self.assertEqual(vmap["RH"].shape, (1, 26, 181, 360))

            # Distinct vertical grids get separate level coordinates (e.g. level & level_2)
            synthetic_entries = [
                e for e in entries if e.field == "TT" and e.xlvl in (100000.0, 85000.0, 50000.0)
            ] + [
                e for e in entries if e.field == "RH" and e.xlvl in (100000.0, 85000.0)
            ]
            multi_plan = _build_dataset_plan(synthetic_entries)
            mvmap = {v.var_name: v for v in multi_plan.variables}
            self.assertEqual(mvmap["TT"].dims, ("time", "level", "y", "x"))
            self.assertEqual(mvmap["RH"].dims, ("time", "level_2", "y", "x"))
            self.assertEqual(multi_plan.level_coords["level"], [100000.0, 85000.0, 50000.0])
            self.assertEqual(multi_plan.level_coords["level_2"], [100000.0, 85000.0])

            if HAS_XARRAY and HAS_NUMPY:
                xds = ds.to_xarray(fields=["PMSL", "TT"], load=True)
                self.assertIn("TT", xds.data_vars)
                self.assertIn("TT_sfc", xds.data_vars)
                self.assertEqual(xds["TT"].shape, (1, 26, 181, 360))
                self.assertAlmostEqual(float(xds["PMSL"].values[0, 0, 0]), 99104.1016, delta=0.05)

                ep = WpsimBackendEntrypoint()
                lazy_xds = ep.open_dataset(SAMPLE_FILE, fields=["PMSL"])
                try:
                    self.assertAlmostEqual(float(lazy_xds["PMSL"][0, 0, 0].values), 99104.1016, delta=0.05)
                finally:
                    lazy_xds.close()
            else:
                with self.assertRaises(ImportError):
                    open_xarray(SAMPLE_FILE)


if __name__ == "__main__":
    unittest.main(verbosity=2)
