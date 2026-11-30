# wpsim_io

A modern Fortran library (with C ABI, Python `ctypes` bindings, and CLI utilities) for reading, writing, and temporally interpolating **WRF/WPS Intermediate Format version 5** files.

## Features

- **WPS v5 binary portability**: Standard Fortran `access='stream'` with explicit 32-bit kinds (`int32`/`real32`), vectorized big-endian byte swapping, and 4-byte sequential record markers — no compiler byte-swap flags required.
- **All 5 WPS map projections**: Lat/Lon (`0`), Mercator (`1`), Lambert Conformal (`3`), Gaussian (`4`), and Polar Stereographic (`5`).
- **Single-file & multi-file I/O**:
  - `wpsim_file`: streaming (`read_next`, `tell`, `read_at`), indexed reading (`read`, `get_record`, `find_records`), and zero-copy writing (`wpsim_field2d`, `wpsim_field3d`, `wpsim_field3d_soil`).
  - `wpsim_dataset`: lazy single-FD multi-file streaming, byte-offset indexing, `hdate`-routed writing, and 3-D/4-D array assembly (`read_field2d_series`, `read_field3d`, `read_field4d`).
- **Temporal interpolation**: `wpsim_interpolate` linearly interpolates between two intermediate files to single or batch intermediate timestamps.
- **Abort-free error handling**: Optional `stat` and `errmsg` on all fallible procedures.
- **C ABI & Python bindings**: `include/wpsim_io.h` and `python/wpsim_io/` with zero-transpose NumPy `float32` layout `(ny, nx)`, `(nz, ny, nx)`, `(nt, nz, ny, nx)`.
- **CLI utilities**: `wpsim_dump` and `wpsim_interp`.

## Build, Test, and Install

**Requirements**: CMake >= 3.20 and `gfortran`, `ifort`/`ifx`, or `nvfortran` (Python >= 3.9 optional for Python bindings/tests).

```bash
cmake -S . -B build -DCMAKE_BUILD_TYPE=Release
cmake --build build
ctest --test-dir build --output-on-failure
cmake --install build --prefix /path/to/install
```

Link from another CMake project:

```cmake
find_package(wpsim_io CONFIG REQUIRED)
target_link_libraries(my_app PRIVATE wpsim_io::wpsim_io)
```

## CLI Utilities

```bash
# Inspect all records (or first N records)
wpsim_dump data/FILE:2013-08-11_00 [N]

# Linearly interpolate between two intermediate files (single or batch)
wpsim_interp FILE:2026-11-03_00 FILE:2026-11-03_06 2026-11-03_03 FILE:2026-11-03_03
wpsim_interp FILE:2026-11-03_00 FILE:2026-11-03_06 --out-dir ./ 2026-11-03_01 2026-11-03_02 2026-11-03_03
```

## Fortran Usage

```fortran
use wpsim_io

type(wpsim_file)         :: f
type(wpsim_proj)         :: proj
type(wpsim_field2d)      :: f2d
type(wpsim_field3d)      :: f3d
type(wpsim_field3d_soil) :: fsoil
type(wpsim_record)       :: rec
real(wp), allocatable    :: slab(:, :)
integer(ip)              :: stat
character(len=256)       :: errmsg

! Read
call f%open(file='data/FILE:2013-08-11_00', mode='r', stat=stat, errmsg=errmsg)
call f%read(stat=stat, errmsg=errmsg)
call f%get_record(1_ip, rec, stat=stat, errmsg=errmsg)
call rec%get_slab(slab, stat=stat, errmsg=errmsg)
call f%close(stat=stat, errmsg=errmsg)

! Write (mode='w' creates/replaces, mode='a' appends; default prefix is 'FILE:')
call proj%init(iproj=IPROJ_LATLON, startlat=90.0_wp, startlon=0.0_wp, &
               deltalat=-1.0_wp, deltalon=1.0_wp, stat=stat, errmsg=errmsg)
call f2d%init('UU', '2026-11-03_18', data2d, stat=stat, errmsg=errmsg)
call f3d%init('HGT', '2026-11-03_18', data3d, levels, stat=stat, errmsg=errmsg)
call fsoil%init('ST', '2026-11-03_18', soil_data, ['000010','010040','040100','100200'], &
                stat=stat, errmsg=errmsg)

call f%open(dir='./', date='2026-11-03_18', mode='w', stat=stat, errmsg=errmsg)
call f%write(proj, f2d, stat=stat, errmsg=errmsg)
call f%write(proj, f3d, stat=stat, errmsg=errmsg)
call f%write(proj, fsoil, stat=stat, errmsg=errmsg)
call f%close(stat=stat, errmsg=errmsg)
```

See [examples/](examples/) and [tests/](tests/) for multi-file `wpsim_dataset` and `wpsim_interpolate` examples.

## Python Usage

Install directly from the repository root via `scikit-build-core` (automatically compiles and bundles `libwpsim_io` into the Python package; no environment variables needed):

```bash
pip install ".[xarray]"   # or: pip install ".[numpy]" / pip install .
```

When NumPy is installed, arrays use C-contiguous `float32` meteorological axis order `(ny, nx)`, `(nz, ny, nx)`, `(nt, ny, nx)`, and `(nt, nz, ny, nx)`. With `xarray` installed, `engine="wpsim"` enables lazy `xarray.open_dataset(...)` loading:

```python
import xarray as xr
import wpsim_io as wps

# Lazy xarray interface (engine="wpsim" registered via pyproject.toml)
ds = xr.open_dataset("data/FILE:2013-08-11_00", engine="wpsim")
print(ds["TT"])        # dims: (time, level, y, x)
print(ds["TT_sfc"])    # dims: (time, y, x)

# Direct streaming & interpolation
with wps.WpsimFile("data/FILE:2013-08-11_00") as f:
    rec = f.read_next()
    print(rec.field, rec.xlvl, rec.nx, rec.ny)

wps.interpolate("FILE:2026-11-03_00", "FILE:2026-11-03_06",
                "2026-11-03_03", out_file="FILE:2026-11-03_03")
```

## API & Map Projections

| Symbol | Purpose | Key procedures / fields |
| --- | --- | --- |
| `wpsim_file` | Single-file I/O | `open()`, `tell()`, `read_next()`, `read_at()`, `read()`, `num_records()`, `get_record()`, `find_records()`, `write()`, `print()`, `close()` |
| `wpsim_dataset` | Multi-file streaming, offset index & 3D/4D I/O | `open()`, `index()`, `read_next()`, `find_records()`, `get_record()`, `read_field2d_series()`, `read_field3d()`, `read_field4d()`, `write()`, `close()` |
| `wpsim_interpolate` | Temporal linear interpolation | `wpsim_interpolate(file1, file2, target_date(s), out_file / out_dir, ...)` |
| `wpsim_record` | Single intermediate record | `init()`, `read()`, `write()`, `print()`, `get_proj()`, `get_field()`, `get_name()`, `get_xlvl()`, `get_slab()`, `slab_view()` |
| `wpsim_proj` | Map projection metadata | `init()`, `validate()` |
| `wpsim_field2d` / `3d` / `3d_soil` | Field containers | `init()`, `get_slab()`, `slab_view()`, `get_nz()` |

| `iproj` | Projection | Required parameters (`startlat`, `startlon` +) |
| ---: | --- | --- |
| `0` | Lat/Lon | `deltalat`, `deltalon` |
| `1` | Mercator | `dx`, `dy`, `truelat1` |
| `3` | Lambert Conformal | `dx`, `dy`, `xlonc`, `truelat1`, `truelat2` |
| `4` | Gaussian | `nlats`, `deltalon` |
| `5` | Polar Stereographic | `dx`, `dy`, `xlonc`, `truelat1` |

Optional projection args: `earth_rad` (default `6371.229` km), `is_wind_grid_rel` (default `.false.`), `startloc` (`SWCORNER` or `CENTER`).

## WRF / WPS Notes

- **Use `HGT`, not `GHT`**: For 3-D geopotential height in WPS intermediate files, pass `HGT` (per WPS [Vtable.GFS](https://github.com/wrf-model/WPS/blob/master/ungrib/Variable_Tables/Vtable.GFS)); `metgrid.exe` maps `HGT` to `GHT`.
- **Required fields for `real.exe`**: A valid intermediate file does not guarantee WRF initialization succeeds — ensure your dataset supplies all atmospheric, surface, and soil fields required by the [WRF Users' Guide](https://www2.mmm.ucar.edu/wrf/users/wrf_users_guide/build/html/wps.html#required-input-for-running-wrf) and your `METGRID.TBL`.

## Project Layout

```text
wpsim_io/
├── cmake/       # Compiler flags and CMake package export
├── data/        # Sample WPS Intermediate Format file
├── examples/    # Fortran read/write examples
├── include/     # C ABI header (wpsim_io.h)
├── python/      # Python ctypes package & tests
├── src/         # Fortran core & iso_c_binding C ABI
├── tests/       # Fortran & Python CTest suites
└── utils/       # wpsim_dump, wpsim_interp, generate_geo_em.py
```

## License

[MIT License](LICENSE)

## References

- [WRF Users Guide — The WRF Preprocessing System (WPS)](https://www2.mmm.ucar.edu/wrf/users/wrf_users_guide/build/html/wps.html)
- [WRF Users Guide — Required Input for Running WRF](https://www2.mmm.ucar.edu/wrf/users/wrf_users_guide/build/html/wps.html#required-input-for-running-wrf)
