# AGENTS.md — `wpsim_io` Engineering Guidelines

## 1. Project Overview

`wpsim_io` is a modern Fortran library and CLI utility (`wpsim_dump`) for reading and writing **WRF/WPS Intermediate Format version 5** files. The Fortran core is designed both for direct NWP/AI-weather Fortran integration and as a clean, abort-free foundation for future **C/Python bindings**.

### Module Layering
- `src/wpsim_constants.F90`: Pure declarations module for fixed-width kinds (`i8`, `ip = int32`, `i64`, `wp = real32`), WPS constants, and status codes (`WPSIM_OK`, `WPSIM_EOF`, `WPSIM_ERR_*`).
- `src/wpsim_utils.F90`: Internal shared utility helpers (error helpers `wpsim_set_ok`/`wpsim_handle_error`, ASCII string helpers, open-mode parsing, WPS path joining, `date_len` validation, `hdate` normalization/Gregorian parsing, sorting). **Do not expose via `wpsim_io`.**
- `src/wpsim_stream_io.F90`: Internal standard Fortran `access='stream'` big-endian framing and vectorized `int32` chunked slab byte-swapping. **Do not expose via `wpsim_io`.**
- `src/wpsim_projection.F90`: `wpsim_proj` metadata, `init()`, and `validate()`.
- `src/wpsim_fields.F90`: `wpsim_field`, `wpsim_field2d`, `wpsim_field3d`, `wpsim_field3d_soil`, `wpsim_record`, read-only getters (`get_slab`, `slab_view`, etc.), `print()`, and zero-copy write helpers.
- `src/wpsim_files.F90`: `wpsim_file` lifecycle (`open`, `close`, `final`), streaming (`read_next`, `rewind`, `tell`, `read_at`), indexed container (`read`, `num_records`, `get_record`, `find_records`), `write()`, and `print()`.
- `src/wpsim_dataset.F90`: `wpsim_dataset` and `wpsim_index_entry` for multi-file lazy single-FD streaming, byte-offset indexing, `hdate`-routed writing, and 3-D/4-D array assembly (`read_field2d_series`, `read_field3d`, `read_field4d`).
- `src/wpsim_interp.F90`: `wpsim_interpolate` for temporal linear interpolation between two intermediate files to single or batch intermediate timestamps.
- `src/wpsim_io.F90`: Public umbrella module re-exporting public types and constants.
- `src/wpsim_c_api.F90` & `include/wpsim_io.h`: `iso_c_binding` C ABI wrapper over `wpsim_io` (opaque handles, fixed-width `c_int32_t`/`c_float` structs, abort-free status codes).
- `python/wpsim_io/`: Python `ctypes` bindings (`WpsimFile`, `WpsimDataset`, `Projection`, `Record`, `interpolate`) with zero-transpose NumPy `(nt, nz, ny, nx)` layout.

## 2. Binary Protocol & Domain Invariants (WPS v5)

- **Fixed-width types only**: Always use `integer(ip)` (`int32`) and `real(wp)` (`real32`) for WPS data and API signatures so callers compiled with `-fdefault-real-8` / `-r8` and future C/Python bindings remain ABI-safe.
- **Standard stream I/O only**: Endianness and 4-byte sequential record markers are handled explicitly in `wpsim_stream_io.F90`. **Never** re-introduce compiler-specific byte-swap flags (`-fconvert=big-endian`, `-frecord-marker=4`, `-byteswapio`, `-convert big_endian`).
- **FP trap safety**: Never read unswapped big-endian bytes directly into `real(wp)` variables; always read/swap in `integer(ip)` buffers before `transfer(..., 0.0_wp)` so `-fpe0` / `-Ktrap=fp` never traps on signaling NaN bit patterns.
- **Logical encoding**: On read, treat any non-zero 32-bit integer as `.true.` (compatible with both gfortran `1` and ifort/nvfortran `-1`); on write, emit `1_ip` / `0_ip`.
- **Exact WPS v5 projection record layouts**:
  - `iproj = 0` (Lat/Lon): `startloc, startlat, startlon, deltalat, deltalon, earth_radius` (28 B)
  - `iproj = 1` (Mercator): `startloc, startlat, startlon, dx, dy, truelat1, earth_radius` (32 B)
  - `iproj = 3` (Lambert): `startloc, startlat, startlon, dx, dy, xlonc, truelat1, truelat2, earth_radius` (40 B)
  - `iproj = 4` (Gaussian): `startloc, startlat, startlon, nlats, deltalon, earth_radius` (28 B)
  - `iproj = 5` (Polar Stereographic): `startloc, startlat, startlon, dx, dy, xlonc, truelat1, earth_radius` (36 B)
- **Field metadata & dates**: Support individual optional overrides (`xlvl`, `units`, `desc`, `xfcst`) on built-in field defaults. Short `hdate` values (`YYYY-MM-DD_HH` / `YYYY-MM-DD_HH:MM`) are auto-padded to `YYYY-MM-DD_HH:MM:SS` in record headers while preserving filename strings as given.

## 3. Coding & API Conventions

- **Style**: 2-space indentation, single quotes `'...'` for Fortran strings, `implicit none`, module-level `private` by default, trailing newline at EOF.
- **Reuse shared helpers**: Always check `src/wpsim_utils.F90` (and existing modules) before writing a new general-purpose helper function; put shared string, path, date, or sorting helpers in `src/wpsim_utils.F90` instead of duplicating them across modules.
- **Unified initialization & file opening**:
  - Initialize types via `call obj%init(..., stat, errmsg)` rather than adding redundant function constructors.
  - Open files via unified `call f%open(..., mode='r'|'w'|'a', stat=stat, errmsg=errmsg)` (default `'r'`).
- **Error handling**:
  - Every fallible procedure must accept optional `stat` (`integer(ip)`) and `errmsg` (`character(len=*)`) and delegate to `wpsim_handle_error`.
  - When `stat` is provided, **never** call `error stop` (prevents aborting host Python interpreters or MPI jobs).
  - Distinguish clean `WPSIM_EOF` from truncated/corrupt records (`WPSIM_ERR_FORMAT`) and I/O errors (`WPSIM_ERR_IO`).
- **Performance**:
  - Batch small header records into stack buffers before stream I/O.
  - Avoid redundant `slab` deep copies on both read and write paths.
- **CMake**:
  - Apply compiler options per target (`PRIVATE`) via `wpsim_configure_target_options(...)` in `cmake/compilers.cmake`; never mutate global `CMAKE_Fortran_FLAGS`.
  - Link internal executables/examples/tests against `wpsim_io::wpsim_io`.

## 4. Build, Test, and Commit Workflow

- **Default test mode**: Use **Release** mode builds and CTest for routine verification (switch to Debug with `-fcheck=all` only when investigating runtime/bounds bugs):
  ```bash
  cmake -S . -B /tmp/wpsim_build -DCMAKE_BUILD_TYPE=Release
  cmake --build /tmp/wpsim_build
  ctest --test-dir /tmp/wpsim_build --output-on-failure
  rm -rf /tmp/wpsim_build
  ```
- **Clean workspace**: Build in `/tmp/...` (never commit or leave build directories or generated `FILE:*` artifacts inside the repo).
- **Zero warnings**: All targets must compile cleanly with zero warnings under `-Wall -Wextra`.
- **Keep docs & tests in sync**: Any API change must update `examples/`, `tests/`, and `README.md` together.
- **Commits**: Use a concise, imperative English subject; optional body is allowed but must stay brief and to the point.
