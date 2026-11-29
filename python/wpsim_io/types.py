"""Public data types, constants, and exceptions for wpsim_io."""

from __future__ import annotations

import ctypes
from dataclasses import dataclass
from typing import Any, Optional

try:
    import numpy as np

    HAS_NUMPY = True
except ImportError:
    np = None  # type: ignore[assignment]
    HAS_NUMPY = False

# Status / error codes (mirroring wpsim_constants.F90)
WPSIM_OK = 0
WPSIM_EOF = 1
WPSIM_ERR_IO = -1
WPSIM_ERR_FORMAT = -2
WPSIM_ERR_INVALID_ARG = -3
WPSIM_ERR_STATE = -4
WPSIM_ERR_NOT_FOUND = -5

# Map projection codes
IPROJ_LATLON = 0
IPROJ_MERCATOR = 1
IPROJ_LAMBERT_CONFORMAL = 3
IPROJ_GAUSSIAN = 4
IPROJ_POLAR_STEREOGRAPHIC = 5

# Standard WPS constants
SWCORNER = "SWCORNER"
CENTER = "CENTER"
EARTH_RADIUS = 6371.229
XLVL_SURFACE = 200100.0
XLVL_MSLP = 201300.0
UNDEF_REAL = 999.0


class WpsimError(RuntimeError):
    """Base exception for all wpsim_io errors."""

    def __init__(self, message: str, code: int = -1) -> None:
        super().__init__(message)
        self.code = code


class WpsimIOError(WpsimError, OSError):
    pass


class WpsimFormatError(WpsimError, ValueError):
    pass


class WpsimInvalidArgError(WpsimError, ValueError):
    pass


class WpsimStateError(WpsimError):
    pass


class WpsimNotFoundError(WpsimError, FileNotFoundError):
    pass


@dataclass
class Projection:
    """Map projection metadata for WPS Intermediate Format v5."""

    iproj: int
    startlat: float
    startlon: float
    nlats: Optional[float] = None
    deltalat: Optional[float] = None
    deltalon: Optional[float] = None
    dx: Optional[float] = None
    dy: Optional[float] = None
    xlonc: Optional[float] = None
    truelat1: Optional[float] = None
    truelat2: Optional[float] = None
    earth_radius: float = EARTH_RADIUS
    is_wind_grid_rel: bool = False
    startloc: str = SWCORNER

    def validate(self) -> None:
        if self.startloc.strip() not in (SWCORNER, CENTER):
            raise WpsimInvalidArgError(
                f"Invalid startloc {self.startloc!r}: expected 'SWCORNER' or 'CENTER'.",
                WPSIM_ERR_INVALID_ARG,
            )
        if self.earth_radius <= 0:
            raise WpsimInvalidArgError("earth_radius must be positive.", WPSIM_ERR_INVALID_ARG)

        req_map = {
            IPROJ_LATLON: ("deltalat", "deltalon"),
            IPROJ_MERCATOR: ("dx", "dy", "truelat1"),
            IPROJ_LAMBERT_CONFORMAL: ("dx", "dy", "xlonc", "truelat1", "truelat2"),
            IPROJ_GAUSSIAN: ("nlats", "deltalon"),
            IPROJ_POLAR_STEREOGRAPHIC: ("dx", "dy", "xlonc", "truelat1"),
        }
        if self.iproj not in req_map:
            raise WpsimInvalidArgError(
                f"Unsupported map projection code {self.iproj} (supported: 0, 1, 3, 4, 5).",
                WPSIM_ERR_INVALID_ARG,
            )
        missing = [k for k in req_map[self.iproj] if getattr(self, k) is None]
        if missing:
            raise WpsimInvalidArgError(
                f"Projection iproj={self.iproj} requires {', '.join(missing)}.",
                WPSIM_ERR_INVALID_ARG,
            )


@dataclass
class IndexEntry:
    """Lightweight metadata entry from lazy dataset indexing."""

    file_idx: int
    byte_offset: int
    hdate: str
    field: str
    units: str
    map_source: str
    desc: str
    xlvl: float
    xfcst: float
    nx: int
    ny: int
    iproj: int


@dataclass
class Record:
    """A single WPS Intermediate Format v5 record.

    When NumPy is installed, ``slab`` is a C-contiguous ``np.ndarray`` of
    dtype ``np.float32`` and shape ``(ny, nx)`` (zero-transpose match to
    Fortran column-major ``(nx, ny)``). Without NumPy, ``slab`` is a nested
    Python ``list[list[float]]`` of shape ``(ny, nx)``.
    """

    version: int
    field: str
    hdate: str
    units: str
    map_source: str
    desc: str
    xlvl: float
    xfcst: float
    nx: int
    ny: int
    proj: Projection
    slab: Any = None


def proj_to_c(proj: Projection) -> Any:
    from ._lib import WpsimProjC

    proj.validate()
    return WpsimProjC(
        iproj=int(proj.iproj),
        nlats=float(UNDEF_REAL if proj.nlats is None else proj.nlats),
        startlat=float(proj.startlat),
        startlon=float(proj.startlon),
        deltalat=float(UNDEF_REAL if proj.deltalat is None else proj.deltalat),
        deltalon=float(UNDEF_REAL if proj.deltalon is None else proj.deltalon),
        dx=float(UNDEF_REAL if proj.dx is None else proj.dx),
        dy=float(UNDEF_REAL if proj.dy is None else proj.dy),
        xlonc=float(UNDEF_REAL if proj.xlonc is None else proj.xlonc),
        truelat1=float(UNDEF_REAL if proj.truelat1 is None else proj.truelat1),
        truelat2=float(UNDEF_REAL if proj.truelat2 is None else proj.truelat2),
        earth_radius=float(proj.earth_radius),
        is_wind_grid_rel=1 if proj.is_wind_grid_rel else 0,
        startloc=proj.startloc.strip().encode("ascii"),
    )


def proj_from_c(pc: Any) -> Projection:
    return Projection(
        iproj=int(pc.iproj),
        nlats=float(pc.nlats),
        startlat=float(pc.startlat),
        startlon=float(pc.startlon),
        deltalat=float(pc.deltalat),
        deltalon=float(pc.deltalon),
        dx=float(pc.dx),
        dy=float(pc.dy),
        xlonc=float(pc.xlonc),
        truelat1=float(pc.truelat1),
        truelat2=float(pc.truelat2),
        earth_radius=float(pc.earth_radius),
        is_wind_grid_rel=bool(pc.is_wind_grid_rel),
        startloc=pc.startloc.decode("ascii", errors="replace").strip(),
    )


def record_from_c_handle(rec_ptr: ctypes.c_void_p) -> Record:
    from ._lib import WpsimRecordMetaC, check_rc, get_lib, new_errmsg_buf

    lib = get_lib()
    meta = WpsimRecordMetaC()
    err = new_errmsg_buf()
    rc = lib.wpsim_record_get_meta(rec_ptr, ctypes.byref(meta), err, len(err))
    check_rc(rc, err)

    nx = int(meta.nx)
    ny = int(meta.ny)
    slab: Any = None
    if meta.has_slab:
        n_elems = nx * ny
        if HAS_NUMPY:
            arr = np.empty((ny, nx), dtype=np.float32, order="C")
            rc = lib.wpsim_record_get_slab_copy(rec_ptr, arr.ctypes.data, n_elems, err, len(err))
            check_rc(rc, err)
            slab = arr
        else:
            flat = (ctypes.c_float * n_elems)()
            rc = lib.wpsim_record_get_slab_copy(rec_ptr, ctypes.byref(flat), n_elems, err, len(err))
            check_rc(rc, err)
            slab = [list(flat[j * nx : (j + 1) * nx]) for j in range(ny)]

    return Record(
        version=int(meta.version),
        field=meta.field.decode("utf-8", errors="replace"),
        hdate=meta.hdate.decode("utf-8", errors="replace"),
        units=meta.units.decode("utf-8", errors="replace"),
        map_source=meta.map_source.decode("utf-8", errors="replace"),
        desc=meta.desc.decode("utf-8", errors="replace"),
        xlvl=float(meta.xlvl),
        xfcst=float(meta.xfcst),
        nx=nx,
        ny=ny,
        proj=proj_from_c(meta.proj),
        slab=slab,
    )


def as_float32_buffer_2d(slab: Any) -> tuple[Any, int, int, int]:
    """Convert (ny, nx) array-like to a C-contiguous float32 buffer.

    Returns ``(owner_ref, data_ptr_int, nx, ny)``.
    """
    if HAS_NUMPY:
        arr = np.ascontiguousarray(slab, dtype=np.float32)
        if arr.ndim != 2:
            raise WpsimInvalidArgError(f"Expected 2-D array (ny, nx), got {arr.ndim}-D.", WPSIM_ERR_INVALID_ARG)
        ny, nx = arr.shape
        return arr, int(arr.ctypes.data), int(nx), int(ny)

    rows = [list(r) for r in slab]
    ny = len(rows)
    nx = len(rows[0]) if ny > 0 else 0
    if ny <= 0 or nx <= 0 or any(len(r) != nx for r in rows):
        raise WpsimInvalidArgError("Expected non-empty rectangular 2-D sequence (ny, nx).", WPSIM_ERR_INVALID_ARG)
    flat = (ctypes.c_float * (nx * ny))(*[float(v) for r in rows for v in r])
    return flat, ctypes.addressof(flat), nx, ny


def as_float32_buffer_3d(slab: Any) -> tuple[Any, int, int, int, int]:
    """Convert (nz, ny, nx) array-like to a C-contiguous float32 buffer.

    Returns ``(owner_ref, data_ptr_int, nx, ny, nz)``.
    """
    if HAS_NUMPY:
        arr = np.ascontiguousarray(slab, dtype=np.float32)
        if arr.ndim != 3:
            raise WpsimInvalidArgError(
                f"Expected 3-D array (nz, ny, nx), got {arr.ndim}-D.", WPSIM_ERR_INVALID_ARG
            )
        nz, ny, nx = arr.shape
        return arr, int(arr.ctypes.data), int(nx), int(ny), int(nz)

    slices = [[list(r) for r in s] for s in slab]
    nz = len(slices)
    ny = len(slices[0]) if nz > 0 else 0
    nx = len(slices[0][0]) if ny > 0 else 0
    if nz <= 0 or ny <= 0 or nx <= 0:
        raise WpsimInvalidArgError("Expected non-empty 3-D sequence (nz, ny, nx).", WPSIM_ERR_INVALID_ARG)
    values: list[float] = []
    for s in slices:
        if len(s) != ny:
            raise WpsimInvalidArgError("Inconsistent 3-D sequence dimensions.", WPSIM_ERR_INVALID_ARG)
        for r in s:
            if len(r) != nx:
                raise WpsimInvalidArgError("Inconsistent 3-D sequence dimensions.", WPSIM_ERR_INVALID_ARG)
            values.extend(float(v) for v in r)
    flat = (ctypes.c_float * len(values))(*values)
    return flat, ctypes.addressof(flat), nx, ny, nz


def as_float32_buffer_1d(vals: Any) -> tuple[Any, int, int]:
    """Convert 1-D sequence to C-contiguous float32 buffer."""
    if HAS_NUMPY:
        arr = np.ascontiguousarray(vals, dtype=np.float32)
        if arr.ndim != 1:
            raise WpsimInvalidArgError(f"Expected 1-D levels array, got {arr.ndim}-D.", WPSIM_ERR_INVALID_ARG)
        return arr, int(arr.ctypes.data), int(arr.shape[0])

    seq = [float(v) for v in vals]
    flat = (ctypes.c_float * len(seq))(*seq)
    return flat, ctypes.addressof(flat), len(seq)
