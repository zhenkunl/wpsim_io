"""Low-level ctypes loader and C ABI declarations for libwpsim_io."""

from __future__ import annotations

import ctypes
import os
import sys
from pathlib import Path
from typing import Optional

from .types import (
    WPSIM_EOF,
    WPSIM_ERR_FORMAT,
    WPSIM_ERR_INVALID_ARG,
    WPSIM_ERR_IO,
    WPSIM_ERR_NOT_FOUND,
    WPSIM_ERR_STATE,
    WPSIM_OK,
    WpsimError,
    WpsimFormatError,
    WpsimInvalidArgError,
    WpsimIOError,
    WpsimNotFoundError,
    WpsimStateError,
)


class WpsimProjC(ctypes.Structure):
    _fields_ = [
        ("iproj", ctypes.c_int32),
        ("nlats", ctypes.c_float),
        ("startlat", ctypes.c_float),
        ("startlon", ctypes.c_float),
        ("deltalat", ctypes.c_float),
        ("deltalon", ctypes.c_float),
        ("dx", ctypes.c_float),
        ("dy", ctypes.c_float),
        ("xlonc", ctypes.c_float),
        ("truelat1", ctypes.c_float),
        ("truelat2", ctypes.c_float),
        ("earth_radius", ctypes.c_float),
        ("is_wind_grid_rel", ctypes.c_int32),
        ("startloc", ctypes.c_char * 9),
    ]


class WpsimRecordMetaC(ctypes.Structure):
    _fields_ = [
        ("version", ctypes.c_int32),
        ("nx", ctypes.c_int32),
        ("ny", ctypes.c_int32),
        ("xlvl", ctypes.c_float),
        ("xfcst", ctypes.c_float),
        ("field", ctypes.c_char * 10),
        ("hdate", ctypes.c_char * 25),
        ("units", ctypes.c_char * 26),
        ("map_source", ctypes.c_char * 33),
        ("desc", ctypes.c_char * 47),
        ("has_slab", ctypes.c_int32),
        ("proj", WpsimProjC),
    ]


class WpsimIndexEntryC(ctypes.Structure):
    _fields_ = [
        ("file_idx", ctypes.c_int32),
        ("byte_offset", ctypes.c_int64),
        ("nx", ctypes.c_int32),
        ("ny", ctypes.c_int32),
        ("iproj", ctypes.c_int32),
        ("xlvl", ctypes.c_float),
        ("xfcst", ctypes.c_float),
        ("hdate", ctypes.c_char * 25),
        ("field", ctypes.c_char * 10),
        ("units", ctypes.c_char * 26),
        ("map_source", ctypes.c_char * 33),
        ("desc", ctypes.c_char * 47),
    ]


_LIB: Optional[ctypes.CDLL] = None
_ERRMSG_LEN = 512


def _lib_names() -> list[str]:
    if sys.platform == "darwin":
        return ["libwpsim_io.dylib"]
    if sys.platform == "win32":
        return ["wpsim_io.dll", "libwpsim_io.dll"]
    return ["libwpsim_io.so"]


def _find_library() -> str:
    env_path = os.environ.get("WPSIM_IO_LIB")
    if env_path:
        return env_path

    pkg_dir = Path(__file__).resolve().parent
    repo_root = pkg_dir.parent.parent
    candidates: list[Path] = []
    for name in _lib_names():
        candidates.extend(
            [
                pkg_dir / name,
                repo_root / "build" / "src" / name,
                repo_root / "build-release" / "src" / name,
            ]
        )
    for cand in candidates:
        if cand.is_file():
            return str(cand)

    # Fallback: versioned library filename inside the installed wheel directory
    for pattern in ("libwpsim_io*.dylib", "libwpsim_io*.so*", "*wpsim_io*.dll"):
        matches = sorted(pkg_dir.glob(pattern))
        if matches:
            return str(matches[0])

    return _lib_names()[0]


def _configure_prototypes(lib: ctypes.CDLL) -> None:
    c_p = ctypes.c_void_p
    c_str = ctypes.c_char_p
    c_i32 = ctypes.c_int32
    c_i64 = ctypes.c_int64
    c_f32 = ctypes.c_float

    # Record
    lib.wpsim_record_create.argtypes = []
    lib.wpsim_record_create.restype = c_p
    lib.wpsim_record_destroy.argtypes = [c_p]
    lib.wpsim_record_destroy.restype = None
    lib.wpsim_record_get_meta.argtypes = [c_p, ctypes.POINTER(WpsimRecordMetaC), c_str, c_i32]
    lib.wpsim_record_get_meta.restype = c_i32
    lib.wpsim_record_get_slab_copy.argtypes = [c_p, c_p, c_i64, c_str, c_i32]
    lib.wpsim_record_get_slab_copy.restype = c_i32
    lib.wpsim_record_slab_ptr.argtypes = [c_p]
    lib.wpsim_record_slab_ptr.restype = ctypes.POINTER(c_f32)

    # File
    lib.wpsim_file_create.argtypes = []
    lib.wpsim_file_create.restype = c_p
    lib.wpsim_file_destroy.argtypes = [c_p]
    lib.wpsim_file_destroy.restype = None
    lib.wpsim_file_open.argtypes = [c_p, c_str, c_str, c_str, c_i32]
    lib.wpsim_file_open.restype = c_i32
    lib.wpsim_file_close.argtypes = [c_p, c_str, c_i32]
    lib.wpsim_file_close.restype = c_i32
    lib.wpsim_file_rewind.argtypes = [c_p, c_str, c_i32]
    lib.wpsim_file_rewind.restype = c_i32
    lib.wpsim_file_tell.argtypes = [c_p, ctypes.POINTER(c_i64), c_str, c_i32]
    lib.wpsim_file_tell.restype = c_i32
    lib.wpsim_file_read_next.argtypes = [c_p, c_p, ctypes.POINTER(c_i32), c_i32, c_str, c_i32]
    lib.wpsim_file_read_next.restype = c_i32
    lib.wpsim_file_read_at.argtypes = [c_p, c_i64, c_p, c_i32, c_str, c_i32]
    lib.wpsim_file_read_at.restype = c_i32
    lib.wpsim_file_read_all.argtypes = [c_p, c_i32, c_str, c_i32]
    lib.wpsim_file_read_all.restype = c_i32
    lib.wpsim_file_num_records.argtypes = [c_p]
    lib.wpsim_file_num_records.restype = c_i32
    lib.wpsim_file_get_record.argtypes = [c_p, c_i32, c_p, c_str, c_i32]
    lib.wpsim_file_get_record.restype = c_i32

    lib.wpsim_file_write_2d.argtypes = [
        c_p, ctypes.POINTER(WpsimProjC), c_str, c_str,
        c_i32, c_i32, c_p,
        c_i32, c_f32, c_str, c_str, c_str,
        c_i32, c_f32, c_str, c_i32,
    ]
    lib.wpsim_file_write_2d.restype = c_i32

    lib.wpsim_file_write_3d.argtypes = [
        c_p, ctypes.POINTER(WpsimProjC), c_str, c_str,
        c_i32, c_i32, c_i32, c_p,
        c_i32, c_p, c_str, c_str, c_str,
        c_i32, c_f32, c_str, c_i32,
    ]
    lib.wpsim_file_write_3d.restype = c_i32

    lib.wpsim_file_write_soil.argtypes = [
        c_p, ctypes.POINTER(WpsimProjC), c_str, c_str,
        c_i32, c_i32, c_i32, c_p,
        c_p, c_i32, c_str, c_str, c_str,
        c_i32, c_f32, c_str, c_i32,
    ]
    lib.wpsim_file_write_soil.restype = c_i32

    # Dataset
    lib.wpsim_dataset_create.argtypes = []
    lib.wpsim_dataset_create.restype = c_p
    lib.wpsim_dataset_destroy.argtypes = [c_p]
    lib.wpsim_dataset_destroy.restype = None
    lib.wpsim_dataset_open_files.argtypes = [c_p, c_p, c_i32, c_i32, c_str, c_str, c_i32]
    lib.wpsim_dataset_open_files.restype = c_i32
    lib.wpsim_dataset_open_write.argtypes = [c_p, c_str, c_str, c_i32, c_str, c_str, c_i32]
    lib.wpsim_dataset_open_write.restype = c_i32
    lib.wpsim_dataset_close.argtypes = [c_p, c_str, c_i32]
    lib.wpsim_dataset_close.restype = c_i32
    lib.wpsim_dataset_index.argtypes = [c_p, c_str, c_i32]
    lib.wpsim_dataset_index.restype = c_i32
    lib.wpsim_dataset_num_records.argtypes = [c_p]
    lib.wpsim_dataset_num_records.restype = c_i32
    lib.wpsim_dataset_get_index_entry.argtypes = [
        c_p, c_i32, ctypes.POINTER(WpsimIndexEntryC), c_str, c_i32
    ]
    lib.wpsim_dataset_get_index_entry.restype = c_i32
    lib.wpsim_dataset_get_record.argtypes = [c_p, c_i32, c_p, c_i32, c_str, c_i32]
    lib.wpsim_dataset_get_record.restype = c_i32
    lib.wpsim_dataset_read_next.argtypes = [c_p, c_p, ctypes.POINTER(c_i32), c_i32, c_str, c_i32]
    lib.wpsim_dataset_read_next.restype = c_i32
    lib.wpsim_dataset_rewind.argtypes = [c_p, c_str, c_i32]
    lib.wpsim_dataset_rewind.restype = c_i32

    lib.wpsim_dataset_write_2d.argtypes = lib.wpsim_file_write_2d.argtypes
    lib.wpsim_dataset_write_2d.restype = c_i32
    lib.wpsim_dataset_write_3d.argtypes = lib.wpsim_file_write_3d.argtypes
    lib.wpsim_dataset_write_3d.restype = c_i32
    lib.wpsim_dataset_write_soil.argtypes = lib.wpsim_file_write_soil.argtypes
    lib.wpsim_dataset_write_soil.restype = c_i32

    lib.wpsim_dataset_num_written_files.argtypes = [c_p]
    lib.wpsim_dataset_num_written_files.restype = c_i32
    lib.wpsim_dataset_get_written_file.argtypes = [c_p, c_i32, c_str, c_i32, c_str, c_i32]
    lib.wpsim_dataset_get_written_file.restype = c_i32

    # Interpolation
    lib.wpsim_interpolate_single.argtypes = [c_str, c_str, c_str, c_str, c_i32, c_f32, c_str, c_i32]
    lib.wpsim_interpolate_single.restype = c_i32
    lib.wpsim_interpolate_multi.argtypes = [
        c_str, c_str, c_p, c_i32, c_i32, c_str, c_str, c_i32, c_i32, c_f32, c_str, c_i32
    ]
    lib.wpsim_interpolate_multi.restype = c_i32


def get_lib() -> ctypes.CDLL:
    global _LIB
    if _LIB is None:
        lib_path = _find_library()
        try:
            lib = ctypes.CDLL(lib_path)
        except OSError as exc:
            raise OSError(
                f"Failed to load libwpsim_io from '{lib_path}'. "
                "Build the Fortran shared library and set WPSIM_IO_LIB=/path/to/libwpsim_io.so|.dylib"
            ) from exc
        _configure_prototypes(lib)
        _LIB = lib
    return _LIB


def new_errmsg_buf() -> ctypes.Array:
    return ctypes.create_string_buffer(_ERRMSG_LEN)


def check_rc(rc: int, errmsg_buf: ctypes.Array) -> None:
    if rc == WPSIM_OK:
        return
    msg = errmsg_buf.value.decode("utf-8", errors="replace") or f"wpsim_io error code {rc}"
    if rc == WPSIM_ERR_IO:
        raise WpsimIOError(msg, rc)
    if rc == WPSIM_ERR_FORMAT:
        raise WpsimFormatError(msg, rc)
    if rc == WPSIM_ERR_INVALID_ARG:
        raise WpsimInvalidArgError(msg, rc)
    if rc == WPSIM_ERR_STATE:
        raise WpsimStateError(msg, rc)
    if rc == WPSIM_ERR_NOT_FOUND:
        raise WpsimNotFoundError(msg, rc)
    if rc == WPSIM_EOF:
        raise EOFError(msg)
    raise WpsimError(msg, rc)


def encode_opt_str(value: Optional[str]) -> Optional[bytes]:
    if value is None:
        return None
    return value.encode("utf-8")


def pack_str_array(items: list[str]) -> tuple[ctypes.Array, int]:
    encoded = [s.encode("utf-8") for s in items]
    stride = max((len(b) for b in encoded), default=0) + 1
    buf = ctypes.create_string_buffer(stride * len(encoded))
    for i, b in enumerate(encoded):
        offset = i * stride
        buf[offset : offset + len(b)] = b
        buf[offset + len(b)] = b"\x00"
    return buf, stride
