"""Single-file Python wrapper for WPS Intermediate Format v5 files."""

from __future__ import annotations

import ctypes
import os
from typing import Any, Iterator, Optional, Sequence

from ._lib import check_rc, encode_opt_str, get_lib, new_errmsg_buf, pack_str_array
from .types import (
    Projection,
    Record,
    as_float32_buffer_1d,
    as_float32_buffer_2d,
    as_float32_buffer_3d,
    proj_to_c,
    record_from_c_handle,
)


class WpsimFile:
    """Context-managed handle for reading or writing a single WPS Intermediate v5 file."""

    def __init__(self, path: Optional[os.PathLike[str] | str] = None, mode: str = "r") -> None:
        self._lib = get_lib()
        self._handle = self._lib.wpsim_file_create()
        self._closed = False
        if path is not None:
            self.open(path, mode=mode)

    def __del__(self) -> None:
        handle = getattr(self, "_handle", None)
        if handle:
            try:
                self._lib.wpsim_file_destroy(handle)
            except Exception:
                pass
            self._handle = None

    def __enter__(self) -> WpsimFile:
        return self

    def __exit__(self, exc_type: Any, exc: Any, tb: Any) -> None:
        self.close()

    def open(self, path: os.PathLike[str] | str, mode: str = "r") -> None:
        err = new_errmsg_buf()
        rc = self._lib.wpsim_file_open(
            self._handle, os.fspath(path).encode("utf-8"), mode.encode("utf-8"), err, len(err)
        )
        check_rc(rc, err)
        self._closed = False

    def close(self) -> None:
        if self._handle and not self._closed:
            err = new_errmsg_buf()
            rc = self._lib.wpsim_file_close(self._handle, err, len(err))
            self._closed = True
            check_rc(rc, err)

    def rewind(self) -> None:
        err = new_errmsg_buf()
        rc = self._lib.wpsim_file_rewind(self._handle, err, len(err))
        check_rc(rc, err)

    def tell(self) -> int:
        pos = ctypes.c_int64(-1)
        err = new_errmsg_buf()
        rc = self._lib.wpsim_file_tell(self._handle, ctypes.byref(pos), err, len(err))
        check_rc(rc, err)
        return int(pos.value)

    def read_next(self, read_slab: bool = True) -> Optional[Record]:
        rec_ptr = self._lib.wpsim_record_create()
        try:
            eof = ctypes.c_int32(0)
            err = new_errmsg_buf()
            rc = self._lib.wpsim_file_read_next(
                self._handle, rec_ptr, ctypes.byref(eof), 1 if read_slab else 0, err, len(err)
            )
            check_rc(rc, err)
            if eof.value:
                return None
            return record_from_c_handle(rec_ptr)
        finally:
            self._lib.wpsim_record_destroy(rec_ptr)

    def read_at(self, pos: int, read_slab: bool = True) -> Record:
        rec_ptr = self._lib.wpsim_record_create()
        try:
            err = new_errmsg_buf()
            rc = self._lib.wpsim_file_read_at(
                self._handle, int(pos), rec_ptr, 1 if read_slab else 0, err, len(err)
            )
            check_rc(rc, err)
            return record_from_c_handle(rec_ptr)
        finally:
            self._lib.wpsim_record_destroy(rec_ptr)

    def __iter__(self) -> Iterator[Record]:
        while True:
            rec = self.read_next(read_slab=True)
            if rec is None:
                break
            yield rec

    def read_all(self, read_slab: bool = True) -> list[Record]:
        err = new_errmsg_buf()
        rc = self._lib.wpsim_file_read_all(self._handle, 1 if read_slab else 0, err, len(err))
        check_rc(rc, err)
        return [self[i] for i in range(len(self))]

    def __len__(self) -> int:
        return int(self._lib.wpsim_file_num_records(self._handle))

    def __getitem__(self, index: int) -> Record:
        n = len(self)
        if index < 0:
            index += n
        if index < 0 or index >= n:
            raise IndexError(f"Record index {index} out of range (0..{n - 1})")
        rec_ptr = self._lib.wpsim_record_create()
        try:
            err = new_errmsg_buf()
            rc = self._lib.wpsim_file_get_record(self._handle, index + 1, rec_ptr, err, len(err))
            check_rc(rc, err)
            return record_from_c_handle(rec_ptr)
        finally:
            self._lib.wpsim_record_destroy(rec_ptr)

    def write_2d(
        self,
        proj: Projection,
        field: str,
        hdate: str,
        slab: Any,
        *,
        xlvl: Optional[float] = None,
        units: Optional[str] = None,
        map_source: Optional[str] = None,
        desc: Optional[str] = None,
        xfcst: Optional[float] = None,
    ) -> None:
        pc = proj_to_c(proj)
        owner, ptr, nx, ny = as_float32_buffer_2d(slab)
        err = new_errmsg_buf()
        rc = self._lib.wpsim_file_write_2d(
            self._handle,
            ctypes.byref(pc),
            field.encode("utf-8"),
            hdate.encode("utf-8"),
            nx,
            ny,
            ptr,
            1 if xlvl is not None else 0,
            0.0 if xlvl is None else float(xlvl),
            encode_opt_str(units),
            encode_opt_str(map_source),
            encode_opt_str(desc),
            1 if xfcst is not None else 0,
            0.0 if xfcst is None else float(xfcst),
            err,
            len(err),
        )
        _ = owner
        check_rc(rc, err)

    def write_3d(
        self,
        proj: Projection,
        field: str,
        hdate: str,
        slab: Any,
        levels: Optional[Sequence[float]] = None,
        *,
        units: Optional[str] = None,
        map_source: Optional[str] = None,
        desc: Optional[str] = None,
        xfcst: Optional[float] = None,
    ) -> None:
        pc = proj_to_c(proj)
        owner, ptr, nx, ny, nz = as_float32_buffer_3d(slab)
        lvl_owner = None
        lvl_ptr = None
        has_levels = 0
        if levels is not None:
            lvl_owner, lvl_ptr, nlev = as_float32_buffer_1d(levels)
            if nlev != nz:
                raise ValueError(f"len(levels)={nlev} does not match slab nz={nz}")
            has_levels = 1
        err = new_errmsg_buf()
        rc = self._lib.wpsim_file_write_3d(
            self._handle,
            ctypes.byref(pc),
            field.encode("utf-8"),
            hdate.encode("utf-8"),
            nx,
            ny,
            nz,
            ptr,
            has_levels,
            lvl_ptr,
            encode_opt_str(units),
            encode_opt_str(map_source),
            encode_opt_str(desc),
            1 if xfcst is not None else 0,
            0.0 if xfcst is None else float(xfcst),
            err,
            len(err),
        )
        _ = (owner, lvl_owner)
        check_rc(rc, err)

    def write_soil(
        self,
        proj: Projection,
        field: str,
        hdate: str,
        slab: Any,
        layers: Sequence[str],
        *,
        units: Optional[str] = None,
        map_source: Optional[str] = None,
        desc: Optional[str] = None,
        xfcst: Optional[float] = None,
    ) -> None:
        pc = proj_to_c(proj)
        owner, ptr, nx, ny, nz = as_float32_buffer_3d(slab)
        if len(layers) != nz:
            raise ValueError(f"len(layers)={len(layers)} does not match slab nz={nz}")
        layers_buf, stride = pack_str_array(list(layers))
        err = new_errmsg_buf()
        rc = self._lib.wpsim_file_write_soil(
            self._handle,
            ctypes.byref(pc),
            field.encode("utf-8"),
            hdate.encode("utf-8"),
            nx,
            ny,
            nz,
            ptr,
            ctypes.byref(layers_buf),
            stride,
            encode_opt_str(units),
            encode_opt_str(map_source),
            encode_opt_str(desc),
            1 if xfcst is not None else 0,
            0.0 if xfcst is None else float(xfcst),
            err,
            len(err),
        )
        _ = (owner, layers_buf)
        check_rc(rc, err)
