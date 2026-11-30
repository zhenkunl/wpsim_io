"""Multi-file dataset Python wrapper with lazy indexing and 3D/4D assembly."""

from __future__ import annotations

import ctypes
import os
from typing import Any, Iterator, Optional, Sequence

from ._lib import (
    WpsimIndexEntryC,
    check_rc,
    encode_opt_str,
    get_lib,
    new_errmsg_buf,
    pack_str_array,
)
from .types import (
    HAS_NUMPY,
    WPSIM_ERR_FORMAT,
    WPSIM_ERR_INVALID_ARG,
    WPSIM_ERR_NOT_FOUND,
    IndexEntry,
    Projection,
    Record,
    WpsimFormatError,
    WpsimInvalidArgError,
    WpsimNotFoundError,
    as_float32_buffer_1d,
    as_float32_buffer_2d,
    as_float32_buffer_3d,
    np,
    proj_to_c,
    record_from_c_handle,
)

_SPECIAL_LEVEL_MIN = 200000.0


def _normalize_hdate(date_str: str) -> str:
    s = date_str.strip()
    if len(s) == 13 and s[4] == "-" and s[7] == "-" and s[10] == "_":
        return s + ":00:00"
    if len(s) == 16 and s[4] == "-" and s[7] == "-" and s[10] == "_" and s[13] == ":":
        return s + ":00"
    return s


class WpsimDataset:
    """Multi-file WPS Intermediate Format v5 dataset (lazy single-FD streaming,
    byte-offset indexing, 3D/4D array assembly, and hdate-routed writing)."""

    def __init__(
        self,
        *,
        files: Optional[Sequence[os.PathLike[str] | str]] = None,
        dir: Optional[os.PathLike[str] | str] = None,
        dates: Optional[Sequence[str]] = None,
        prefix: str = "FILE:",
        prefixes: Optional[Sequence[str]] = None,
        mode: str = "r",
        date_len: int = 13,
    ) -> None:
        self._lib = get_lib()
        self._handle = self._lib.wpsim_dataset_create()
        self._closed = False
        self._entries: Optional[list[IndexEntry]] = None
        if files is not None or dir is not None:
            self.open(
                files=files,
                dir=dir,
                dates=dates,
                prefix=prefix,
                prefixes=prefixes,
                mode=mode,
                date_len=date_len,
            )

    def __del__(self) -> None:
        handle = getattr(self, "_handle", None)
        if handle:
            try:
                self._lib.wpsim_dataset_destroy(handle)
            except Exception:
                pass
            self._handle = None

    def __enter__(self) -> WpsimDataset:
        return self

    def __exit__(self, exc_type: Any, exc: Any, tb: Any) -> None:
        self.close()

    def open(
        self,
        *,
        files: Optional[Sequence[os.PathLike[str] | str]] = None,
        dir: Optional[os.PathLike[str] | str] = None,
        dates: Optional[Sequence[str]] = None,
        prefix: str = "FILE:",
        prefixes: Optional[Sequence[str]] = None,
        mode: str = "r",
        date_len: int = 13,
    ) -> None:
        err = new_errmsg_buf()
        mode_l = mode.strip().lower()
        self._entries = None

        if mode_l in ("r", "read"):
            if files is not None:
                path_list = [os.fspath(p) for p in files]
            else:
                if dir is None or dates is None:
                    raise WpsimInvalidArgError(
                        "Read mode requires either files=[...] or both dir and dates=[...].",
                        WPSIM_ERR_INVALID_ARG,
                    )
                base_dir = os.fspath(dir).rstrip("/") or "/"
                pfx_list = list(prefixes) if prefixes is not None else [prefix]
                path_list = [
                    f"/{pfx}{d}" if base_dir == "/" else f"{base_dir}/{pfx}{d}"
                    for d in dates
                    for pfx in pfx_list
                ]
            if not path_list:
                raise WpsimInvalidArgError("Dataset file list must be non-empty.", WPSIM_ERR_INVALID_ARG)
            buf, stride = pack_str_array(path_list)
            rc = self._lib.wpsim_dataset_open_files(
                self._handle, ctypes.byref(buf), len(path_list), stride, mode.encode("utf-8"), err, len(err)
            )
            check_rc(rc, err)
        else:
            if dir is None:
                raise WpsimInvalidArgError("Write/append mode requires dir.", WPSIM_ERR_INVALID_ARG)
            rc = self._lib.wpsim_dataset_open_write(
                self._handle,
                os.fspath(dir).encode("utf-8"),
                prefix.encode("utf-8"),
                int(date_len),
                mode.encode("utf-8"),
                err,
                len(err),
            )
            check_rc(rc, err)
        self._closed = False

    def close(self) -> None:
        if self._handle and not self._closed:
            err = new_errmsg_buf()
            rc = self._lib.wpsim_dataset_close(self._handle, err, len(err))
            self._closed = True
            self._entries = None
            check_rc(rc, err)

    def rewind(self) -> None:
        err = new_errmsg_buf()
        rc = self._lib.wpsim_dataset_rewind(self._handle, err, len(err))
        check_rc(rc, err)

    def read_next(self, read_slab: bool = True) -> Optional[Record]:
        rec_ptr = self._lib.wpsim_record_create()
        try:
            eof = ctypes.c_int32(0)
            err = new_errmsg_buf()
            rc = self._lib.wpsim_dataset_read_next(
                self._handle, rec_ptr, ctypes.byref(eof), 1 if read_slab else 0, err, len(err)
            )
            check_rc(rc, err)
            if eof.value:
                return None
            return record_from_c_handle(rec_ptr)
        finally:
            self._lib.wpsim_record_destroy(rec_ptr)

    def __iter__(self) -> Iterator[Record]:
        while True:
            rec = self.read_next(read_slab=True)
            if rec is None:
                break
            yield rec

    def index(self) -> list[IndexEntry]:
        err = new_errmsg_buf()
        rc = self._lib.wpsim_dataset_index(self._handle, err, len(err))
        check_rc(rc, err)
        n = int(self._lib.wpsim_dataset_num_records(self._handle))
        entries: list[IndexEntry] = []
        ec = WpsimIndexEntryC()
        for i in range(1, n + 1):
            rc = self._lib.wpsim_dataset_get_index_entry(self._handle, i, ctypes.byref(ec), err, len(err))
            check_rc(rc, err)
            entries.append(
                IndexEntry(
                    file_idx=int(ec.file_idx) - 1,
                    byte_offset=int(ec.byte_offset),
                    hdate=ec.hdate.decode("utf-8", errors="replace"),
                    field=ec.field.decode("utf-8", errors="replace"),
                    units=ec.units.decode("utf-8", errors="replace"),
                    map_source=ec.map_source.decode("utf-8", errors="replace"),
                    desc=ec.desc.decode("utf-8", errors="replace"),
                    xlvl=float(ec.xlvl),
                    xfcst=float(ec.xfcst),
                    nx=int(ec.nx),
                    ny=int(ec.ny),
                    iproj=int(ec.iproj),
                )
            )
        self._entries = entries
        return entries

    def _ensure_indexed(self) -> list[IndexEntry]:
        if self._entries is None:
            return self.index()
        return self._entries

    def __len__(self) -> int:
        return len(self._ensure_indexed())

    def get_record(self, index: int, read_slab: bool = True) -> Record:
        entries = self._ensure_indexed()
        n = len(entries)
        if index < 0:
            index += n
        if index < 0 or index >= n:
            raise IndexError(f"Record index {index} out of range (0..{n - 1})")
        rec_ptr = self._lib.wpsim_record_create()
        try:
            err = new_errmsg_buf()
            rc = self._lib.wpsim_dataset_get_record(
                self._handle, index + 1, rec_ptr, 1 if read_slab else 0, err, len(err)
            )
            check_rc(rc, err)
            return record_from_c_handle(rec_ptr)
        finally:
            self._lib.wpsim_record_destroy(rec_ptr)

    def find_records(
        self,
        field: str,
        *,
        hdate: Optional[str] = None,
        xlvl: Optional[float] = None,
        tol: float = 1.0e-3,
    ) -> list[int]:
        entries = self._ensure_indexed()
        norm_date = _normalize_hdate(hdate) if hdate is not None else None
        out: list[int] = []
        for idx, e in enumerate(entries):
            if e.field != field:
                continue
            if norm_date is not None and e.hdate != norm_date:
                continue
            if xlvl is not None and abs(e.xlvl - xlvl) > tol:
                continue
            out.append(idx)
        return out

    def _find_single(
        self, field: str, norm_date: str, xlvl: Optional[float], tol: float
    ) -> int:
        matches = self.find_records(field, hdate=norm_date, xlvl=xlvl, tol=tol)
        if not matches:
            raise WpsimNotFoundError(
                f"Record not found for field {field!r} at hdate {norm_date!r}"
                + (f" xlvl={xlvl}" if xlvl is not None else ""),
                WPSIM_ERR_NOT_FOUND,
            )
        if len(matches) > 1 and xlvl is None:
            raise WpsimInvalidArgError(
                f"Multiple levels found for {field!r} at {norm_date!r}; pass xlvl or use read_field3d/4d.",
                WPSIM_ERR_INVALID_ARG,
            )
        return matches[0]

    def read_field2d_series(
        self,
        field: str,
        *,
        xlvl: Optional[float] = None,
        target_hdates: Optional[Sequence[str]] = None,
        tol: float = 1.0e-3,
    ) -> tuple[Any, list[str], Projection]:
        """Assemble a 2-D field across time into shape ``(nt, ny, nx)``."""
        entries = self._ensure_indexed()
        if target_hdates is not None:
            hdates = [_normalize_hdate(d) for d in target_hdates]
        else:
            seen: set[str] = set()
            for e in entries:
                if e.field == field and (xlvl is None or abs(e.xlvl - xlvl) <= tol):
                    seen.add(e.hdate)
            hdates = sorted(seen)
            if not hdates:
                raise WpsimNotFoundError(f"No records found for field {field!r}.", WPSIM_ERR_NOT_FOUND)

        slabs: list[Any] = []
        proj: Optional[Projection] = None
        nx = ny = 0
        for d in hdates:
            idx = self._find_single(field, d, xlvl, tol)
            rec = self.get_record(idx, read_slab=True)
            if proj is None:
                proj, nx, ny = rec.proj, rec.nx, rec.ny
            elif rec.nx != nx or rec.ny != ny:
                raise WpsimFormatError(f"Inconsistent grid dims for {field!r}.", WPSIM_ERR_FORMAT)
            slabs.append(rec.slab)

        data = np.stack(slabs, axis=0) if HAS_NUMPY else slabs
        assert proj is not None
        return data, hdates, proj

    def read_field3d(
        self,
        field: str,
        *,
        hdate: Optional[str] = None,
        target_levels: Optional[Sequence[float]] = None,
        include_special_levels: bool = False,
        tol: float = 1.0e-3,
    ) -> tuple[Any, list[float], Projection]:
        """Assemble a single-time 3-D field into shape ``(nz, ny, nx)``."""
        entries = self._ensure_indexed()
        if hdate is not None:
            norm_date = _normalize_hdate(hdate)
        else:
            avail = sorted({e.hdate for e in entries if e.field == field})
            if not avail:
                raise WpsimNotFoundError(f"No records found for field {field!r}.", WPSIM_ERR_NOT_FOUND)
            if len(avail) > 1:
                raise WpsimInvalidArgError(
                    f"Multiple hdates found for {field!r}; pass hdate or use read_field4d.",
                    WPSIM_ERR_INVALID_ARG,
                )
            norm_date = avail[0]

        if target_levels is not None:
            levels = [float(v) for v in target_levels]
        else:
            uniq: list[float] = []
            for e in entries:
                if e.field != field or e.hdate != norm_date:
                    continue
                if not include_special_levels and e.xlvl >= _SPECIAL_LEVEL_MIN:
                    continue
                if not any(abs(e.xlvl - u) <= tol for u in uniq):
                    uniq.append(e.xlvl)
            levels = sorted(uniq, reverse=True)
            if not levels:
                raise WpsimNotFoundError(
                    f"No vertical levels found for {field!r} at {norm_date!r}.", WPSIM_ERR_NOT_FOUND
                )

        slabs: list[Any] = []
        proj: Optional[Projection] = None
        nx = ny = 0
        for lvl in levels:
            idx = self._find_single(field, norm_date, lvl, tol)
            rec = self.get_record(idx, read_slab=True)
            if proj is None:
                proj, nx, ny = rec.proj, rec.nx, rec.ny
            elif rec.nx != nx or rec.ny != ny:
                raise WpsimFormatError(f"Inconsistent grid dims for {field!r}.", WPSIM_ERR_FORMAT)
            slabs.append(rec.slab)

        data = np.stack(slabs, axis=0) if HAS_NUMPY else slabs
        assert proj is not None
        return data, levels, proj

    def read_field4d(
        self,
        field: str,
        *,
        target_levels: Optional[Sequence[float]] = None,
        target_hdates: Optional[Sequence[str]] = None,
        include_special_levels: bool = False,
        tol: float = 1.0e-3,
    ) -> tuple[Any, list[float], list[str], Projection]:
        """Assemble a 4-D atmospheric field into shape ``(nt, nz, ny, nx)``."""
        entries = self._ensure_indexed()
        if target_hdates is not None:
            hdates = [_normalize_hdate(d) for d in target_hdates]
        else:
            hdates = sorted({e.hdate for e in entries if e.field == field})
            if not hdates:
                raise WpsimNotFoundError(f"No records found for field {field!r}.", WPSIM_ERR_NOT_FOUND)

        if target_levels is not None:
            levels = [float(v) for v in target_levels]
        else:
            uniq: list[float] = []
            for e in entries:
                if e.field != field or e.hdate != hdates[0]:
                    continue
                if not include_special_levels and e.xlvl >= _SPECIAL_LEVEL_MIN:
                    continue
                if not any(abs(e.xlvl - u) <= tol for u in uniq):
                    uniq.append(e.xlvl)
            levels = sorted(uniq, reverse=True)
            if not levels:
                raise WpsimNotFoundError(
                    f"No vertical levels found for {field!r} at {hdates[0]!r}.", WPSIM_ERR_NOT_FOUND
                )

        time_blocks: list[Any] = []
        proj: Optional[Projection] = None
        nx = ny = 0
        for d in hdates:
            lev_slabs: list[Any] = []
            for lvl in levels:
                idx = self._find_single(field, d, lvl, tol)
                rec = self.get_record(idx, read_slab=True)
                if proj is None:
                    proj, nx, ny = rec.proj, rec.nx, rec.ny
                elif rec.nx != nx or rec.ny != ny:
                    raise WpsimFormatError(f"Inconsistent grid dims for {field!r}.", WPSIM_ERR_FORMAT)
                lev_slabs.append(rec.slab)
            time_blocks.append(np.stack(lev_slabs, axis=0) if HAS_NUMPY else lev_slabs)

        data = np.stack(time_blocks, axis=0) if HAS_NUMPY else time_blocks
        assert proj is not None
        return data, levels, hdates, proj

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
        rc = self._lib.wpsim_dataset_write_2d(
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
        rc = self._lib.wpsim_dataset_write_3d(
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
        rc = self._lib.wpsim_dataset_write_soil(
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

    @property
    def written_files(self) -> list[str]:
        n = int(self._lib.wpsim_dataset_num_written_files(self._handle))
        out: list[str] = []
        buf = ctypes.create_string_buffer(1025)
        err = new_errmsg_buf()
        for i in range(1, n + 1):
            rc = self._lib.wpsim_dataset_get_written_file(
                self._handle, i, buf, len(buf), err, len(err)
            )
            check_rc(rc, err)
            out.append(buf.value.decode("utf-8", errors="replace"))
        return out

    def to_xarray(
        self,
        *,
        fields: Optional[Sequence[str]] = None,
        load: bool = True,
        tol: float = 1.0e-3,
    ) -> Any:
        """Convert this dataset into an ``xarray.Dataset`` (requires ``numpy`` and ``xarray``)."""
        from .xarray_backend import dataset_to_xarray

        return dataset_to_xarray(self, fields=fields, load=load, tol=tol)
