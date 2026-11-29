"""Temporal linear interpolation wrapper for WPS Intermediate Format v5 files."""

from __future__ import annotations

import ctypes
import os
from typing import Optional, Sequence, Union

from ._lib import check_rc, get_lib, new_errmsg_buf, pack_str_array
from .types import WPSIM_ERR_INVALID_ARG, WpsimInvalidArgError


def interpolate(
    file1: os.PathLike[str] | str,
    file2: os.PathLike[str] | str,
    target_date: Union[str, Sequence[str]],
    *,
    out_file: Optional[os.PathLike[str] | str] = None,
    out_dir: Optional[os.PathLike[str] | str] = None,
    prefix: str = "FILE:",
    date_len: int = 13,
    strict: bool = True,
    tol: float = 1.0e-3,
) -> None:
    """Linearly interpolate between two WPS intermediate files.

    Pass a single ``target_date`` string with ``out_file`` (or ``out_dir``), or a
    sequence of ``target_date`` strings with ``out_dir`` for batch generation.
    """
    lib = get_lib()
    err = new_errmsg_buf()

    if isinstance(target_date, str):
        if out_file is not None:
            rc = lib.wpsim_interpolate_single(
                os.fspath(file1).encode("utf-8"),
                os.fspath(file2).encode("utf-8"),
                target_date.encode("utf-8"),
                os.fspath(out_file).encode("utf-8"),
                1 if strict else 0,
                float(tol),
                err,
                len(err),
            )
            check_rc(rc, err)
            return
        if out_dir is None:
            raise WpsimInvalidArgError("Provide either out_file or out_dir.", WPSIM_ERR_INVALID_ARG)
        dates_list = [target_date]
    else:
        if out_dir is None:
            raise WpsimInvalidArgError(
                "Batch interpolation requires out_dir.", WPSIM_ERR_INVALID_ARG
            )
        dates_list = list(target_date)
        if not dates_list:
            raise WpsimInvalidArgError("target_date sequence must be non-empty.", WPSIM_ERR_INVALID_ARG)

    buf, stride = pack_str_array(dates_list)
    rc = lib.wpsim_interpolate_multi(
        os.fspath(file1).encode("utf-8"),
        os.fspath(file2).encode("utf-8"),
        ctypes.byref(buf),
        len(dates_list),
        stride,
        os.fspath(out_dir).encode("utf-8"),
        prefix.encode("utf-8"),
        int(date_len),
        1 if strict else 0,
        float(tol),
        err,
        len(err),
    )
    check_rc(rc, err)
