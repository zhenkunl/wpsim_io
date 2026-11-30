"""xarray integration and lazy BackendEntrypoint for wpsim_io.

Supports:
- ``WpsimDataset.to_xarray()`` / ``wpsim_io.open_xarray(...)``
- ``xarray.open_dataset("FILE:...", engine="wpsim")`` via entry point

WPS domain conventions handled automatically:
- Variables that appear at both atmospheric levels (``xlvl < 200000``) and
  surface/special levels (``xlvl >= 200000``) — such as ``TT``, ``RH``,
  ``UU``, ``VV`` — are kept cleanly as ``<NAME>(time, level, y, x)`` and
  ``<NAME>_sfc(time, y, x)`` (or ``_msl`` for ``201300``) so no data is lost.
- Atmospheric variables with distinct vertical level sets (e.g. 26-level ``TT``
  and 21-level ``RH`` in GFS/FNL files) automatically receive separate vertical
  coordinates (``level`` for the primary level set, ``level_<nz>`` for others).
"""

from __future__ import annotations

import os
from dataclasses import dataclass
from typing import Any, Optional, Sequence

from .dataset import WpsimDataset
from .types import (
    HAS_NUMPY,
    IPROJ_LATLON,
    SWCORNER,
    XLVL_MSLP,
    XLVL_SURFACE,
    IndexEntry,
    Projection,
    np,
)

_SPECIAL_LEVEL_MIN = 200000.0

try:
    import xarray as xr
    from xarray.backends import BackendArray, BackendEntrypoint
    from xarray.core import indexing

    HAS_XARRAY = True
except ImportError:
    xr = None  # type: ignore[assignment]
    BackendArray = object  # type: ignore[assignment,misc]
    BackendEntrypoint = object  # type: ignore[assignment,misc]
    indexing = None  # type: ignore[assignment]
    HAS_XARRAY = False


@dataclass
class _VarSpec:
    """Internal planned xarray variable specification."""

    var_name: str
    wps_field: str
    dims: tuple[str, ...]
    shape: tuple[int, ...]
    hdates: list[str]
    levels: Optional[list[float]]  # None for 2-D variables
    xlvl: Optional[float]  # set for 2-D variables
    units: str
    desc: str
    map_source: str
    index_map: dict[tuple[int, int], int]  # (t_idx, k_idx) -> dataset entry index (k_idx=0 for 2D)


@dataclass
class _DatasetPlan:
    nx: int
    ny: int
    hdates: list[str]
    level_coords: dict[str, list[float]]
    variables: list[_VarSpec]


def _require_xarray() -> None:
    if not (HAS_XARRAY and HAS_NUMPY):
        raise ImportError(
            "xarray and numpy are required for wpsim_io xarray integration. "
            'Install them with: pip install ".[xarray]"'
        )


def _special_suffix(xlvl: float, tol: float = 1.0e-3) -> str:
    if abs(xlvl - XLVL_SURFACE) <= tol:
        return "_sfc"
    if abs(xlvl - XLVL_MSLP) <= tol:
        return "_msl"
    return f"_lvl{int(round(xlvl))}"


def _build_dataset_plan(
    entries: list[IndexEntry],
    fields: Optional[Sequence[str]] = None,
    tol: float = 1.0e-3,
) -> _DatasetPlan:
    """Plan xarray coordinates and variables purely from lightweight index entries."""
    if not entries:
        return _DatasetPlan(nx=0, ny=0, hdates=[], level_coords={}, variables=[])

    field_filter = set(fields) if fields is not None else None
    filtered = [(idx, e) for idx, e in enumerate(entries) if field_filter is None or e.field in field_filter]
    if not filtered:
        return _DatasetPlan(nx=0, ny=0, hdates=[], level_coords={}, variables=[])

    first = filtered[0][1]
    nx, ny = first.nx, first.ny
    all_hdates = sorted({e.hdate for _, e in filtered})
    hdate_to_t = {d: i for i, d in enumerate(all_hdates)}

    # Partition entries by WPS field name into atmospheric (<200000) and special (>=200000)
    by_field: dict[str, list[tuple[int, IndexEntry]]] = {}
    for idx, e in filtered:
        by_field.setdefault(e.field, []).append((idx, e))

    # First pass: discover distinct atmospheric vertical level sets
    atm_level_sets: dict[str, list[float]] = {}
    for fname, items in by_field.items():
        atm_items = [(idx, e) for idx, e in items if e.xlvl < _SPECIAL_LEVEL_MIN]
        if not atm_items:
            continue
        uniq: list[float] = []
        for _, e in atm_items:
            if not any(abs(e.xlvl - u) <= tol for u in uniq):
                uniq.append(e.xlvl)
        atm_level_sets[fname] = sorted(uniq, reverse=True)

    # Assign coordinate names: most frequent / largest level set gets "level"
    level_key_counts: dict[tuple[float, ...], int] = {}
    for levs in atm_level_sets.values():
        key = tuple(round(v, 3) for v in levs)
        level_key_counts[key] = level_key_counts.get(key, 0) + 1

    sorted_keys = sorted(level_key_counts.keys(), key=lambda k: (-level_key_counts[k], -len(k), k))
    key_to_coord: dict[tuple[float, ...], str] = {}
    level_coords: dict[str, list[float]] = {}
    for i, key in enumerate(sorted_keys):
        if i == 0:
            cname = "level"
        else:
            base = f"level_{len(key)}"
            cname = base
            suffix = 2
            while cname in level_coords:
                cname = f"{base}_{suffix}"
                suffix += 1
        key_to_coord[key] = cname
        level_coords[cname] = [float(v) for v in key]

    variables: list[_VarSpec] = []
    for fname, items in by_field.items():
        atm_items = [(idx, e) for idx, e in items if e.xlvl < _SPECIAL_LEVEL_MIN]
        spc_items = [(idx, e) for idx, e in items if e.xlvl >= _SPECIAL_LEVEL_MIN]

        if atm_items:
            levs = atm_level_sets[fname]
            key = tuple(round(v, 3) for v in levs)
            cname = key_to_coord[key]
            idx_map: dict[tuple[int, int], int] = {}
            for idx, e in atm_items:
                t_i = hdate_to_t[e.hdate]
                k_i = next(k for k, u in enumerate(levs) if abs(e.xlvl - u) <= tol)
                idx_map[(t_i, k_i)] = idx
            rep = atm_items[0][1]
            variables.append(
                _VarSpec(
                    var_name=fname,
                    wps_field=fname,
                    dims=("time", cname, "y", "x"),
                    shape=(len(all_hdates), len(levs), ny, nx),
                    hdates=all_hdates,
                    levels=levs,
                    xlvl=None,
                    units=rep.units,
                    desc=rep.desc,
                    map_source=rep.map_source,
                    index_map=idx_map,
                )
            )

        if spc_items:
            # Group special items by distinct xlvl (normally 1, e.g. 200100 or 201300)
            spc_levels: list[float] = []
            for _, e in spc_items:
                if not any(abs(e.xlvl - u) <= tol for u in spc_levels):
                    spc_levels.append(e.xlvl)

            for s_lvl in spc_levels:
                sub = [(idx, e) for idx, e in spc_items if abs(e.xlvl - s_lvl) <= tol]
                vname = fname if (not atm_items and len(spc_levels) == 1) else fname + _special_suffix(s_lvl, tol)
                idx_map = { (hdate_to_t[e.hdate], 0): idx for idx, e in sub }
                rep = sub[0][1]
                variables.append(
                    _VarSpec(
                        var_name=vname,
                        wps_field=fname,
                        dims=("time", "y", "x"),
                        shape=(len(all_hdates), ny, nx),
                        hdates=all_hdates,
                        levels=None,
                        xlvl=s_lvl,
                        units=rep.units,
                        desc=rep.desc,
                        map_source=rep.map_source,
                        index_map=idx_map,
                    )
                )

    return _DatasetPlan(nx=nx, ny=ny, hdates=all_hdates, level_coords=level_coords, variables=variables)


def _parse_time_coord(hdates: list[str]) -> Any:
    try:
        return np.array([np.datetime64(d.replace("_", "T")) for d in hdates])
    except ValueError:
        return np.array(hdates, dtype=object)


def _proj_attrs(proj: Projection) -> dict[str, Any]:
    return {
        "iproj": proj.iproj,
        "startloc": proj.startloc,
        "startlat": proj.startlat,
        "startlon": proj.startlon,
        "deltalat": proj.deltalat,
        "deltalon": proj.deltalon,
        "dx": proj.dx,
        "dy": proj.dy,
        "xlonc": proj.xlonc,
        "truelat1": proj.truelat1,
        "truelat2": proj.truelat2,
        "nlats": proj.nlats,
        "earth_radius": proj.earth_radius,
        "is_wind_grid_rel": int(proj.is_wind_grid_rel),
    }


def _build_coords(plan: _DatasetPlan, proj: Optional[Projection]) -> dict[str, Any]:
    coords: dict[str, Any] = {
        "time": ("time", _parse_time_coord(plan.hdates)),
        "y": ("y", np.arange(plan.ny, dtype=np.int32)),
        "x": ("x", np.arange(plan.nx, dtype=np.int32)),
    }
    for cname, levs in plan.level_coords.items():
        coords[cname] = (
            cname,
            np.asarray(levs, dtype=np.float32),
            {"units": "Pa", "standard_name": "air_pressure"},
        )
    if (
        proj is not None
        and proj.iproj == IPROJ_LATLON
        and proj.startloc.strip() == SWCORNER
        and proj.deltalat is not None
        and proj.deltalon is not None
    ):
        lats = proj.startlat + np.arange(plan.ny, dtype=np.float32) * np.float32(proj.deltalat)
        lons = proj.startlon + np.arange(plan.nx, dtype=np.float32) * np.float32(proj.deltalon)
        coords["lat"] = ("y", lats, {"units": "degrees_north", "standard_name": "latitude"})
        coords["lon"] = ("x", lons, {"units": "degrees_east", "standard_name": "longitude"})
    return coords


class WpsimBackendArray(BackendArray):
    """Lazy xarray BackendArray that reads slabs on demand by byte offset."""

    def __init__(self, ds: WpsimDataset, spec: _VarSpec) -> None:
        self._ds = ds
        self._spec = spec
        self.shape = spec.shape
        self.dtype = np.dtype(np.float32)

    def __getitem__(self, key: Any) -> Any:
        return indexing.explicit_indexing_adapter(
            key,
            self.shape,
            indexing.IndexingSupport.OUTER,
            self._raw_indexing_method,
        )

    def _raw_indexing_method(self, key: tuple[Any, ...]) -> Any:
        is_4d = len(self.shape) == 4
        if is_4d:
            t_key, k_key, y_key, x_key = key
            t_idx = np.arange(self.shape[0])[t_key]
            k_idx = np.arange(self.shape[1])[k_key]
            t_list = [int(t_idx)] if np.ndim(t_idx) == 0 else [int(v) for v in t_idx]
            k_list = [int(k_idx)] if np.ndim(k_idx) == 0 else [int(v) for v in k_idx]

            y_sample = np.arange(self.shape[2])[y_key]
            x_sample = np.arange(self.shape[3])[x_key]
            ny_out = 1 if np.ndim(y_sample) == 0 else len(y_sample)
            nx_out = 1 if np.ndim(x_sample) == 0 else len(x_sample)

            out = np.full((len(t_list), len(k_list), ny_out, nx_out), np.nan, dtype=np.float32)
            for ti, t_val in enumerate(t_list):
                for ki, k_val in enumerate(k_list):
                    entry_idx = self._spec.index_map.get((t_val, k_val))
                    if entry_idx is not None:
                        slab = self._ds.get_record(entry_idx, read_slab=True).slab
                        out[ti, ki, :, :] = np.asarray(slab[y_key, x_key], dtype=np.float32)

            squeeze_axes = []
            if np.ndim(t_idx) == 0:
                squeeze_axes.append(0)
            if np.ndim(k_idx) == 0:
                squeeze_axes.append(1)
            if np.ndim(y_sample) == 0:
                squeeze_axes.append(2)
            if np.ndim(x_sample) == 0:
                squeeze_axes.append(3)
            return np.squeeze(out, axis=tuple(squeeze_axes)) if squeeze_axes else out

        # 3-D: (time, y, x)
        t_key, y_key, x_key = key
        t_idx = np.arange(self.shape[0])[t_key]
        t_list = [int(t_idx)] if np.ndim(t_idx) == 0 else [int(v) for v in t_idx]

        y_sample = np.arange(self.shape[1])[y_key]
        x_sample = np.arange(self.shape[2])[x_key]
        ny_out = 1 if np.ndim(y_sample) == 0 else len(y_sample)
        nx_out = 1 if np.ndim(x_sample) == 0 else len(x_sample)

        out = np.full((len(t_list), ny_out, nx_out), np.nan, dtype=np.float32)
        for ti, t_val in enumerate(t_list):
            entry_idx = self._spec.index_map.get((t_val, 0))
            if entry_idx is not None:
                slab = self._ds.get_record(entry_idx, read_slab=True).slab
                out[ti, :, :] = np.asarray(slab[y_key, x_key], dtype=np.float32)

        squeeze_axes = []
        if np.ndim(t_idx) == 0:
            squeeze_axes.append(0)
        if np.ndim(y_sample) == 0:
            squeeze_axes.append(1)
        if np.ndim(x_sample) == 0:
            squeeze_axes.append(2)
        return np.squeeze(out, axis=tuple(squeeze_axes)) if squeeze_axes else out


def dataset_to_xarray(
    ds: WpsimDataset,
    *,
    fields: Optional[Sequence[str]] = None,
    load: bool = True,
    tol: float = 1.0e-3,
) -> Any:
    """Convert an open read-mode ``WpsimDataset`` into an ``xarray.Dataset``.

    Parameters
    ----------
    ds : WpsimDataset
        An open read-mode dataset.
    fields : sequence of str, optional
        Optional subset of WPS field names to include.
    load : bool, default True
        If ``True``, eagerly loads slabs into memory so the returned
        ``xarray.Dataset`` remains valid after ``ds.close()``.
        If ``False``, returns lazy ``BackendArray`` variables backed by ``ds``.
    """
    _require_xarray()
    entries = ds._ensure_indexed()
    plan = _build_dataset_plan(entries, fields=fields, tol=tol)
    if not plan.variables:
        return xr.Dataset()

    first_rec = ds.get_record(0, read_slab=False)
    proj = first_rec.proj
    coords = _build_coords(plan, proj)

    data_vars: dict[str, Any] = {}
    for spec in plan.variables:
        attrs: dict[str, Any] = {
            "wps_field": spec.wps_field,
            "units": spec.units,
            "description": spec.desc,
            "map_source": spec.map_source,
        }
        if spec.xlvl is not None:
            attrs["xlvl"] = spec.xlvl

        lazy_arr = indexing.LazilyIndexedArray(WpsimBackendArray(ds, spec))
        var = xr.Variable(spec.dims, lazy_arr, attrs=attrs)
        data_vars[spec.var_name] = var

    xds = xr.Dataset(data_vars=data_vars, coords=coords, attrs=_proj_attrs(proj))
    if load:
        xds = xds.load()
    return xds


def open_xarray(
    path_or_files: os.PathLike[str] | str | Sequence[os.PathLike[str] | str],
    *,
    fields: Optional[Sequence[str]] = None,
    load: bool = False,
    tol: float = 1.0e-3,
) -> Any:
    """Open one or more WPS Intermediate v5 files directly as an ``xarray.Dataset``."""
    _require_xarray()
    if isinstance(path_or_files, (str, os.PathLike)):
        file_list = [path_or_files]
    else:
        file_list = list(path_or_files)

    ds = WpsimDataset(files=file_list, mode="r")
    xds = dataset_to_xarray(ds, fields=fields, load=load, tol=tol)
    if load:
        ds.close()
    else:
        xds.set_close(ds.close)
    return xds


class WpsimBackendEntrypoint(BackendEntrypoint):
    """xarray BackendEntrypoint enabling ``xr.open_dataset(path, engine='wpsim')``."""

    description = "Open WRF/WPS Intermediate Format v5 files via wpsim_io"
    open_dataset_parameters = ["filename_or_obj", "drop_variables", "fields", "tol"]

    def open_dataset(
        self,
        filename_or_obj: Any,
        *,
        drop_variables: Any = None,
        fields: Optional[Sequence[str]] = None,
        tol: float = 1.0e-3,
    ) -> Any:
        _require_xarray()
        xds = open_xarray(filename_or_obj, fields=fields, load=False, tol=tol)
        if drop_variables is not None:
            if isinstance(drop_variables, str):
                drop_variables = [drop_variables]
            xds = xds.drop_vars(drop_variables, errors="ignore")
        return xds
