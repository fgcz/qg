"""Parse user-uploaded sample tables (CSV/XLSX) into the normalized schema.

The standalone API and tests call the same parser. The output ``DataFrame`` matches the source-neutral row
schemas in :mod:`qg.sample_rows` (``VialSampleRow`` / ``PlateSampleRow``), which is
exactly what ``QueueBuilder.add_samples_from_dataframe`` consumes.
"""

from __future__ import annotations

import io
from dataclasses import dataclass
from typing import Literal

import fastexcel
import polars as pl

from qg.sample_rows import PlateSampleRow, VialSampleRow

# Source column header (lower-cased, stripped) -> normalized snake_case name.
# Covers the internal names, the common exported display names, and the B-Fabric
# export names so a table dumped from either source loads without manual editing.
_ALIASES: dict[str, str] = {
    "sample name": "sample_name",
    "sample id": "sample_id",
    "tube id": "tube_id",
    "container id": "container_id",
    "plate id": "plate_id",
    "grid position": "grid_position",
    "grouping var": "grouping_var",
    # B-Fabric export names
    "name": "sample_name",
    "id": "sample_id",
    "tubeid": "tube_id",
    "_gridposition": "grid_position",
    "groupingvar_name": "grouping_var",
}

_VIAL_COLUMNS = tuple(VialSampleRow.model_fields)
_PLATE_COLUMNS = tuple(PlateSampleRow.model_fields)
_VIAL_REQUIRED = {"sample_name", "sample_id", "container_id"}
_PLATE_REQUIRED = {"sample_name", "sample_id", "container_id", "plate_id", "grid_position"}
# Columns that must be integer-typed for the builder / pydantic models.
_INT_COLUMNS = ("sample_id", "container_id", "plate_id")


@dataclass(frozen=True)
class ParsedSamples:
    """A normalized sample table plus the queue mode it implies."""

    df: pl.DataFrame
    mode: Literal["vial", "plate"]


def _read_frame(data: bytes, filename: str) -> pl.DataFrame:
    ext = filename.rsplit(".", 1)[-1].lower() if "." in filename else ""
    try:
        if ext == "csv":
            return pl.read_csv(io.BytesIO(data))
        if ext in ("xlsx", "xls"):
            return pl.read_excel(io.BytesIO(data))
    except (pl.exceptions.PolarsError, fastexcel.FastExcelError) as exc:
        # Malformed/corrupt CSV (PolarsError) or spreadsheet (FastExcelError) ->
        # surface as a clear domain error instead of the reader's internals.
        raise ValueError(f"Could not read {filename!r}: {exc}") from exc
    raise ValueError(f"Unsupported file type {ext!r} — upload a .csv or .xlsx file.")


def _canonical_column(col: str) -> str:
    # Lower-case the fallback too, so a non-aliased header like ``Container_ID``
    # still matches its canonical snake_case name (``container_id``).
    key = col.strip().lower()
    return _ALIASES.get(key, key)


def _normalize_columns(df: pl.DataFrame) -> pl.DataFrame:
    rename = {col: _canonical_column(col) for col in df.columns}
    normalized = list(rename.values())
    dupes = {n for n in normalized if normalized.count(n) > 1}
    if dupes:
        raise ValueError(f"Columns map to the same name after normalization: {sorted(dupes)}")
    return df.rename(rename)


class IncompletePlateTable(ValueError):
    """A table declares placement with only one of the two required columns."""


def parse_sample_table(data: bytes, filename: str, *, as_vials: bool = False) -> ParsedSamples:
    """Parse uploaded ``data`` (named ``filename``) into a normalized sample table.

    Args:
        data: Raw uploaded file bytes.
        filename: Original file name; its extension selects the reader (.csv/.xlsx).
        as_vials: Explicitly ignore placement columns.

    Returns:
        A :class:`ParsedSamples` with the normalized ``DataFrame`` (only the
        canonical schema columns) and the inferred ``mode`` — ``"plate"`` when both
        ``plate_id`` and ``grid_position`` are present, otherwise ``"vial"``.

    Raises:
        ValueError: unreadable file, unsupported extension, missing required
            columns, non-integer ID columns, or duplicate ``sample_id``.
    """
    df = _normalize_columns(_read_frame(data, filename))
    present = set(df.columns)

    placement = {"plate_id", "grid_position"}
    if not as_vials and len(placement & present) == 1:
        missing_column = next(iter(placement - present))
        raise IncompletePlateTable(f"This looks like a plate table but is missing {missing_column}.")
    mode: Literal["vial", "plate"] = "plate" if not as_vials and placement <= present else "vial"
    required = _PLATE_REQUIRED if mode == "plate" else _VIAL_REQUIRED
    if missing := required - present:
        raise ValueError(f"{mode.capitalize()} table is missing required column(s): {sorted(missing)}")

    # Keep only the canonical columns for the mode (drop unknown extras so they are
    # not forwarded as unexpected kwargs downstream).
    keep = [c for c in (_PLATE_COLUMNS if mode == "plate" else _VIAL_COLUMNS) if c in present]
    df = df.select(keep)

    # The builder's plate path requires a `tray` column; default it to null so the
    # start-tray parameter can supply it.
    if mode == "plate":
        tray = pl.col("tray").cast(pl.String).str.strip_chars().replace("", None) if "tray" in present else pl.lit(None)
        df = df.with_columns(tray.alias("tray"))

    df = _cast_int_columns(df)

    if df["sample_id"].is_duplicated().any():
        dupes = df.filter(pl.col("sample_id").is_duplicated())["sample_id"].unique().to_list()
        raise ValueError(f"Duplicate sample_id values are not allowed: {sorted(dupes)}")

    return ParsedSamples(df=df, mode=mode)


def _cast_int_columns(df: pl.DataFrame) -> pl.DataFrame:
    for col in (c for c in _INT_COLUMNS if c in df.columns):
        try:
            df = df.with_columns(pl.col(col).cast(pl.Int64, strict=True))
        except pl.exceptions.InvalidOperationError as exc:
            raise ValueError(f"Column {col!r} must contain whole numbers: {exc}") from exc
    return df
