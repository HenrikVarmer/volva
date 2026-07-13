"""Small CSV helper for (date, value) series — no pandas required."""

from __future__ import annotations

import csv as _csv
import io as _io
from typing import Iterable

__all__ = ["read_series"]


def _looks_numeric(s: str) -> bool:
    try:
        float(s)
        return True
    except (TypeError, ValueError):
        return False


def read_series(source, *, delimiter: str | None = None) -> tuple[list, list]:
    """Read a two-column (date, value) series from a CSV path, file or string.

    Auto-detects the delimiter (``,`` ``;`` or tab) and skips a header row.
    Returns ``(dates, values)`` as parallel lists.
    """
    if hasattr(source, "read"):
        text = source.read()
    elif isinstance(source, str) and ("\n" in source or "," in source or ";" in source):
        text = source                      # raw CSV text
    else:
        with open(source, "r", encoding="utf-8-sig") as fh:
            text = fh.read()

    lines = [ln for ln in text.splitlines() if ln.strip()]
    if not lines:
        return [], []
    if delimiter is None:
        # detect from a data line (more reliable than the header)
        sample = lines[1] if len(lines) > 1 else lines[0]
        delimiter = max([",", ";", "\t"], key=sample.count)

    reader = list(_csv.reader(lines, delimiter=delimiter))
    start = 0
    if reader and not _looks_numeric(reader[0][1] if len(reader[0]) > 1 else ""):
        start = 1                          # header

    dates, values = [], []
    for row in reader[start:]:
        if len(row) < 2 or not _looks_numeric(row[1]):
            continue
        dates.append(row[0].strip())
        values.append(float(row[1]))
    return dates, values
