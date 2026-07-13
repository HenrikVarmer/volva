"""Forecast a (date, value) time series with trend + seasonality + intervals.

A lightweight, dependency-light forecaster (NumPy only): it fits a linear trend,
adds additive seasonal indices (weekly for daily data, monthly for monthly
data), and returns a point forecast with a 95% uncertainty band that widens with
the horizon. This is the engine behind the ``volva`` tool.
"""

from __future__ import annotations

import datetime as _dt
from dataclasses import dataclass, field
from typing import Optional, Sequence

import numpy as np

__all__ = ["forecast", "Forecast", "ForecastPoint", "Volva"]

_Z = {0.80: 1.2816, 0.90: 1.6449, 0.95: 1.9600, 0.99: 2.5758}


def _to_ordinal(d) -> int:
    if isinstance(d, (_dt.date, _dt.datetime)):
        return d.toordinal()
    if isinstance(d, str):
        return _dt.date.fromisoformat(d[:10]).toordinal()
    raise TypeError(f"unsupported date value: {d!r}")


@dataclass
class ForecastPoint:
    date: _dt.date
    yhat: float
    lower: float
    upper: float


@dataclass
class Forecast:
    points: list[ForecastPoint]
    freq_days: int
    seasonal_period: int
    slope_per_step: float
    sigma: float
    n: int
    history: list = field(default_factory=list)

    def to_rows(self) -> list[dict]:
        return [{"ds": p.date.isoformat(), "yhat": p.yhat,
                 "yhat_lower": p.lower, "yhat_upper": p.upper} for p in self.points]


def _aggregate(dates, values):
    """Sum values sharing a date; return sorted (ordinals, values)."""
    agg: dict = {}
    for d, v in zip(dates, values):
        o = _to_ordinal(d)
        agg[o] = agg.get(o, 0.0) + float(v)
    ords = np.array(sorted(agg), dtype=float)
    vals = np.array([agg[int(o)] for o in ords], dtype=float)
    return ords, vals


def forecast(dates: Sequence, values: Sequence, horizon: int,
             *, seasonal_period: Optional[int] = None, interval: float = 0.95) -> Forecast:
    """Forecast ``horizon`` steps ahead.

    Parameters
    ----------
    dates, values:
        Parallel sequences; dates are ISO strings or ``date``/``datetime``.
        Rows sharing a date are summed.
    horizon:
        Number of future steps to project.
    seasonal_period:
        Override the auto-detected period (7 for daily, 12 for monthly).
    interval:
        Confidence level for the band (0.80 / 0.90 / 0.95 / 0.99).
    """
    if horizon < 1:
        raise ValueError("horizon must be >= 1")
    ords, y = _aggregate(dates, values)
    n = len(y)
    if n < 3:
        raise ValueError("need at least 3 distinct dates to forecast")

    # median spacing -> frequency
    step = int(np.median(np.diff(ords))) or 1

    # detect seasonal period from spacing unless overridden
    if seasonal_period is None:
        if step == 1:
            seasonal_period = 7          # daily -> weekly
        elif 27 <= step <= 31:
            seasonal_period = 12         # monthly -> yearly
        else:
            seasonal_period = 0
    period = seasonal_period

    # linear trend on the index
    x = np.arange(n, dtype=float)
    A = np.vstack([x, np.ones(n)]).T
    slope, intercept = np.linalg.lstsq(A, y, rcond=None)[0]
    trend = intercept + slope * x

    # additive, centered seasonal indices
    seas = np.zeros(max(period, 1))
    if period:
        resid = y - trend
        for k in range(period):
            mask = (x.astype(int) % period) == k
            seas[k] = resid[mask].mean() if mask.any() else 0.0
        seas -= seas.mean()

    fitted = trend + (seas[x.astype(int) % period] if period else 0.0)
    dof = max(1, n - 2)
    sigma = float(np.sqrt(np.sum((y - fitted) ** 2) / dof))
    z = _Z.get(round(interval, 2), 1.96)

    last_ord = int(ords[-1])
    pts = []
    for j in range(1, horizon + 1):
        i = n - 1 + j
        yhat = intercept + slope * i + (seas[i % period] if period else 0.0)
        band = z * sigma * np.sqrt(1 + j / n)
        d = _dt.date.fromordinal(last_ord + j * step)
        pts.append(ForecastPoint(d, float(yhat), float(yhat - band), float(yhat + band)))

    hist = [(_dt.date.fromordinal(int(o)), float(v)) for o, v in zip(ords, y)]
    return Forecast(points=pts, freq_days=step, seasonal_period=period,
                    slope_per_step=float(slope), sigma=sigma, n=n, history=hist)


class Volva:
    """Fit once, forecast many horizons."""

    def __init__(self, *, seasonal_period: Optional[int] = None, interval: float = 0.95):
        self.seasonal_period = seasonal_period
        self.interval = interval
        self._dates = None
        self._values = None

    def fit(self, dates: Sequence, values: Sequence) -> "Volva":
        self._dates, self._values = list(dates), list(values)
        return self

    def forecast(self, horizon: int) -> Forecast:
        if self._dates is None:
            raise RuntimeError("call fit() before forecast()")
        return forecast(self._dates, self._values, horizon,
                        seasonal_period=self.seasonal_period, interval=self.interval)
