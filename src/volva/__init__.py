"""volva — instantly forecast any (date, value) time series.

    from volva import forecast

    fc = forecast(dates, values, horizon=90)   # 90 steps ahead
    for p in fc.points:
        print(p.date, p.yhat, p.lower, p.upper)

Trend + seasonality + uncertainty band, NumPy-only. Python successor to the
R/Shiny app; the browser tool at henrikvarmer.github.io/volva uses the same
method.
"""

from __future__ import annotations

from .forecast import Forecast, ForecastPoint, Volva, forecast
from .io import read_series

__version__ = "0.1.0"

__all__ = ["forecast", "Volva", "Forecast", "ForecastPoint", "read_series", "__version__"]
