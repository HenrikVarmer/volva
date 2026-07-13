import datetime as dt

import numpy as np
import pytest

from volva import Volva, forecast, read_series


def _daily_series(n=540, slope=0.9):
    start = dt.date(2023, 1, 1)
    weekly = [0, 8, 12, 10, 14, 26, 20]
    dates, values = [], []
    for i in range(n):
        dates.append((start + dt.timedelta(days=i)).isoformat())
        values.append(200 + i * slope + weekly[i % 7] + 18 * np.sin(i / 30))
    return dates, values


def test_recovers_trend_and_weekly_seasonality():
    dates, values = _daily_series(slope=0.9)
    fc = forecast(dates, values, horizon=90)
    assert fc.freq_days == 1
    assert fc.seasonal_period == 7
    assert abs(fc.slope_per_step - 0.9) < 0.1        # trend recovered
    assert len(fc.points) == 90
    assert all(np.isfinite([p.yhat, p.lower, p.upper]).all() for p in fc.points)


def test_forecast_continues_upward_and_band_widens():
    dates, values = _daily_series(slope=1.0)
    fc = forecast(dates, values, horizon=60)
    assert fc.points[-1].yhat > values[-1]           # upward trend continues
    w0 = fc.points[0].upper - fc.points[0].lower
    wN = fc.points[-1].upper - fc.points[-1].lower
    assert wN > w0                                    # interval widens with horizon


def test_dates_spaced_by_frequency():
    dates, values = _daily_series(n=100)
    fc = forecast(dates, values, horizon=5)
    assert fc.points[0].date == dt.date.fromisoformat(dates[-1]) + dt.timedelta(days=1)
    assert fc.points[1].date - fc.points[0].date == dt.timedelta(days=1)


def test_duplicate_dates_are_summed():
    dates = ["2020-01-01", "2020-01-01", "2020-01-02", "2020-01-03", "2020-01-04"]
    values = [5, 5, 12, 9, 14]
    fc = forecast(dates, values, horizon=2)
    assert fc.history[0] == (dt.date(2020, 1, 1), 10.0)   # 5 + 5 summed


def test_monthly_series_detects_period():
    start = dt.date(2018, 1, 1)
    dates = [(start + dt.timedelta(days=30 * i)).isoformat() for i in range(36)]
    values = [100 + i + (10 if i % 12 in (5, 6, 7) else 0) for i in range(36)]
    fc = forecast(dates, values, horizon=6)
    assert fc.seasonal_period == 12
    assert len(fc.points) == 6


def test_read_series_and_forecast():
    csv = "ds,y\n2021-01-01;10\n2021-01-02;12\n2021-01-03;11\n2021-01-04;14\n"
    dates, values = read_series(csv)
    assert len(dates) == 4 and values[0] == 10.0
    fc = Volva().fit(dates, values).forecast(3)
    assert len(fc.points) == 3


def test_bad_input_raises():
    with pytest.raises(ValueError):
        forecast(["2020-01-01", "2020-01-02"], [1, 2], horizon=5)   # <3 points
    with pytest.raises(ValueError):
        forecast(*_daily_series(n=50), horizon=0)                    # bad horizon
