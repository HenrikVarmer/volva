# volva

> Instantly forecast any **(date, value)** time series — trend, seasonality and
> an uncertainty band, in a few lines. NumPy-only.

<p>
<a href="https://github.com/HenrikVarmer/volva/actions/workflows/tests.yaml"><img src="https://github.com/HenrikVarmer/volva/actions/workflows/tests.yaml/badge.svg" alt="tests"></a>
<img src="https://img.shields.io/badge/python-%E2%89%A5%203.9-3776AB?logo=python&logoColor=white" alt="Python ≥ 3.9">
<img src="https://img.shields.io/badge/license-MIT-green" alt="MIT">
</p>

`volva` fits a linear **trend** plus additive **seasonality** (weekly for daily
data, monthly for monthly data) and projects it forward with a 95% band that
widens with the horizon. Rows sharing a date are summed. It's the engine behind
the in-browser tool at **[henrikvarmer.github.io/volva](https://henrikvarmer.github.io/volva/)**.

## Install

```bash
pip install -e ".[test]"
```

## Usage

```python
from volva import forecast

dates  = ["2023-01-01", "2023-01-02", ...]
values = [200, 214, ...]

fc = forecast(dates, values, horizon=90)      # 90 steps ahead
for p in fc.points:
    print(p.date, round(p.yhat, 1), round(p.lower, 1), round(p.upper, 1))

fc.to_rows()      # [{"ds": "...", "yhat": ..., "yhat_lower": ..., "yhat_upper": ...}, ...]
```

From a CSV (comma, semicolon or tab; header optional):

```python
from volva import read_series, Volva

dates, values = read_series("sales.csv")
fc = Volva().fit(dates, values).forecast(horizon=30)
```

`forecast()` also returns the fitted `slope_per_step`, detected `freq_days`,
`seasonal_period` and residual `sigma`.

## API

| Object | Purpose |
|--------|---------|
| `forecast(dates, values, horizon, seasonal_period=…, interval=…)` | One-shot forecast → `Forecast` |
| `Volva().fit(dates, values).forecast(horizon)` | Fit once, forecast many horizons |
| `read_series(path_or_text)` | Read a `(date, value)` CSV |
| `Forecast`, `ForecastPoint` | Result types (`.to_rows()` for export) |

## Note on method

This is a fast, transparent classical forecaster (trend + seasonal indices +
residual interval) — not Prophet/ARIMA. It's ideal for a quick, explainable
projection. The original **R/Shiny** app (Prophet-powered) lives at
**[HenrikVarmer/volva-R](https://github.com/HenrikVarmer/volva-R)**.

## License

MIT © Henrik Varmer
