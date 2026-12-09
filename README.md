# data science lab

this repo is my scratchpad for data science experiments: stats, time series, econometrics, and a bit of ml.
i prototype here, keep notes, and learn libraries properly.
if something turns into a clean, reusable project, it will move into its own dedicated repo.

## current focus: scipy + statsmodels study tools

building small cli-style tools to learn scipy and statsmodels(then scikit-learn and pytorch).
the running notes live in docs/.

- [docs index](docs/)
- [0.1 regression diagnostics engine (statsmodels)](docs/0.1-regression-diagnostics-engine.md)
- [0.2 distribution fitting engine (scipy)](docs/0.2-distribution-fitting-engine.md)
- [0.3 time series diagnostics and forecasting (statsmodels.tsa)](docs/0.3-time-series-diagnostics-forecasting.md)
- [0.4 resampling and power simulation lab (scipy + numpy)](docs/0.4-resampling-power-simulation.md)
- [0.5 optimization trace harness (scipy optimize)](docs/0.5-optimization-trace-harness.md)
- [0.6 linear algebra stability explorer (scipy linalg / sparse)](docs/0.6-linear-algebra-stability.md)
- [0.7 model evaluation and calibration playground (scikit-learn)](docs/0.7-evaluation-calibration.md)
- [0.8 autograd and numerical stability lab (pytorch)](docs/0.8-autograd-numerical-stability.md)

## what's here

- r scripts and a shiny dashboard
- python notebooks and small utilities
- generated outputs go under outputs/ (ignored by default)
- local datasets go under data/ (ignored by default)

## python notebooks

- [instructor effectiveness modeling](python/instructor_effectiveness.ipynb): normalizes 2,000 edtech batch records into a 3nf sqlite database, decomposes instructor vs course variance and pca structure, derives outcome-based effectiveness tiers via 1d k-means, and predicts tiers from leak-free engagement/consistency features using regularized logistic regression and tree baselines.

## older work (mostly r)

- retail demand forecasting and inventory planning (arima)
- sentiment analysis on product reviews (afinn)
- sales data eda and correlation analysis
- probability distribution simulation (clt, lln, goodness-of-fit)
- estimation demos (sampling and density visualizations)
- hypothesis testing on amazon reviews (assumptions checks, t-test vs wilcoxon)

## running

- r: run scripts in the r folder, or run the shiny app
- python: one environment for everything (notebooks included):

  ```bash
  uv venv --python 3.12 .venv
  uv pip install -r requirements.txt
  ```

  then pick `.venv` as the interpreter / notebook kernel. `ruff check` and
  `ruff format` use the settings in `ruff.toml`.

## data sources

- academics/TSA_F lab 9 dataset: https://fred.stlouisfed.org/series/CPIAUCSL
