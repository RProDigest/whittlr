# shortlist <img src="man/figures/logo.png" align="right" height="139" alt="shortlist hex logo" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/RProDigest/shortlist/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/RProDigest/shortlist/actions/workflows/R-CMD-check.yaml)
[![License: GPL v3](https://img.shields.io/badge/License-GPLv3-blue.svg)](LICENSE.md)
<!-- badges: end -->

shortlist tries every suitable model of
[sklearnR](https://github.com/RProDigest/sklearnR) on your data and returns one
leaderboard. It is a first look: use it to choose two or three models to tune,
not to pick a winner.

It is inspired by the Python package
[Lazy Predict](https://github.com/shankarpandala/lazypredict), keeps its
`LazyClassifier` and `LazyRegressor` names, and needs no Python.

## Installation

```r
# install.packages("remotes")
remotes::install_github("RProDigest/shortlist")
```

## Screen, shortlist, tune, validate

```r
library(tidyverse)
library(sklearnR)
library(shortlist)

d <- iris |>
  select(-Species) |>
  train_test_split(iris$Species, test_size = 0.25, random_state = 42)

# screen: more than 30 classifiers on the same five folds
screen <- LazyClassifier$new(random_state = 42)
screen$fit(d$X_train, d$y_train)

leaderboard(screen) |>
  filter(near_best) |>
  arrange(seconds)

autoplot(screen)

# shortlist and tune
search <- GridSearchCV$new(
  shortlist(screen, n = 10)$LogisticRegression,
  list(model__C = c(0.1, 1, 10))
)
search$fit(d$X_train, d$y_train)

# validate, once, on rows that no step has seen
holdout_scores(screen, d$X_test, d$y_test, n = 3)
```

`LazyRegressor` does the same for a numeric response.

## What it does for you

- **The same folds for every model**, with the spread over folds as well as the
  mean.
- **A baseline that ignores the features.** `gain` shows how far each model is
  above it.
- **No false winners.** `near_best` marks the models that are not clearly behind
  the best one.
- **No leaks between related rows.** Give `groups` to keep a site, patient or
  plant in one fold, or `cv = TimeSeriesSplit$new(5)` for data in time order.
- **Mixed data.** Gaps are filled, numbers standardised and text one-hot encoded,
  inside every fold.
- **One bad model does not stop the rest.** Errors and models over `time_limit`
  are listed in `$failures_`.
- **Large data.** Above `max_rows` a random sample is screened.

## Good to know

- Models run with their default settings, so a model in fifth place may win once
  tuned.
- The best of many scores is a little too good. Keep a holdout and use
  `holdout_scores()` once.
- R can only stop a model between steps of R code, so a long compiled step can
  overrun `time_limit`.
- There is no forecasting. For that see
  [fable](https://fable.tidyverts.org/) or
  [modeltime](https://business-science.github.io/modeltime/).

## Licence

GPL-3. shortlist is an independent project and is not affiliated with Lazy
Predict or scikit-learn.
