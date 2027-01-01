quick <- c("GaussianNB", "LinearDiscriminantAnalysis", "RidgeClassifier")
flowers <- iris[1:4]
species <- iris$Species

test_that("every suitable classifier is tried and failures are explained", {
  screen <- LazyClassifier$new(cv = 3, random_state = 1,
                               exclude = "GaussianProcessClassifier")
  screen$fit(flowers, species)
  board <- leaderboard(screen)
  expect_gt(nrow(board), 20)
  expect_true("DummyClassifier" %in% board$model)
  expect_false("GaussianProcessClassifier" %in%
                 c(board$model, screen$failures_$model))
  expect_false("VotingClassifier" %in% c(board$model, screen$failures_$model))
  expect_match(screen$failures_$reason[screen$failures_$model ==
                                         "MultinomialNB"], "non-negative")
  expect_false(is.unsorted(-board$balanced_accuracy))
  expect_equal(board$gain[board$model == "DummyClassifier"], 0)
  expect_false(board$near_best[board$model == "DummyClassifier"])
  expect_true(board$near_best[1])
  expect_true(is.na(board$roc_auc[board$model == "RidgeClassifier"]))
})

test_that("scores are those of sklearnR on the same folds", {
  screen <- LazyClassifier$new(cv = 4, models = quick, random_state = 7)
  screen$fit(flowers, species)
  cv <- sklearnR::StratifiedKFold$new(4, shuffle = TRUE, random_state = 7)
  pipe <- sklearnR::Pipeline$new(list(sklearnR::StandardScaler$new(),
                                      sklearnR::GaussianNB$new()))
  direct <- sklearnR::cross_validate(
    pipe, flowers, species, cv = cv,
    scoring = c("balanced_accuracy", "roc_auc_ovr"))
  mine <- screen$fold_scores_[screen$fold_scores_$model == "GaussianNB", ]
  expect_equal(mine$balanced_accuracy, direct$test_balanced_accuracy)
  expect_equal(mine$roc_auc, direct$test_roc_auc_ovr)
  row <- leaderboard(screen, sd = TRUE)
  row <- row[row$model == "GaussianNB", ]
  expect_equal(row$accuracy, mean(mine$accuracy))
  expect_equal(row$accuracy_sd, stats::sd(mine$accuracy))
  again <- LazyClassifier$new(cv = 4, models = quick, random_state = 7)
  expect_equal(again$fit(flowers, species)$fold_scores_$accuracy,
               screen$fold_scores_$accuracy)
})

test_that("regressors are ranked by R squared and RMSE is positive", {
  models <- c("Ridge", "Lasso", "KNeighborsRegressor")
  screen <- LazyRegressor$new(models = models, random_state = 1)
  screen$fit(mtcars[-1], mtcars$mpg)
  board <- leaderboard(screen)
  expect_setequal(board$model, c(models, "DummyRegressor"))
  expect_true(all(board$rmse > 0))
  expect_false(is.unsorted(-board$r2))
  by_error <- LazyRegressor$new(models = models, sort_by = "rmse",
                                random_state = 1)$fit(mtcars[-1], mtcars$mpg)
  board <- leaderboard(by_error)
  expect_false(is.unsorted(board$rmse))
  expect_true(all(board$gain[board$model != "DummyRegressor"] > 0))
  expect_identical(names(shortlist(by_error, 1)), board$model[1])
  own <- LazyRegressor$new(
    models = "Ridge", random_state = 1,
    scoring = list("r2", mae = function(m, X, y) -mean(abs(y - m$predict(X)))))
  expect_true(all(c("r2", "mae") %in%
                    names(leaderboard(own$fit(mtcars[-1], mtcars$mpg)))))
  expect_false(any(grepl("MultiTask|Isotonic",
                         shortlist:::candidate_models("regressor", NULL,
                                                         NULL))))
})

test_that("gaps, text and logical columns are prepared inside the folds", {
  X <- data.frame(size = c(1:58, NA, NA), kind = rep(c("a", "b", NA), 20),
                  level = factor(rep(c("x", "y"), 30)), on = rep(c(TRUE, FALSE),
                                                                 30))
  y <- rep(c("yes", "no"), 30)
  screen <- LazyClassifier$new(cv = 3, models = quick, random_state = 1)
  screen$fit(X, y)
  expect_identical(nrow(screen$failures_), 0L)
  expect_equal(max(leaderboard(screen)$accuracy), 1)
  X$when <- as.Date("2026-01-01") + 1:60
  expect_error(screen$fit(X, y), "convert or drop them: when")
  raw <- LazyClassifier$new(cv = 3, models = quick, preprocess = NULL)
  expect_s3_class(leaderboard(raw$fit(flowers, species)), "data.frame")
  expect_error(raw$fit(X[c("size", "on")], y), NA)
  expect_gt(nrow(raw$failures_), 0)
  given <- LazyClassifier$new(cv = 3, models = quick, random_state = 1,
                              preprocess = sklearnR::PCA$new(2))
  expect_length(shortlist(given$fit(flowers, species), 1)[[1]]$steps_, 2)
  expect_error(LazyClassifier$new(preprocess = "scale")$fit(flowers, species),
               "preprocess must be")
})

test_that("groups and time order are respected", {
  seen <- list()
  spy <- function(model, X, y) {
    seen[[length(seen) + 1]] <<- X$id
    0
  }
  X <- data.frame(id = rep(1:12, each = 5), x = sin(1:60))
  y <- cos(1:60)
  screen <- LazyRegressor$new(cv = 4, models = "Ridge", scoring = spy)
  screen$fit(X, y, groups = X$id)
  # a group is never split between two folds
  folds <- seen[1:4]
  expect_length(Reduce(intersect, folds), 0)
  expect_equal(sum(vapply(folds, function(i) length(unique(i)), 0)), 12)
  seen <- list()
  cv <- sklearnR::TimeSeriesSplit$new(3)
  LazyRegressor$new(cv = cv, models = "Ridge", scoring = spy)$fit(X, y)
  expect_identical(vapply(seen[1:3], min, 0L), c(4L, 7L, 10L))
  expect_error(screen$fit(X, y, groups = 1:3), "groups must")
})

test_that("large data are sampled and slow models stopped", {
  X <- data.frame(a = sin(1:400), b = cos(1:400))
  y <- rep(c("p", "q"), 200)
  screen <- LazyClassifier$new(models = "GaussianNB", max_rows = 100,
                               random_state = 1)
  expect_message(screen$fit(X, y), "sample of 100 of 400 rows")
  expect_identical(screen$n_rows_, c(used = 100L, given = 400L))
  expect_output(print(screen), "a sample of 400")
  expect_length(shortlist(screen, 1)$GaussianNB$predict(X), 400)
  expect_silent(LazyClassifier$new(models = "GaussianNB", max_rows = NULL)$
                  fit(X, y))
  skip_on_cran()
  slow <- LazyClassifier$new(models = c("GaussianProcessClassifier",
                                        "GaussianNB"), time_limit = 0.5, random_state = 1)
  slow$fit(X, y)
  expect_match(slow$failures_$reason, "Took longer than 0.5 seconds")
  expect_true("GaussianNB" %in% leaderboard(slow)$model)
})

test_that("models can be screened in parallel", {
  skip_on_os("windows")
  run <- function(n) {
    LazyClassifier$new(models = quick, random_state = 3, n_jobs = n)$
      fit(flowers, species)$fold_scores_$accuracy
  }
  expect_equal(run(2), run(NULL))
})

test_that("top models can be tuned and judged on held-out rows", {
  d <- sklearnR::train_test_split(flowers, species, random_state = 4)
  models <- c("LogisticRegression", "GaussianNB", "RidgeClassifier")
  screen <- LazyClassifier$new(models = models, random_state = 1)
  screen$fit(d$X_train, d$y_train)
  best <- shortlist(screen, 2)
  expect_length(best, 2)
  expect_identical(names(best), leaderboard(screen)$model[1:2])
  expect_length(shortlist(screen, 99), 3)
  search <- sklearnR::GridSearchCV$new(
    shortlist(screen, 3)$LogisticRegression, list(model__C = c(0.1, 1)),
    cv = 3)
  expect_gt(search$fit(d$X_train, d$y_train)$best_score_, 0.8)
  held <- holdout_scores(screen, d$X_test, d$y_test, n = 2)
  expect_identical(held$model, c(names(best), "DummyClassifier"))
  p <- best[[1]]$predict(d$X_test)
  expect_equal(held$accuracy[1], sklearnR::accuracy_score(d$y_test, p))
  expect_equal(held$balanced_accuracy[1],
               sklearnR::balanced_accuracy_score(d$y_test, p))
  expect_error(holdout_scores(screen, d$X_test[1:2], d$y_test), "same columns")
  cars <- LazyRegressor$new(models = "Ridge", random_state = 1)
  cars$fit(mtcars[1:24, -1], mtcars$mpg[1:24])
  held <- holdout_scores(cars, mtcars[25:32, -1], mtcars$mpg[25:32])
  p <- shortlist(cars, 1)$Ridge$predict(mtcars[25:32, -1])
  expect_equal(held$rmse[1], sqrt(mean((mtcars$mpg[25:32] - p)^2)))
})

test_that("near_best needs a clear gap", {
  folds <- data.frame(model = rep(c("best", "noisy", "behind"), each = 4),
                      s = c(.9, .8, .9, .8, .8, .9, .9, .78, .7, .6, .7, .6))
  close <- function(name) shortlist:::close_to(folds, name, "best", "s",
                                                   1 / 3)
  expect_true(close("best"))
  expect_true(close("noisy"))
  expect_false(close("behind"))
})

test_that("two classes, plots and printing work", {
  two <- iris[51:150, ]
  screen <- LazyClassifier$new(models = quick, random_state = 1)
  expect_output(print(screen), "not fitted")
  screen$fit(two[1:4], two$Species)
  # decision scores give ROC AUC for two classes
  expect_false(anyNA(leaderboard(screen)$roc_auc))
  expect_output(print(screen), "3 models on 5 folds of 100 rows")
  expect_identical(nrow(leaderboard(screen, n = 2)), 2L)
  skip_if_not_installed("ggplot2")
  expect_s3_class(ggplot2::autoplot(screen), "ggplot")
})

test_that("mistakes are explained", {
  expect_error(LazyClassifier$new(models = "Ridge"), "Not a classifier")
  expect_error(LazyClassifier$new(models = "VotingClassifier"),
               "need arguments")
  expect_error(LazyClassifier$new(time_limit = -1), "time_limit")
  expect_error(LazyClassifier$new(n_jobs = 0), "n_jobs")
  expect_error(LazyClassifier$new(verbose = NA), "verbose")
  expect_error(leaderboard(LazyClassifier$new()), "Call fit first")
  expect_error(leaderboard(iris), "must be a LazyClassifier")
  expect_error(LazyRegressor$new()$fit(flowers, species), "numeric y")
  expect_error(LazyClassifier$new()$fit(mtcars[-1], mtcars$mpg),
               "use LazyRegressor")
  expect_error(LazyClassifier$new()$fit(flowers, species[-1]), "one complete")
  one <- LazyClassifier$new(models = quick, sort_by = "speed")
  expect_error(one$fit(flowers, species), "sort_by must be one of")
  expect_error(LazyClassifier$new(models = quick, cv = "five")$
                 fit(flowers, species), "cv must be")
  screen <- LazyClassifier$new(models = quick)$fit(flowers, species)
  expect_error(shortlist(screen, 0), "positive whole number")
})
