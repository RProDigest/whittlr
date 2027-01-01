#' The results of a screen
#'
#' `leaderboard()` ranks the models. `near_best` marks the best one and those
#' that are not clearly behind it, so choose among them by speed or simplicity.
#' A model is clearly behind when its gap to the best, fold by fold, is
#' significant at the 5% level in Nadeau and Bengio's corrected t-test, which
#' allows for folds sharing training rows. It is a guide, not proof: many models
#' are compared at once. `gain` is how far a model is above the baseline, which
#' ignores the features; a model at or below zero has learnt nothing useful.
#'
#' @references Nadeau, C. and Bengio, Y. (2003). Inference for the
#'   generalization error. *Machine Learning*, 52, 239-281.
#'
#' @param object A fitted `LazyClassifier` or `LazyRegressor`.
#' @param n Number of models to return, from the top. `NULL` returns all.
#' @param sd Whether to add the standard deviation over folds of every metric.
#' @return A data frame (a tibble when 'tibble' is installed) with `rank`,
#'   `model`, the metrics, `gain`, `near_best`, `seconds` (fitting and scoring
#'   over all folds) and `warnings` (how many the model gave). Errors such as
#'   RMSE are shown as they are, so there smaller is better. A metric that a
#'   model cannot give, such as ROC AUC without probabilities, is `NA`.
#' @export
#' @examples
#' screen <- LazyRegressor$new(
#'   models = c("Ridge", "Lasso", "RandomForestRegressor"), random_state = 1
#' )
#' screen$fit(mtcars[-1], mtcars$mpg)
#' leaderboard(screen)
#' leaderboard(screen, n = 1, sd = TRUE)
leaderboard <- function(object, n = NULL, sd = FALSE) {
  check_screen(object)
  s <- object$scores_
  by <- object$sort_by_
  better <- if (by %in% object$metrics_$flip) -1 else 1
  value <- better * s[[by]]
  ranked <- s$model != object$baseline_ & !is.na(value)
  out <- s
  out$gain <- value - value[s$model == object$baseline_]
  best <- if (any(ranked)) which(ranked)[which.max(value[ranked])]
  out$near_best <- ranked & vapply(s$model, function(name) {
    close_to(object$fold_scores_, name, s$model[best], by,
             object$test_share_)
  }, NA, USE.NAMES = FALSE)
  out$rank <- seq_len(nrow(out))
  shown <- names(object$metrics_$scorers)
  if (sd) shown <- as.vector(rbind(shown, paste0(shown, "_sd")))
  out <- out[c("rank", "model", shown, "gain", "near_best", "seconds",
               "warnings")]
  if (!is.null(n)) out <- utils::head(out, n)
  as_board(out)
}

# A tibble if that package is there, else the data frame
as_board <- function(d) {
  if (requireNamespace("tibble", quietly = TRUE)) tibble::as_tibble(d) else d
}

# Could the gap to the best model be chance? Scores in `folds` are always larger
# for better models; `test_share` is the test rows per training row.
close_to <- function(folds, name, best, by, test_share) {
  if (!length(best)) return(FALSE)
  gap <- folds[[by]][folds$model == best] - folds[[by]][folds$model == name]
  if (anyNA(gap)) return(FALSE)
  k <- length(gap)
  if (k < 2) return(mean(gap) <= 0)
  error <- stats::sd(gap) * sqrt(1 / k + test_share)
  mean(gap) <= stats::qt(0.95, k - 1) * error
}

#' The best models, fitted and ready to tune
#'
#' Fits the best models of a screen on all the rows given to `$fit()`, each as a
#' [sklearnR::Pipeline] with its preprocessing. In a pipeline the model is the
#' step `model`, so a grid for [sklearnR::GridSearchCV] has names such as
#' `model__C`.
#'
#' @inheritParams leaderboard
#' @param n Number of models. The baseline is never one of them.
#' @return A list of fitted pipelines, named after their models, best first.
#' @export
#' @examples
#' screen <- LazyClassifier$new(
#'   models = c("LogisticRegression", "GaussianNB"), random_state = 1
#' )
#' screen$fit(iris[1:4], iris$Species)
#' best <- shortlist(screen, n = 1)
#' names(best)
#'
#' search <- sklearnR::GridSearchCV$new(
#'   shortlist(screen, 2)$LogisticRegression,
#'   list(model__C = c(0.1, 1, 10)), cv = 3
#' )
#' search$fit(iris[1:4], iris$Species)$best_params_
shortlist <- function(object, n = 3) {
  check_screen(object)
  if (!is_positive(n) || n != floor(n)) {
    stop("n must be a positive whole number", call. = FALSE)
  }
  ranked <- setdiff(object$scores_$model[!is.na(object$scores_[[
    object$sort_by_]])], object$baseline_)
  names <- utils::head(ranked, n)
  stats::setNames(lapply(names, function(name) {
    build_model(name, object$steps_, object$params$random_state)$
      fit(object$data_$X, object$data_$y)
  }), names)
}

#' Score the best models on rows they have never seen
#'
#' The best of many cross-validated scores is a little too good, because it was
#' chosen for being the best. Keep some rows out of `$fit()` and use them here,
#' once, for an honest estimate.
#'
#' @inheritParams shortlist
#' @param X,y Features and target of the held-out rows.
#' @return A data frame (a tibble when 'tibble' is installed) with one row per
#'   model: the best `n` in the order of the leaderboard, then the baseline.
#' @export
#' @examples
#' d <- sklearnR::train_test_split(iris[1:4], iris$Species, random_state = 1)
#' screen <- LazyClassifier$new(
#'   models = c("GaussianNB", "KNeighborsClassifier"), random_state = 1
#' )
#' screen$fit(d$X_train, d$y_train)
#' holdout_scores(screen, d$X_test, d$y_test)
holdout_scores <- function(object, X, y, n = 3) {
  check_screen(object)
  data <- screen_data(X, y, NULL, object$kind)
  if (!identical(names(data$X), names(object$data_$X))) {
    stop("X must have the same columns as in fit", call. = FALSE)
  }
  models <- shortlist(object, n)
  models[[object$baseline_]] <- build_model(
    object$baseline_, object$steps_, object$params$random_state)$
    fit(object$data_$X, object$data_$y)
  out <- bind_rows(lapply(names(models), function(name) {
    # the held-out rows are the only fold, and the model is already fitted
    row <- data.frame(model = name)
    for (m in names(object$metrics_$scorers)) {
      scorer <- as_scorer(object$metrics_$scorers[[m]])
      sign <- if (m %in% object$metrics_$flip) -1 else 1
      row[[m]] <- sign * scorer(models[[name]], data$X, data$y)
    }
    row
  }))
  as_board(out)
}

# One of sklearnR's metrics by name, as a function of a fitted model. Going
# through cross_validate() with a model that does not refit keeps the
# definitions in one place.
as_scorer <- function(metric) {
  if (is.function(metric)) return(metric)
  function(model, X, y) {
    fitted <- new.env(parent = emptyenv())
    for (m in c("predict", "predict_proba", "decision_function", "score")) {
      if (is.function(model[[m]])) fitted[[m]] <- model[[m]]
    }
    fitted$classifier <- model$classifier
    fitted$fit <- function(X, y) fitted
    fitted$clone <- function() fitted
    rows <- seq_along(y)
    once <- list(split = function(X, y) list(list(train = rows, test = rows)))
    sklearnR::cross_val_score(fitted, X, y, cv = once, scoring = metric)
  }
}

check_screen <- function(object) {
  if (!inherits(object, "shortlist_screen")) {
    stop("object must be a LazyClassifier or LazyRegressor", call. = FALSE)
  }
  if (is.null(object$scores_)) stop("Call fit first", call. = FALSE)
}

#' @export
print.shortlist_screen <- function(x, ...) {
  if (is.null(x$scores_)) {
    cat(x$name, "(not fitted)\n")
    return(invisible(x))
  }
  n <- nrow(x$scores_) - 1
  cat(x$name, ": ", n, if (n == 1) " model" else " models", " on ",
      x$n_splits_, " folds of ", x$n_rows_[["used"]], " rows", sep = "")
  if (x$n_rows_[["used"]] < x$n_rows_[["given"]]) {
    cat(" (a sample of ", x$n_rows_[["given"]], ")", sep = "")
  }
  cat("\n")
  print(leaderboard(x, n = 5))
  if (nrow(x$failures_)) {
    cat(nrow(x$failures_), "not scored; see $failures_\n")
  }
  invisible(x)
}

#' Plot a leaderboard
#'
#' Mean scores with one standard error either side, for the models nearest the
#' top. The dashed line is the baseline. Needs the 'ggplot2' package.
#'
#' @inheritParams leaderboard
#' @param ... Not used.
#' @return A ggplot.
#' @exportS3Method ggplot2::autoplot
#' @examples
#' screen <- LazyClassifier$new(
#'   models = c("GaussianNB", "KNeighborsClassifier", "LogisticRegression")
#' )
#' screen$fit(iris[1:4], iris$Species)
#' if (requireNamespace("ggplot2", quietly = TRUE)) ggplot2::autoplot(screen)
autoplot.shortlist_screen <- function(object, n = 15, ...) {
  board <- as.data.frame(leaderboard(object, sd = TRUE))
  by <- object$sort_by_
  baseline <- board[[by]][board$model == object$baseline_]
  board <- utils::head(board[board$model != object$baseline_, ], n)
  board$model <- factor(board$model, levels = rev(board$model))
  error <- board[[paste0(by, "_sd")]] / sqrt(object$n_splits_)
  board$score <- board[[by]]
  board$low <- board$score - error
  board$high <- board$score + error
  aes <- ggplot2::aes(x = .data$score, y = .data$model,
                      colour = .data$near_best)
  ggplot2::ggplot(board, aes) +
    ggplot2::geom_vline(xintercept = baseline, linetype = "dashed") +
    ggplot2::geom_segment(ggplot2::aes(x = .data$low, xend = .data$high,
                                       yend = .data$model)) +
    ggplot2::geom_point(size = 2) +
    ggplot2::scale_colour_manual(
      values = c(`TRUE` = "#0072B2", `FALSE` = "grey55"),
      labels = c(`TRUE` = "Near the best", `FALSE` = "Behind"), name = NULL) +
    ggplot2::labs(x = by, y = NULL)
}
