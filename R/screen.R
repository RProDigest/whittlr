#' Screen many models at once
#'
#' `LazyClassifier` and `LazyRegressor` cross-validate every suitable model of
#' 'sklearnR', with its default settings, on the same folds. Use the result to
#' choose two or three models to tune, not to pick a winner: a model that comes
#' fifth with default settings can come first once tuned.
#'
#' @section Construction:
#' `LazyClassifier$new(cv = 5, scoring = NULL, sort_by = NULL, models = NULL,
#' exclude = NULL, preprocess = "auto", time_limit = 60, max_rows = 5000,
#' random_state = NULL, n_jobs = NULL, verbose = FALSE)`
#'
#' `LazyRegressor$new(...)` with the same arguments.
#'
#' * `cv`: number of folds, or a splitter from 'sklearnR'. A number gives
#'   shuffled folds, stratified for classifiers, or [sklearnR::GroupKFold] when
#'   `$fit()` is given `groups`. For data in time order use
#'   [sklearnR::TimeSeriesSplit].
#' * `scoring`: what to measure, as in [sklearnR::cross_validate()]: names, or a
#'   named list of names and functions, where larger is better. The default is
#'   balanced accuracy, accuracy, macro F1 and ROC AUC for classifiers, and R
#'   squared and RMSE for regressors.
#' * `sort_by`: the metric that ranks the models; by default the first one.
#' * `models`: names of the models to try. The default is every classifier or
#'   regressor that can be built without arguments.
#' * `exclude`: names of models to leave out.
#' * `preprocess`: `"auto"` fills gaps and standardises numeric columns, and
#'   fills gaps in text columns and one-hot encodes them. `NULL` does nothing. Or
#'   give a transformer from 'sklearnR'. It is fitted inside every fold.
#' * `time_limit`: seconds allowed for each model. R can only stop a model
#'   between steps of R code, so a long compiled step can overrun.
#' * `max_rows`: with more rows than this, screen a random sample of them, in
#'   their original order. `NULL` uses every row.
#' * `random_state`: optional whole number that fixes the folds, the sample and
#'   the models that use random numbers.
#' * `n_jobs`: models to run at the same time, in forked processes. `NULL` is
#'   one; `-1` uses every core. On Windows it is always one.
#' * `verbose`: whether to print each model as it starts.
#'
#' @section Methods:
#' `$fit(X, y, groups = NULL)` screens the models and returns the object, for
#' [leaderboard()], [shortlist()] and [holdout_scores()]. `groups` gives the
#' group of each row, such as a site, whose rows must stay in one fold.
#'
#' @section Fitted attributes:
#' * `scores_`: one row per model with the mean and standard deviation of every
#'   metric, the baseline included;
#' * `fold_scores_`: one row per model and fold;
#' * `failures_`: the models that could not be scored, and why;
#' * `baseline_`: the name of the baseline.
#'
#' @format NULL
#' @usage NULL
#' @name lazy
#' @examples
#' screen <- LazyClassifier$new(
#'   models = c("GaussianNB", "LinearDiscriminantAnalysis"), random_state = 1
#' )
#' screen$fit(iris[1:4], iris$Species)
#' leaderboard(screen)
#'
#' # whole plants are held out, not single measurements of a plant
#' LazyRegressor$new(cv = 4, models = c("Ridge", "KNeighborsRegressor"))$
#'   fit(CO2[c("Type", "Treatment", "conc")], CO2$uptake, groups = CO2$Plant)
NULL

#' @rdname lazy
#' @format NULL
#' @usage NULL
#' @export
LazyClassifier <- list(new = function(cv = 5, scoring = NULL, sort_by = NULL,
                                      models = NULL, exclude = NULL,
                                      preprocess = "auto", time_limit = 60,
                                      max_rows = 5000, random_state = NULL,
                                      n_jobs = NULL, verbose = FALSE) {
  new_screen("LazyClassifier", "classifier", list(
    cv = cv, scoring = scoring, sort_by = sort_by, models = models,
    exclude = exclude, preprocess = preprocess, time_limit = time_limit,
    max_rows = max_rows, random_state = random_state, n_jobs = n_jobs,
    verbose = verbose))
})

#' @rdname lazy
#' @format NULL
#' @usage NULL
#' @export
LazyRegressor <- list(new = function(cv = 5, scoring = NULL, sort_by = NULL,
                                     models = NULL, exclude = NULL,
                                     preprocess = "auto", time_limit = 60,
                                     max_rows = 5000, random_state = NULL,
                                     n_jobs = NULL, verbose = FALSE) {
  new_screen("LazyRegressor", "regressor", list(
    cv = cv, scoring = scoring, sort_by = sort_by, models = models,
    exclude = exclude, preprocess = preprocess, time_limit = time_limit,
    max_rows = max_rows, random_state = random_state, n_jobs = n_jobs,
    verbose = verbose))
})

new_screen <- function(name, kind, params) {
  check_params(params)
  candidates <- candidate_models(kind, params$models, params$exclude)
  obj <- structure(new.env(parent = emptyenv()), class = "shortlist_screen")
  obj$name <- name
  obj$kind <- kind
  obj$params <- params
  obj$baseline_ <- if (kind == "classifier") "DummyClassifier" else
    "DummyRegressor"
  obj$fit <- function(X, y, groups = NULL) {
    data <- screen_data(X, y, groups, kind)
    sampled <- sample_rows(data, params$max_rows, params$random_state, kind)
    metrics <- choose_metrics(params$scoring, kind, sampled$y)
    sort_by <- params$sort_by %||% names(metrics$scorers)[1]
    if (!sort_by %in% names(metrics$scorers)) {
      stop("sort_by must be one of: ",
           paste(names(metrics$scorers), collapse = ", "), call. = FALSE)
    }
    folds <- fixed_folds(sampled, params$cv, kind, params$random_state)
    steps <- preprocessing(params$preprocess, sampled$X)
    names <- union(obj$baseline_, candidates)
    results <- run_models(names, function(name) {
      if (params$verbose) message("Screening ", name)
      screen_one(name, steps, sampled, folds, metrics$scorers, params)
    }, params$n_jobs)
    names(results) <- names
    failed <- vapply(results, function(r) !is.null(r$error), NA)
    if (failed[[obj$baseline_]]) {
      stop("The baseline could not be scored: ",
           results[[obj$baseline_]]$error, call. = FALSE)
    }
    obj$data_ <- data
    obj$steps_ <- steps
    obj$metrics_ <- metrics
    obj$sort_by_ <- sort_by
    obj$n_rows_ <- c(used = nrow(sampled$X), given = nrow(data$X))
    obj$n_splits_ <- length(folds$split())
    obj$test_share_ <- mean(vapply(folds$split(), function(f) {
      length(f$test) / length(f$train)
    }, 0))
    obj$fold_scores_ <- bind_rows(lapply(results[!failed], `[[`, "folds"))
    obj$scores_ <- summarise_scores(results[!failed], metrics, sort_by)
    obj$failures_ <- data.frame(
      model = names[failed],
      reason = vapply(results[failed], `[[`, "", "error", USE.NAMES = FALSE))
    invisible(obj)
  }
  obj
}

is_flag <- function(x) is.logical(x) && length(x) == 1 && !is.na(x)

is_positive <- function(x) {
  is.numeric(x) && length(x) == 1 && !is.na(x) && x > 0
}

check_params <- function(params) {
  if (!is_flag(params$verbose)) {
    stop("verbose must be TRUE or FALSE", call. = FALSE)
  }
  for (name in c("time_limit", "max_rows")) {
    if (!is.null(params[[name]]) && !is_positive(params[[name]])) {
      stop(name, " must be NULL or a positive number", call. = FALSE)
    }
  }
  n_jobs <- params$n_jobs
  if (!is.null(n_jobs) && !identical(as.numeric(n_jobs), -1) &&
      !(is_positive(n_jobs) && n_jobs == floor(n_jobs))) {
    stop("n_jobs must be NULL, a positive whole number or -1", call. = FALSE)
  }
}

# Models that can be built without arguments and suit one response
candidate_models <- function(kind, models, exclude) {
  known <- sklearnR::all_estimators(kind)
  unknown <- setdiff(c(models, exclude), names(known))
  if (length(unknown)) {
    stop("Not a ", kind, " of sklearnR: ", paste(unknown, collapse = ", "),
         call. = FALSE)
  }
  ready <- vapply(known, function(m) {
    !inherits(try(m$new(), silent = TRUE), "try-error")
  }, NA)
  if (any(!ready[models])) {
    stop("These models need arguments, so they cannot be screened: ",
         paste(models[!ready[models]], collapse = ", "), call. = FALSE)
  }
  # several responses, or exactly one feature
  special <- c(grep("^MultiTask", names(known), value = TRUE),
               "IsotonicRegression")
  setdiff(models %||% setdiff(names(known)[ready], special), exclude)
}

# Input ------------------------------------------------------------------------

screen_data <- function(X, y, groups, kind) {
  X <- as.data.frame(X, stringsAsFactors = FALSE)
  for (j in seq_along(X)) if (is.logical(X[[j]])) X[[j]] <- as.numeric(X[[j]])
  if (is.data.frame(y) && ncol(y) == 1) y <- y[[1]]
  if (!is.atomic(y) || !is.null(dim(y)) || length(y) != nrow(X) || anyNA(y)) {
    stop("y must hold one complete value per row of X", call. = FALSE)
  }
  if (kind == "regressor" && !is.numeric(y)) {
    stop("LazyRegressor needs a numeric y; use LazyClassifier for classes",
         call. = FALSE)
  }
  if (kind == "classifier" && is.numeric(y) && length(unique(y)) > 20 &&
      length(unique(y)) > nrow(X) / 10) {
    stop("y has ", length(unique(y)), " distinct numbers; use LazyRegressor, ",
         "or make y a factor if these are classes", call. = FALSE)
  }
  if (!is.null(groups) && (length(groups) != nrow(X) || anyNA(groups))) {
    stop("groups must hold one complete value per row of X", call. = FALSE)
  }
  list(X = X, y = if (is.factor(y)) droplevels(y) else y, groups = groups)
}

# A random sample in the original order, so that time splits still make sense
sample_rows <- function(data, max_rows, seed, kind) {
  n <- nrow(data$X)
  if (is.null(max_rows) || n <= max_rows) return(data)
  message("Screening a random sample of ", max_rows, " of ", n, " rows. Use ",
          "max_rows = NULL for all of them.")
  cv <- sklearnR::train_test_split(
    data.frame(row = seq_len(n)), rep(0, n), test_size = as.integer(max_rows),
    random_state = seed)
  rows <- sort(cv$X_test$row)
  y <- data$y[rows]
  list(X = data$X[rows, , drop = FALSE],
       y = if (is.factor(y)) droplevels(y) else y, groups = data$groups[rows])
}

# The folds, worked out once so that every model sees the same ones
fixed_folds <- function(data, cv, kind, seed) {
  if (is.numeric(cv)) {
    cv <- if (!is.null(data$groups)) {
      sklearnR::GroupKFold$new(cv)
    } else if (kind == "classifier") {
      sklearnR::StratifiedKFold$new(cv, shuffle = TRUE, random_state = seed)
    } else {
      sklearnR::KFold$new(cv, shuffle = TRUE, random_state = seed)
    }
  }
  if (!is.list(cv) || !is.function(cv$split)) {
    stop("cv must be a number of folds or a splitter", call. = FALSE)
  }
  folds <- if (is.null(data$groups)) cv$split(data$X, data$y) else
    cv$split(data$X, data$y, data$groups)
  list(split = function(...) folds)
}

preprocessing <- function(preprocess, X) {
  if (is.null(preprocess)) return(NULL)
  if (!identical(preprocess, "auto")) {
    if (!is.environment(preprocess) || !is.function(preprocess$fit_transform)) {
      stop("preprocess must be \"auto\", NULL or a transformer", call. = FALSE)
    }
    return(preprocess)
  }
  numeric <- names(X)[vapply(X, is.numeric, NA)]
  text <- names(X)[vapply(X, function(v) is.character(v) || is.factor(v), NA)]
  other <- setdiff(names(X), c(numeric, text))
  if (length(other)) {
    stop("These columns are neither numbers nor text, so convert or drop ",
         "them: ", paste(other, collapse = ", "), call. = FALSE)
  }
  steps <- list()
  if (length(numeric)) {
    steps <- c(steps, list(list("num", sklearnR::Pipeline$new(list(
      impute = sklearnR::SimpleImputer$new(),
      scale = sklearnR::StandardScaler$new())), numeric)))
  }
  if (length(text)) {
    steps <- c(steps, list(list("cat", sklearnR::Pipeline$new(list(
      impute = sklearnR::SimpleImputer$new(strategy = "constant"),
      encode = sklearnR::OneHotEncoder$new(handle_unknown = "ignore"))), text)))
  }
  sklearnR::ColumnTransformer$new(steps, verbose_feature_names_out = FALSE,
                                  sparse_threshold = 0)
}

# Screening --------------------------------------------------------------------

build_model <- function(name, kind_steps, seed) {
  model <- sklearnR::all_estimators()[[name]]$new()
  if (!is.null(seed) && "random_state" %in% names(model$params)) {
    model$set_params(random_state = seed)
  }
  if (is.null(kind_steps)) return(sklearnR::Pipeline$new(list(model = model)))
  sklearnR::Pipeline$new(list(prep = kind_steps, model = model))
}

# Cross-validate one model. An error, or running out of time, ends only this
# model and is kept as the reason.
screen_one <- function(name, steps, data, folds, scorers, params) {
  warned <- character()
  limit <- params$time_limit %||% Inf
  run <- function() {
    setTimeLimit(elapsed = limit, transient = TRUE)
    on.exit(setTimeLimit(elapsed = Inf))
    sklearnR::cross_validate(build_model(name, steps, params$random_state),
                             data$X, data$y, cv = folds, scoring = scorers,
                             error_score = "raise")
  }
  out <- tryCatch(withCallingHandlers(run(), warning = function(w) {
    warned <<- c(warned, conditionMessage(w))
    invokeRestart("muffleWarning")
  }), error = function(e) {
    text <- conditionMessage(e)
    if (grepl("time limit", text, fixed = TRUE)) {
      text <- paste0("Took longer than ", limit, " seconds")
    }
    list(error = text)
  })
  if (!is.data.frame(out)) return(out)
  names(out) <- sub("^test_", "", names(out))
  list(folds = cbind(model = name, fold = seq_len(nrow(out)), out),
       warnings = length(warned))
}

run_models <- function(names, screen, n_jobs) {
  cores <- if (is.null(n_jobs)) 1 else if (n_jobs < 0) {
    max(1, parallel::detectCores(), na.rm = TRUE)
  } else n_jobs
  if (cores == 1 || .Platform$OS.type != "unix") return(lapply(names, screen))
  out <- parallel::mclapply(names, screen, mc.cores = cores,
                            mc.preschedule = FALSE)
  # a process that dies, for example for want of memory, returns no list
  lapply(out, function(r) {
    if (is.list(r)) r else list(error = "Its process stopped unexpectedly")
  })
}

bind_rows <- function(frames) {
  out <- do.call(rbind, frames)
  rownames(out) <- NULL
  out
}
