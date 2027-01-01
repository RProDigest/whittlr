# Every scorer returns one number where larger is better; `flip` marks errors
# that the leaderboard shows with their sign turned back (smaller is better).
choose_metrics <- function(scoring, kind, y) {
  if (is.null(scoring)) {
    if (kind == "regressor") {
      return(list(scorers = list(r2 = "r2",
                                 rmse = "neg_root_mean_squared_error"),
                  flip = "rmse"))
    }
    auc <- if (length(unique(y)) > 2) "roc_auc_ovr" else "roc_auc"
    return(list(scorers = list(
      balanced_accuracy = "balanced_accuracy", accuracy = "accuracy",
      f1_macro = "f1_macro", roc_auc = if_available(auc)), flip = character()))
  }
  if (is.function(scoring)) scoring <- list(score = scoring)
  if (!(is.character(scoring) || is.list(scoring)) || !length(scoring)) {
    stop("scoring must be NULL, a function, metric names or a named list",
         call. = FALSE)
  }
  given <- names(scoring) %||% character(length(scoring))
  scoring <- as.list(scoring)
  for (i in which(!nzchar(given))) {
    if (!is.character(scoring[[i]])) {
      stop("Name every function in scoring", call. = FALSE)
    }
    given[i] <- scoring[[i]]
  }
  if (anyDuplicated(given)) {
    stop("Names in scoring must be unique", call. = FALSE)
  }
  names(scoring) <- given
  list(scorers = scoring, flip = character())
}

# ROC AUC for the models that give probabilities or decision scores, NA for
# the others, which would otherwise count as failures
if_available <- function(auc) {
  function(model, X, y) {
    ranks <- is.function(model$predict_proba) ||
      (auc == "roc_auc" && is.function(model$decision_function))
    if (!ranks) return(NA_real_)
    score <- if (auc == "roc_auc" && is.function(model$decision_function)) {
      model$decision_function(X)
    } else {
      p <- tryCatch(model$predict_proba(X), error = function(e) {
        # such as SVC, which needs probability = TRUE
        if (grepl("predict_proba|robabilit", conditionMessage(e))) NULL else
          stop(e)
      })
      if (is.null(p)) return(NA_real_)
      if (auc == "roc_auc") p[, 2] else p
    }
    sklearnR::roc_auc_score(y, score, multi_class = "ovr")
  }
}

summarise_scores <- function(results, metrics, sort_by) {
  out <- bind_rows(lapply(results, function(r) {
    f <- r$folds
    row <- data.frame(model = f$model[1])
    for (m in names(metrics$scorers)) {
      sign <- if (m %in% metrics$flip) -1 else 1
      row[[m]] <- sign * mean(f[[m]])
      row[[paste0(m, "_sd")]] <- stats::sd(f[[m]])
    }
    row$seconds <- sum(f$fit_time + f$score_time)
    row$warnings <- r$warnings
    row
  }))
  sign <- if (sort_by %in% metrics$flip) 1 else -1
  out <- out[order(sign * out[[sort_by]], out$seconds), ]
  rownames(out) <- NULL
  out
}
