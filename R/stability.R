#' Bootstrap stability of survival model selection and individual risk
#'
#' Repeat the complete selection procedure on bootstrap samples of development
#' subjects. Predict event probabilities for the same rows of newdata each time.
#'
#' @param formula,data Right-censored formula and development data, one independent
#'   subject per row. Use baseline predictors only.
#' @param newdata Fixed prediction profiles. Outcomes are only needed for
#'   evaluate = TRUE, which requires an independent assessment sample.
#' @param methods Character vector of native probability methods. To tune,
#'   give each configuration a unique name, e.g. c(small="rsf",large="rsf").
#' @param times One positive prediction horizon. Run separately for each horizon.
#' @param metrics Selection rules: "harrell" (alias "cindex"), "auc" (usual
#'   score), "auc_probability" (event probability), and "brier". Only Brier is
#'   minimized. The two AUCs use identical case and control weights.
#' @param params Named list of parameter lists indexed by configuration name
#'   (method name for unnamed methods), as in \code{\link{surv_fit}()}.
#' @param B Number of bootstrap samples. Increase this until Monte Carlo
#'   variation is acceptable. The example uses a small number for speed.
#' @param folds,repeats Number of folds and partitions in each bootstrap sample.
#' @param seed Nonnegative integer. The same draw seeds are used if B increases.
#' @param evaluate Also evaluate the selected predictions against outcomes in
#'   newdata after all selection. The external sample is held fixed.
#' @param impute Training-only imputation as in surv_fit.
#' @param min_g Minimum supported censoring survival for inverse weighting.
#' @param workers Number of local R processes. Parallel execution requires the
#'   same installed package on each worker. Consider memory and engine threads.
#' @param checkpoint Optional private directory for resumable per-draw records.
#'   These contain individual predictions. Reuse with unchanged data, settings
#'   and software; B and workers may change. Concurrent writers are rejected.
#' @param progress Print completed draw counts.
#' @details Copies of a subject stay together in each fold. Distinct sampled
#'   subjects are allocated by event indicator. Fold means have equal weight.
#'   All rules share the same fits. At an exact tie the first listed candidate
#'   wins. Each distinct winner is refitted once per draw. A failed draw stops
#'   the analysis rather than silently changing the candidate set.
#'
#'   The AUC is cumulative/dynamic. Marginal reverse Kaplan-Meier weights
#'   use the training fold for selection and newdata for external assessment.
#'   These require independent censoring and adequate follow-up. Different
#'   covariate-specific censoring mechanisms, clustered observations, repeated
#'   measures and competing events are not handled by this procedure.
#'
#'   Each risk variance uses divisor B. Within is the average squared deviation
#'   from the mean among draws selecting the same configuration. Between is
#'   the variance of those conditional means, weighted by selection frequency.
#'   This is descriptive, not a causal attribution to model selection. Small
#'   groups inflate the apparent between component. With K observed winners,
#'   random permutation of labels has expected between share (K-1)/(B-1)
#'   for nonconstant risks. Quantiles describe fitted predictions, not confidence
#'   limits for true risk. Variation includes folds and randomized fitting.
#'
#' @return A survlearning_stability object. selection contains counts, proportions
#'   and Monte Carlo standard errors; choices and ties give the draw-level decisions;
#'   cv contains mean validation scores. risks is a named list of newdata-by-B
#'   matrices. individual reports means, empirical quantiles, standard deviations
#'   and within/between variances. stability summarizes these over profiles;
#'   agreement compares pairs of selection rules. If evaluate is TRUE, external
#'   gives the mean external Brier score, Brier score of the average prediction
#'   and both weighted variance components (the last three sum to the first).
#'   performance gives external Brier and probability AUC by draw. These
#'   summaries are conditional on the observed samples. No model is deployed.
#' @examples
#' d <- survival::veteran
#' s <- surv_stability(Surv(time, status) ~ age + karno, d[1:100, ],
#'   d[101:105, ], methods = c("cox", "aft"), times = 30,
#'   folds = 2, B = 4, seed = 12)
#' s$selection
#' head(s$individual)
#' @export
surv_stability <- function(formula, data, newdata, methods = c("cox", "aft"),
    times, metrics = c("harrell", "auc", "auc_probability", "brier"),
    params = NULL, B = 100L, folds = 5L, repeats = 1L, seed = 1L,
    evaluate = FALSE, impute = "none", min_g = .05, workers = 1L,
    checkpoint = NULL, progress = FALSE) {
  .integer_scalar(B, "B", 2L)
  .integer_scalar(folds, "folds", 2L)
  .integer_scalar(repeats, "repeats", 1L)
  .integer_scalar(seed, "seed")
  .integer_scalar(workers, "workers", 1L)
  .evaluation_fraction(min_g, "min_g", inclusive = TRUE)
  .evaluation_times(times)
  if (length(times) != 1L || times <= 0) stop("Supply one positive prediction time.")
  for (flag in list(evaluate, progress)) {
    if (!is.logical(flag) || length(flag) != 1L || is.na(flag)) stop("Use TRUE or FALSE for evaluate and progress.")
  }
  if (!is.data.frame(newdata) || !nrow(newdata)) stop("Supply nonempty newdata.")
  impute <- match.arg(impute, c("none", "median"))
  if (!is.character(methods) || !length(methods) || anyNA(methods)) stop("Supply survival methods.")
  if (is.null(names(methods))) names(methods) <- methods
  ids <- names(methods)
  if (anyNA(ids) || any(!nzchar(ids)) || anyDuplicated(ids)) stop("Use unique configuration names.")
  engines <- vapply(methods, function(method) {
    spec <- .method_specs()[[.method(method)]]
    if (!"survival" %in% spec$predictions) stop(method, " cannot predict event probabilities.")
    spec$engine
  }, character(1))
  params <- .resample_method_lists(params, ids, "params")
  params <- stats::setNames(lapply(ids, function(id) {
    if (is.null(params[[id]])) list() else params[[id]]
  }), ids)
  if (!is.character(metrics) || !length(metrics) || anyNA(metrics)) stop("Supply selection metrics.")
  metrics[metrics == "cindex"] <- "harrell"
  metrics <- unname(metrics)
  if (anyDuplicated(metrics) || any(!metrics %in% c("harrell", "auc", "auc_probability", "brier"))) {
    stop("Choose distinct metrics from harrell, auc, auc_probability and brier.")
  }
  y <- .outcome(formula, data)
  if (folds > nrow(y)) stop("Use fewer folds than subjects.")
  .evaluation_followup(times, max(y[, 1]), "development")
  if (workers > 1L || !is.null(checkpoint)) formula <- .tune_portable_formula(formula, data)
  ctx <- list(formula = formula, data = data, newdata = newdata, status = y[, 2],
    methods = methods, params = params, metrics = metrics, time = times,
    folds = as.integer(folds), repeats = as.integer(repeats), impute = impute, min_g = min_g)
  assessment <- if (evaluate) .stability_weights(.outcome(formula, newdata), times, min_g)
  spec <- ctx
  spec$formula <- paste(deparse(formula, width.cutoff = 500L), collapse = "\n")
  state <- .checkpoint_open(checkpoint, list(stability = spec, seed = as.integer(seed)),
    unique(c("survlearning", "survival", engines)), TRUE)
  on.exit(.tune_unlock(state), add = TRUE)
  seeds <- .with_seed(seed, sample.int(.Machine$integer.max, B, replace = TRUE))
  draws <- .stability_run(ctx, seeds, workers, state, progress)
  out <- .stability_summary(draws, ids, metrics, assessment)
  out$settings <- list(methods = methods, params = params, times = times, B = B,
    folds = folds, repeats = repeats, seed = seed, seeds = seeds, impute = impute, min_g = min_g)
  structure(out, class = "survlearning_stability")
}

.stability_worker <- function(i, ctx, seeds) {
  tryCatch(.stability_draw(seeds[i], ctx), error = function(e)
    stop("Bootstrap draw ", i, " (seed ", seeds[i], "): ", conditionMessage(e), call. = FALSE))
}

.stability_run <- function(ctx, seeds, workers, state, progress) {
  B <- length(seeds)
  out <- vector("list", B)
  pending <- seq_len(B)
  if (!is.null(state)) {
    files <- file.path(state$path, sprintf("draw-%06d.rds", pending))
    for (i in which(file.exists(files))) {
      record <- readRDS(files[i])
      if (!identical(record$fingerprint, state$fingerprint) ||
          !identical(record$draw$seed, seeds[i]) ||
          !identical(record$hash, .tune_digest(record$draw))) stop("Invalid stability checkpoint: ", files[i])
      out[[i]] <- record$draw
    }
    pending <- which(!file.exists(files))
  }
  if (!length(pending)) return(out)
  workers <- min(workers, length(pending))
  if (workers > 1L) {
    cl <- parallel::makePSOCKcluster(workers, rscript_args = "--vanilla")
    on.exit(parallel::stopCluster(cl), add = TRUE)
    init <- .stability_init
    environment(init) <- baseenv()
    parallel::clusterCall(cl, init, .libPaths(), RNGkind(), getOption("contrasts"),
      as.character(utils::packageVersion("survlearning")))
  }
  for (first in seq.int(1L, length(pending), by = workers)) {
    batch <- pending[first:min(first + workers - 1L, length(pending))]
    out[batch] <- if (workers == 1L) lapply(batch, .stability_worker, ctx, seeds) else
      parallel::parLapply(cl, batch, .stability_worker, ctx, seeds)
    if (!is.null(state)) for (i in batch) {
      .tune_commit(list(fingerprint = state$fingerprint, draw = out[[i]],
        hash = .tune_digest(out[[i]])), files[i], state)
    }
    if (progress) message("Stability: ", B - length(pending) + first + length(batch) - 1L, "/", B)
  }
  out
}

.stability_init <- function(paths, kinds, contrasts, version) {
  .libPaths(paths)
  do.call(RNGkind, as.list(kinds))
  options(contrasts = contrasts)
  if (as.character(utils::packageVersion("survlearning")) != version) stop("Worker package version mismatch.")
  TRUE
}
