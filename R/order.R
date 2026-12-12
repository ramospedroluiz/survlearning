#' Compare the ordering given by a score and a predicted event probability
#'
#' @param object A fit or tuned model with survival predictions.
#' @param newdata Assessment data, including the observed time and event indicator.
#' @param times Distinct evaluation horizons, in the units of the response.
#' @param censoring_data Optional reference sample for marginal censoring weights.
#'   The default is the training sample. Use newdata explicitly to estimate
#'   the censoring distribution in the assessment population.
#' @param censoring_model Alternatively, a model from \code{\link{surv_censor_fit}()}.
#' @param min_g Minimum supported censoring survival, as in \code{\link{surv_evaluate}()}.
#' @details At each time, cases have an observed event by that time and
#'   controls are still under observation strictly beyond it. Both rankings use the
#'   same inverse censoring weights as the time-dependent AUC in \code{\link{surv_evaluate}()}. The censoring model must be
#'   appropriate for the assessment population, with independent censoring
#'   (given the modeled predictors for conditional weights) and positive support.
#'   The first AUC uses the usual risk score. The second uses one minus the
#'   predicted survival at the requested time. Neither is a calibration measure.
#'
#'   A case ranked above a control earns one unit of credit, a tie earns half
#'   and the reverse order earns zero. Gain and loss are the weighted means
#'   of the positive and negative parts (both reported as nonnegative) of
#'   the change in credit. They are not counts of people or independent pairs.
#'   A small difference can hide large changes in both directions.
#' @return A data frame with time, numbers of cases and controls, the two
#'   AUCs (auc_score and auc_probability), gain, loss, difference (probability
#'   minus score, equal to gain minus loss), and status. A supported horizon without
#'   pairs has missing estimates and status 'no_pairs'. For MTLR, auc_restricted also gives the AUC
#'   of the negative area under the survival curve up to the horizon using
#'   the fitted integration grid with the horizon inserted. It is missing
#'   for other methods, whose native scores need not be areas.
#' @examples
#' d <- survival::veteran
#' fit <- surv_fit(Surv(time, status) ~ age + karno, d[1:90, ], "cox")
#' surv_order(fit, d[91:137, ], times = c(30, 90))
#' @export
surv_order <- function(object, newdata, times, censoring_data = NULL,
    censoring_model = NULL, min_g = .05) {
  object <- .evaluation_object(object)
  # Request both predictions and the exact same IPC weights as surv_evaluate.
  a <- .evaluation_setup(object, newdata, c("auc", "brier"), times,
    censoring_data = censoring_data, censoring_model = censoring_model, min_g = min_g)
  rows <- lapply(seq_along(times), function(j) {
    t <- times[j]
    case <- a$y[, 2L] == 1 & a$y[, 1L] <= t
    control <- a$y[, 1L] > t
    w <- numeric(length(case))
    w[case] <- 1 / a$g_event[case]
    g <- if (is.matrix(a$g_time)) a$g_time[control, j] else a$g_time[j]
    if (any(control)) w[control] <- 1 / g
    row <- surv_order_pairs(a$risk, 1 - a$probabilities[, j], case, w)
    row$auc_restricted <- NA_real_
    if (identical(object$method, "mtlr") && row$status == "ok") {
      grid <- c(object$risk_grid[object$risk_grid < t], t)
      S <- .evaluation_probabilities(object, newdata, grid)
      mid <- (S[, -1L, drop = FALSE] + S[, -ncol(S), drop = FALSE]) / 2
      restricted <- -drop(mid %*% diff(grid))
      row$auc_restricted <- .evaluation_auc(restricted[case], restricted[control],
        w[case], w[control])
    }
    data.frame(time = t, row)
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' Compare two orderings from any prediction software
#'
#' @param score Numeric risk scores. Larger scores indicate greater risk.
#' @param probability Predicted event probabilities at a common horizon.
#' @param case Logical or 0/1 indicator of case status at this horizon.
#' @param weights Nonnegative individual weights in the same row order.
#'   Equal weights are appropriate for completely observed status. With
#'   censoring, supply suitable inverse censoring weights and give unknown
#'   outcomes zero weight (case may be missing for these rows). Pair weights
#'   are the products of case and control weights. No weights are estimated.
#' @details The calculation sorts the predictions and accumulates weighted
#'   counts. It takes O(n log n) time and O(n) memory. Supply finite predictions
#'   for every row. Predictions and weights must refer to the same individuals.
#' @return One row as in \code{\link{surv_order}()}, without time and auc_restricted.
#'   Counts exclude zero weights. Ties receive half credit.
#' @examples
#' surv_order_pairs(c(1, 1, 2), c(.8, .4, .2), c(1, 0, 0))
#' @export
surv_order_pairs <- function(score, probability, case, weights = NULL) {
  n <- length(case)
  if (is.null(weights)) weights <- rep(1, n)
  valid <- function(x) is.numeric(x) && length(x) == n &&
    (is.null(dim(x)) || (is.matrix(x) && ncol(x) == 1L)) && all(is.finite(x))
  if (!n || !valid(weights) || any(weights < 0) || !valid(score) ||
      !valid(probability) || any(probability < 0 | probability > 1)) {
    stop("Supply aligned finite scores, probabilities in [0, 1] and nonnegative weights.",
      call. = FALSE)
  }
  keep <- as.vector(weights) > 0
  if ((!is.logical(case) && !is.numeric(case)) || !is.null(dim(case)) ||
      any(!case[keep] %in% 0:1)) {
    stop("'case' must be 0 or 1 for every positive weight.", call. = FALSE)
  }
  y <- as.logical(case[keep])
  out <- data.frame(cases = sum(y), controls = sum(!y), auc_score = NA_real_,
    auc_probability = NA_real_, gain = NA_real_, loss = NA_real_,
    difference = NA_real_, status = "no_pairs")
  if (!any(y) || !any(!y)) return(out)
  s <- score[keep]
  p <- probability[keep]
  w <- weights[keep]
  for (i in list(y, !y)) {
    v <- w[i] / max(w[i])
    w[i] <- v / sum(v)
  }
  out$auc_score <- .evaluation_auc(s[y], s[!y], w[y], w[!y])
  out$auc_probability <- .evaluation_auc(p[y], p[!y], w[y], w[!y])
  # Half the sum of two dominance counts gives full credit for reversals,
  # half for a tie in just one ordering and zero for ties in both.
  r <- match(p, sort(unique(p)))
  out$gain <- (.order_mass(s, r, y, w, TRUE) + .order_mass(s, r, y, w, FALSE)) / 2
  out$difference <- out$auc_probability - out$auc_score
  out$loss <- max(0, out$gain - out$difference)
  out$status <- "ok"
  out
}

# Sweep from high to low score. A Fenwick tree sums control weights below
# each case probability. Include equal scores OR equal probabilities, never both.
.order_mass <- function(s, r, y, w, equal_score) {
  idx <- order(-s, if (equal_score) y else !y)
  m <- max(r)
  tree <- numeric(m)
  total <- 0
  for (i in idx) {
    j <- r[i]
    if (y[i]) {
      if (equal_score) j <- j - 1L
      while (j > 0L) {
        total <- total + w[i] * tree[j]
        j <- j - bitwAnd(j, -j)
      }
    } else {
      while (j <= m) {
        tree[j] <- tree[j] + w[i]
        j <- j + bitwAnd(j, -j)
      }
    }
  }
  total
}
