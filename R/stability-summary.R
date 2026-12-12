.stability_weights <- function(y, time, min_g) {
  g <- .evaluation_censoring(y)
  .evaluation_followup(time, g$max_time, "external")
  i <- y[, 2] == 1 & y[, 1] <= time
  j <- y[, 1] > time
  if (!any(i) || !any(j)) stop("External assessment needs cases and controls at the horizon.")
  ge <- .evaluation_g(g, y[i, 1], left = TRUE)
  gt <- .evaluation_g(g, time)
  .evaluation_g_support(c(ge, gt), min_g)
  w <- numeric(nrow(y))
  w[i] <- 1 / ge
  w[j] <- 1 / gt
  list(case = i, control = j, w = w)
}

# Rows are fixed profiles; columns are independent draws of the entire rule.
# Dividing by B (including singleton groups) gives an exact finite-sample identity.
.stability_parts <- function(p, labels) {
  mu <- rowMeans(p)
  within <- between <- numeric(nrow(p))
  for (j in split(seq_along(labels), labels)) {
    block <- p[, j, drop = FALSE]
    center <- rowMeans(block)
    within <- within + rowSums((block - center)^2)
    between <- between + length(j) * (center - mu)^2
  }
  within <- within / ncol(p)
  between <- between / ncol(p)
  q <- t(apply(p, 1L, stats::quantile, probs = c(.025, .975), names = FALSE))
  data.frame(row = seq_len(nrow(p)), mean = mu, lower = q[, 1], upper = q[, 2],
    sd = sqrt(within + between), within = within, between = between, row.names = NULL)
}

.stability_external <- function(p, parts, a, metric) {
  i <- a$case
  j <- a$control
  w <- a$w
  bs <- colMeans(w * (p - as.numeric(i))^2)
  auc <- apply(p, 2L, function(x) .evaluation_auc(x[i], x[j], w[i], w[j]))
  list(performance = data.frame(metric = metric, draw = seq_along(bs), brier = bs,
         auc_probability = auc),
       external = data.frame(metric = metric, mean_brier = mean(bs),
         brier_average_prediction = mean(w * (parts$mean - i)^2),
         within = mean(w * parts$within), between = mean(w * parts$between),
         mean_auc_probability = mean(auc)))
}

.stability_summary <- function(draws, ids, metrics, assessment = NULL) {
  B <- length(draws)
  bind <- function(field) do.call(rbind, lapply(draws, "[[", field))
  choices <- bind("selected")
  ties <- bind("tied")
  cv <- array(unlist(lapply(draws, "[[", "cv"), use.names = FALSE),
    c(length(ids), length(metrics), B), dimnames = list(ids, metrics, NULL))
  risks <- stats::setNames(lapply(metrics, function(k) {
    do.call(cbind, lapply(draws, function(d) d$risk[, d$selected[[k]]]))
  }), metrics)
  rows <- lapply(metrics, function(k) {
    labels <- choices[, k]
    count <- tabulate(match(labels, ids), nbins = length(ids))
    f <- count / B
    p <- risks[[k]]
    parts <- .stability_parts(p, labels)
    total <- sum(parts$within + parts$between)
    out <- list(selection = data.frame(metric = k, candidate = ids, count = count,
                  frequency = f, mcse = sqrt(f * (1 - f) / B)),
                individual = data.frame(metric = k, parts),
                stability = data.frame(metric = k, winners = sum(count > 0), ties = sum(ties[, k]),
                  median_sd = stats::median(parts$sd), rms_sd = sqrt(total / nrow(p)),
                  between_share = if (total > 0) sum(parts$between) / total else NA_real_,
                  permutation_share = if (total > 0) (sum(count > 0) - 1) / (B - 1) else NA_real_))
    if (!is.null(assessment)) out <- c(out, .stability_external(p, parts, assessment, k))
    out
  })
  agreement <- if (length(metrics) > 1L) {
    do.call(rbind, utils::combn(metrics, 2L, function(pair) {
      a <- pair[1]
      b <- pair[2]
      different <- choices[, a] != choices[, b]
      delta <- risks[[a]] - risks[[b]]
      data.frame(first = a, second = b, disagreement = mean(different),
        mcse = sqrt(mean(different) * mean(!different) / B),
        rms_difference = sqrt(mean(delta^2)),
        rms_if_different = if (any(different)) sqrt(mean(delta[, different]^2)) else NA_real_)
    }, simplify = FALSE))
  }
  tables <- lapply(names(rows[[1L]]), function(key) do.call(rbind, lapply(rows, "[[", key)))
  names(tables) <- names(rows[[1L]])
  c(tables, list(agreement = agreement, choices = choices, ties = ties, cv = cv, risks = risks))
}

#' @rdname surv_stability
#' @param x A result from surv_stability.
#' @param ... Additional graphical arguments for plot. Ignored by print.
#' @export
print.survlearning_stability <- function(x, ...) {
  cat("Bootstrap selection stability:", nrow(x$choices), "draws at time", x$settings$times, "\n")
  print(x$selection, row.names = FALSE)
  print(x$stability, row.names = FALSE)
  if (!is.null(x$external)) print(x$external, row.names = FALSE)
  invisible(x)
}

#' @rdname surv_stability
#' @param y Unused.
#' @param type Plot selection frequencies, risk distributions for one profile,
#'   or within and between variances averaged over profiles.
#' @param row Position of a profile in newdata for type = "risk".
#' @export
plot.survlearning_stability <- function(x, y = NULL,
    type = c("selection", "risk", "variance"), row = 1L, ...) {
  type <- match.arg(type)
  if (type == "risk") {
    .integer_scalar(row, "row", 1L)
    if (row > nrow(x$risks[[1L]])) stop("Row is outside newdata.")
    graphics::boxplot(lapply(x$risks, function(p) p[row, ]), ylab = "Predicted event probability", ...)
  } else if (type == "selection") {
    z <- x$selection
    mat <- matrix(z$frequency, ncol = length(x$risks),
      dimnames = list(unique(z$candidate), names(x$risks)))
    graphics::barplot(t(mat), beside = TRUE, legend.text = TRUE, ylab = "Selection frequency", ...)
  } else {
    mat <- vapply(names(x$risks), function(k) {
      colMeans(x$individual[x$individual$metric == k, c("within", "between")])
    }, numeric(2))
    graphics::barplot(mat, legend.text = TRUE, ylab = "Mean risk variance", ...)
  }
  invisible(x)
}
