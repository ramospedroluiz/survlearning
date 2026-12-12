# A bootstrap draw samples subjects, not folds. Allocate each distinct subject
# once, balancing the number of unique subjects in each event stratum.
.stability_folds <- function(index, status, folds) {
  id <- unique(index)
  if (length(id) < folds) stop("Too few distinct subjects for the requested folds.")
  assignment <- integer(length(id))
  offset <- 0L
  for (s in c(0, 1)) {
    j <- which(status[id] == s)
    if (!length(j)) next
    assignment[j[sample.int(length(j))]] <- (seq_along(j) - 1L + offset) %% folds + 1L
    offset <- offset + length(j)
  }
  assignment[match(index, id)]
}

.stability_measure <- function(fit, valid, time, metrics, min_g) {
  need <- intersect(metrics, c("harrell", "auc", "brier"))
  if ("auc_probability" %in% metrics) need <- union(need, "brier")
  a <- .evaluation_setup(fit, valid, need,
    if (any(need != "harrell")) time else NULL, min_g = min_g)
  tab <- a$calculate(seq_len(nrow(valid)))
  values <- stats::setNames(tab$estimate, tab$metric)
  if ("auc_probability" %in% metrics) {
    i <- a$y[, 2] == 1 & a$y[, 1] <= time
    j <- a$y[, 1] > time
    p <- 1 - a$probabilities[, 1]
    values["auc_probability"] <- .evaluation_auc(p[i], p[j], 1 / a$g_event[i])
  }
  if (any(!is.finite(values[metrics]))) stop("Undefined validation metric. Check events, controls and follow-up.")
  values[metrics]
}

.stability_draw <- function(seed, ctx) {
  .with_seed(seed, {
    index <- sample.int(nrow(ctx$data), replace = TRUE)
    d <- ctx$data[index, , drop = FALSE]
    splits <- replicate(ctx$repeats, .stability_folds(index, ctx$status, ctx$folds))
    seeds <- sample.int(.Machine$integer.max, ctx$folds * ctx$repeats + 1L)
    ids <- names(ctx$methods)
    score <- matrix(0, length(ids), length(ctx$metrics), dimnames = list(ids, ctx$metrics))
    fit_one <- function(id, train, seed) {
      .resample_fit(ctx$formula, train, ctx$methods[[id]], ctx$params[[id]], seed, ctx$impute)
    }
    for (r in seq_len(ctx$repeats)) for (k in seq_len(ctx$folds)) {
      test <- splits[, r] == k
      train <- d[!test, , drop = FALSE]
      valid <- d[test, , drop = FALSE]
      for (id in ids) {
        value <- tryCatch({
          fit <- fit_one(id, train, seeds[(r - 1L) * ctx$folds + k])
          .stability_measure(fit, valid, ctx$time, ctx$metrics, ctx$min_g)
        }, error = function(e) stop(id, ", repeat ", r, ", fold ", k, ": ", conditionMessage(e)))
        score[id, ] <- score[id, ] + value
      }
    }
    score <- score / (ctx$folds * ctx$repeats)
    utility <- score
    if ("brier" %in% ctx$metrics) utility[, "brier"] <- -score[, "brier"]
    best <- apply(utility, 2L, which.max)
    tied <- colSums(sweep(utility, 2L, apply(utility, 2L, max), "==")) > 1L
    selected <- stats::setNames(ids[best], ctx$metrics)
    winners <- unique(selected)
    p <- matrix(NA_real_, nrow(ctx$newdata), length(winners), dimnames = list(NULL, winners))
    for (id in winners) {
      fit <- fit_one(id, d, seeds[length(seeds)])
      p[, id] <- 1 - .evaluation_probabilities(fit, ctx$newdata, ctx$time)[, 1]
    }
    list(seed = seed, selected = selected, tied = tied, cv = score, risk = p)
  })
}
