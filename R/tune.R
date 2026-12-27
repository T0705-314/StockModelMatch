# Optional re-estimation. It is independent of the frozen paper results.
# Select variables inside each expanding training window; never rank on the held-out rows.
importance_order <- function(model, x, y, seed) {
  set.seed(seed)
  imp <- train_one(model, x, y, x[1:2, , drop = FALSE], params$temporal, TRUE)$importance
  stopifnot(setequal(names(imp), names(x)), all(is.finite(imp)))
  # Negative permutation scores do not contribute to cumulative importance.
  weight <- sort(pmax(imp, 0), decreasing = TRUE)
  if (sum(weight) == 0) weight[] <- 1
  share <- weight / sum(weight)
  count <- max(2L, which(cumsum(share) >= .95)[1L])
  data.frame(feature = names(share), share = as.vector(share),
             cumulative = cumsum(as.vector(share)), selected = seq_along(share) <= count)
}

parameter_grid <- function(model) {
  switch(model,
    RF = expand.grid(trees = seq(100L, 500L, 100L), nodes = seq(5L, 30L, 5L)),
    XGB = expand.grid(eta = c(.01, .05, .1, .3), depth = c(3L, 6L, 9L),
                      subsample = c(.8, 1), columns = c(.8, 1), child = c(1, 3, 5)),
    LR = expand.grid(alpha = seq(0, 1, .1), lambda = 10^seq(-4, -1, length.out = 10))
  )
}

# Dedicated time-ordered evaluation. The outer test starts at observation 441.
# Sample 440's label is observed on day 441, hence the last training row is 439.
expanding_folds <- function(sample, outer) {
  last <- max(outer$train)
  width <- 40L
  lapply(seq(last - width * 5L + 1L, last, by = width), function(first) {
    fold <- time_split(sample, sample$day[first], sample$day[first + width - 1L])
    stopifnot(all(fold$test %in% outer$train))
    fold
  })
}

tune_index <- function(sample = NULL, out = "results/tuning", grids = NULL) {
  require_packages(c("TTR", "zoo", "randomForest", "xgboost", "glmnet"))
  if (is.null(sample)) sample <- prepare(bars("399808.SZ"))
  stopifnot(length(sample$day) == 550L)
  outer <- time_split(sample, sample$day[441])
  folds <- expanding_folds(sample, outer)
  final <- list()
  for (model in models) {
    grid <- if (is.null(grids)) parameter_grid(model) else grids[[model]]
    message(model, ": ", nrow(grid), " settings x ", length(folds), " time folds")
    scores <- matrix(NA_real_, nrow(grid), length(folds))
    for (j in seq_along(folds)) {
      tr <- folds[[j]]$train
      va <- folds[[j]]$test
      ranking <- importance_order(model, sample$x[tr, ], sample$y[tr], 1000 + j)
      cols <- ranking$feature[ranking$selected]
      for (g in seq_len(nrow(grid))) {
        cfg <- modifyList(params$temporal, as.list(grid[g, , drop = FALSE]))
        set.seed(123 + j)
        fit <- train_one(model, sample$x[tr, cols], sample$y[tr], sample$x[va, cols], cfg)
        scores[g, j] <- metrics(sample$y[va], fit$prob)[["accuracy"]]
      }
    }
    cv <- data.frame(grid, scores, mean_accuracy = rowMeans(scores))
    colnames(cv)[ncol(grid) + seq_along(folds)] <- paste0("fold_", seq_along(folds))
    best <- which.max(cv$mean_accuracy)
    cv$chosen <- seq_len(nrow(cv)) == best
    write_table(cv, file.path(out, paste0(model, "_grid.csv")))
    tr <- outer$train
    te <- outer$test
    ranking <- importance_order(model, sample$x[tr, ], sample$y[tr], 123)
    write_table(ranking, file.path(out, paste0(model, "_importance.csv")))
    for (variant in c("base", "tuned")) {
      cols <- names(sample$x)
      cfg <- params$temporal
      if (variant == "tuned") {
        cols <- ranking$feature[ranking$selected]
        cfg <- modifyList(cfg, as.list(grid[best, , drop = FALSE]))
      }
      set.seed(123)
      fit <- train_one(model, sample$x[tr, cols], sample$y[tr], sample$x[te, cols], cfg)
      final[[paste(model, variant)]] <- data.frame(
        model = model, variant = variant, features = length(cols), n_train = length(tr),
        n_test = length(te), t(metrics(sample$y[te], fit$prob)), row.names = NULL)
    }
  }
  result <- do.call(rbind, final)
  write_table(result, file.path(out, "index.csv"))
  invisible(result)
}
