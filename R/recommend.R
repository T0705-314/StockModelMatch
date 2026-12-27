# Summaries of the raw price/volume history, independent of model scores.
profile_stock <- function(x) {
  stopifnot(nrow(x) >= 10L, length(unique(x$ts_code)) == 1L)
  centered <- x$close - mean(x$close)
  second <- mean(centered^2)
  if (second <= 0) stop("Constant close in profile")
  data.frame(ts_code = x$ts_code[1], close_mean = mean(x$close), close_var = var(x$close),
             close_skew = mean(centered^3) / second^1.5, close_kurt = mean(centered^4) / second^2,
             change_mean = mean(x$change), change_var = var(x$change),
             vol_mean = mean(x$vol), vol_var = var(x$vol),
             amount_mean = mean(x$amount), amount_var = var(x$amount))
}

vote <- function(nearest_labels) {
  counts <- table(nearest_labels)
  # In a tie, use the first (closest) neighbour among the tied classes.
  candidates <- names(counts)[counts == max(counts)]
  nearest_labels[which(nearest_labels %in% candidates)[1L]]
}

recommend <- function(prototypes, profiles, targets, mode, k = 3L) {
  stopifnot(k >= 1L, k <= nrow(prototypes), all(prototypes$model %in% models),
            !anyDuplicated(prototypes$ts_code), !anyDuplicated(targets),
            !length(intersect(prototypes$ts_code, targets)))
  cols <- setdiff(names(profiles), "ts_code")
  train <- as.matrix(match_rows(prototypes$ts_code, profiles)[, cols])
  test <- as.matrix(match_rows(targets, profiles)[, cols])
  stopifnot(ncol(train) == 10, all(is.finite(train)), all(is.finite(test)))
  if (mode == "legacy") {
    # With 9 rows and 10 variables the covariance matrix is singular.
    precision <- MASS::ginv(cov(train))
  } else {
    # Scale from prototypes only. Fixed diagonal shrinkage makes the metric invertible.
    center <- colMeans(train)
    spread <- apply(train, 2, sd)
    spread[spread == 0] <- 1
    train <- scale(train, center = center, scale = spread)
    test <- scale(test, center = center, scale = spread)
    precision <- solve(.9 * cov(train) + .1 * diag(ncol(train)))
  }
  rows <- lapply(seq_len(nrow(test)), function(i) {
    delta <- sweep(train, 2, test[i, ], "-")
    distances <- sqrt(pmax(0, rowSums((delta %*% precision) * delta)))
    neighbours <- order(distances, seq_along(distances))[seq_len(k)]
    labels <- prototypes$model[neighbours]
    # Both original conditional branches selected the closest stock.
    decision <- if (mode == "legacy") labels[1] else vote(labels)
    data.frame(ts_code = targets[i], recommended = decision,
               neighbours = paste(prototypes$ts_code[neighbours], collapse = " "),
               votes = paste(labels, collapse = " "),
               distances = paste(signif(distances[neighbours], 5), collapse = " "))
  })
  do.call(rbind, rows)
}
