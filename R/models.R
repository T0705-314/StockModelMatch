# All models return the probability of label 1. Ties at 0.5 are classified as 0.
# The chronological check uses pre-specified, common inputs, not the subsets
# selected in the thesis. Its results are written separately.
params <- list(
  legacy = list(trees = 400L, nodes = 30L, eta = .05, depth = 9L, subsample = .8,
                child = 3, columns = 1, rounds = 100L, alpha = .8, lambda = .0017326),
  temporal = list(trees = 500L, nodes = 20L, eta = .05, depth = 3L, subsample = 1,
                  child = 1, columns = 1, rounds = 100L, alpha = .5, lambda = .01)
)

train_one <- function(model, x, y, newx, cfg, importance = FALSE) {
  stopifnot(ncol(x) >= 2L, identical(colnames(x), colnames(newx)),
            length(unique(y)) == 2L, all(y %in% 0:1), nrow(x) == length(y))
  weight <- NULL
  if (model == "RF") {
    fit <- randomForest::randomForest(x, factor(y, levels = 0:1), ntree = cfg$trees,
                                      maxnodes = cfg$nodes, importance = importance)
    prob <- predict(fit, newx, type = "prob")[, "1"]
    if (importance) weight <- randomForest::importance(fit, type = 1)[, 1]
  } else if (model == "XGB") {
    dm <- xgboost::xgb.DMatrix(as.matrix(x), label = y, nthread = 1L)
    hp <- list(objective = "binary:logistic", eta = cfg$eta, max_depth = cfg$depth,
               subsample = cfg$subsample, colsample_bytree = cfg$columns,
               min_child_weight = cfg$child, nthread = 1L)
    fit <- xgboost::xgb.train(params = hp, data = dm, nrounds = cfg$rounds, verbose = 0)
    prob <- predict(fit, xgboost::xgb.DMatrix(as.matrix(newx), nthread = 1L))
    if (importance) {
      imp <- xgboost::xgb.importance(model = fit)
      weight <- setNames(numeric(ncol(x)), names(x))
      weight[as.character(imp$Feature)] <- imp$Gain
    }
  } else if (model == "LR") {
    fit <- glmnet::glmnet(as.matrix(x), y, family = "binomial",
                          alpha = cfg$alpha, lambda = cfg$lambda, standardize = TRUE)
    prob <- predict(fit, newx = as.matrix(newx), type = "response", s = cfg$lambda)
    if (importance) {
      co <- as.matrix(coef(fit))[-1, 1]
      weight <- abs(co * vapply(x, sd, numeric(1)))
    }
  } else stop("Unknown model")
  stopifnot(all(is.finite(prob)), all(prob >= 0 & prob <= 1))
  list(prob = as.numeric(prob), importance = weight)
}

metrics <- function(y, prob) {
  stopifnot(length(y) == length(prob), length(y) > 0, all(y %in% 0:1), all(is.finite(prob)))
  pred <- as.integer(prob > .5)
  pos <- sum(y == 1)
  neg <- length(y) - pos
  tp <- sum(pred == 1 & y == 1)
  fp <- sum(pred == 1 & y == 0)
  fn <- pos - tp
  ratio <- function(n, d) if (d == 0) NA_real_ else n / d
  auc <- ratio(sum(rank(prob)[y == 1]) - pos * (pos + 1) / 2, pos * neg)
  c(accuracy = mean(pred == y), precision = ratio(tp, tp + fp), recall = ratio(tp, pos),
    f1 = ratio(2 * tp, 2 * tp + fp + fn), auc = auc)
}

# Use the actual label observation date, including for stocks that missed trading days.
time_split <- function(sample, cutoff, end = Inf) {
  train <- which(sample$label_day < cutoff)
  test <- which(sample$day >= cutoff & sample$day <= end)
  if (length(train) < 80 || length(test) < 10) stop("Insufficient observations for split")
  stopifnot(max(sample$label_day[train]) < min(sample$day[test]))
  list(train = train, test = test)
}

legacy_split <- function(sample, is_index) {
  n <- length(sample$y)
  if (is_index) {
    stopifnot(n == 550)
    return(list(train = 1:440, test = 441:550))
  }
  set.seed(124)
  idx <- sample.int(n, floor(n * .8))
  list(train = idx, test = setdiff(seq_len(n), idx))
}

scale_stock <- function(data, train) {
  # Scripts 4 and 6 exempt moving averages and their four sign indicators.
  keep_raw <- grepl("^MA[0-9]+$|_cross$", names(data))
  for (name in names(data)[!keep_raw]) {
    v <- data[[name]][train]
    spread <- sd(v)
    data[[name]] <- if (spread > 0) (data[[name]] - mean(v)) / spread else 0
  }
  data
}

temporal_split <- function(sample, calendar, development) {
  stopifnot(length(calendar) == 550L)
  cutoff <- calendar[441]
  if (!development) return(time_split(sample, cutoff))
  split <- time_split(sample, calendar[353], calendar[439])
  split$test <- split$test[sample$label_day[split$test] < cutoff]
  stopifnot(length(split$test) >= 10L, all(sample$label_day[split$test] < cutoff))
  split
}

evaluate <- function(sample, split, mode, symbol, is_index = FALSE) {
  train <- split$train
  test <- split$test
  data <- sample$x
  y <- sample$y
  stopifnot(length(intersect(train, test)) == 0L)
  cfg <- params[[mode]]
  if (mode == "legacy" && is_index) {
    cfg$rounds <- 150L  # Original index script, versus 100 rounds in the stock scripts.
    set.seed(123)
    continuous <- !grepl("_cross$", names(data))
    data[continuous] <- as.data.frame(scale(data[continuous]))
  }
  if (mode == "legacy" && !is_index) {
    data <- scale_stock(data, train)
  }
  if (mode == "temporal") set.seed(123)
  details <- list()
  for (m in models) {
    columns <- if (mode == "legacy") feature_sets[[m]] else spec$feature
    fit <- train_one(m, data[train, columns], y[train], data[test, columns], cfg)
    details[[m]] <- data.frame(ts_code = symbol, model = m,
                               features = length(columns), n_train = length(train),
                               n_test = length(test), train_end = max(sample$day[train]),
                               test_start = min(sample$day[test]), test_end = max(sample$day[test]),
                               t(metrics(y[test], fit$prob)), row.names = NULL)
  }
  detail <- do.call(rbind, details)
  majority <- as.integer(mean(y[train]) > .5)
  scores <- data.frame(ts_code = symbol, name = match_rows(symbol, universe)$name,
                       t(setNames(detail$accuracy, detail$model)),
                       majority = mean(y[test] == majority), row.names = NULL)
  list(scores = scores, detail = detail)
}
