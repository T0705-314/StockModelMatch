# Local-only exports. The UTF-8 BOM allows Excel to recognise Chinese issuer names.
export_folder <- function(stocks_only) {
  file.path("data", if (stocks_only) "export_stocks" else "export")
}

excel_csv <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(tmpdir = dirname(path))
  on.exit(unlink(tmp), add = TRUE)
  con <- file(tmp, "wt", encoding = "UTF-8")
  tryCatch({
    cat("\ufeff", file = con)
    write.table(x, con, sep = ",", quote = TRUE, row.names = FALSE,
                col.names = TRUE, na = "", qmethod = "double")
  }, finally = close(con))
  if (!file.copy(tmp, path, overwrite = TRUE)) stop("Cannot replace ", path)
}

load_export <- function(stocks_only = FALSE) {
  path <- file.path(export_folder(stocks_only), "quotes.csv")
  if (stocks_only && !file.exists(path)) path <- file.path(export_folder(FALSE), "quotes.csv")
  if (!file.exists(path)) stop("No consolidated quotes.csv. Run the export command first.")
  x <- read.csv(path, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM", check.names = FALSE)
  expected <- universe$ts_code[!stocks_only | universe$pool != "index"]
  stopifnot(all(expected %in% x$ts_code), all(x$ts_code %in% universe$ts_code))
  options(newenergy.quotes = split(x, x$ts_code))
  message("Offline input: ", path)
}

export_local <- function(stocks_only = FALSE) {
  require_packages(c("TTR", "zoo"))
  dst <- export_folder(stocks_only)
  assets <- universe[!stocks_only | universe$pool != "index", ]
  raw <- setNames(lapply(assets$ts_code, read_quotes), assets$ts_code)
  dates <- sort(unique(unlist(lapply(raw, function(r) r$trade_date[r$trade_date <= 20260114]))))
  stopifnot(length(dates) == 617L)
  days <- dates[61:610]
  profiles <- quotes <- design <- inventory <- list()
  for (id in names(raw)) {
    x <- raw[[id]]
    asset <- match_rows(id, universe)
    in_study <- x$trade_date >= 20230703 & x$trade_date <= 20260114
    provider <- if (asset$pool == "index" && !file.exists("data/raw/399808.SZ.csv")) "CSI" else "Tushare"
    quotes[[id]] <- data.frame(ts_code = id, name = asset$name, pool = asset$pool, source = provider,
                               x[, -1], in_study = in_study)
    sample <- prepare(x[in_study, ])
    f <- sample$x
    original <- f
    original$MACD_diff <- original$MACD
    # Legacy labels are sampled before trimming so that the RNG stream stays aligned.
    z <- x[in_study, ]
    legacy_features <- make_features(z, TRUE)
    y <- make_labels(z, legacy_features, TRUE)[61:(nrow(z) - 7L)]
    stopifnot(isTRUE(all.equal(as.matrix(original), as.matrix(
      legacy_features[61:(nrow(z) - 7L), ]), check.attributes = FALSE)))
    ls <- legacy_split(sample, asset$pool == "index")
    early <- asset$pool == "selection"
    ts <- temporal_split(sample, days, early)
    mark <- rep("excluded", nrow(f))
    mark[ts$train] <- "train"
    mark[ts$test] <- if (early) "development" else "test"
    design[[id]] <- data.frame(
      ts_code = id, name = asset$name, pool = asset$pool, trade_date = sample$day,
      next_trade_date = sample$label_day, y_temporal = sample$y, y_legacy = y,
      split_temporal = mark, split_legacy = ifelse(seq_len(nrow(f)) %in% ls$train, "train", "test"),
      f, MACD_diff_legacy = original$MACD_diff)
    inventory[[id]] <- data.frame(
      ts_code = id, name = asset$name, pool = asset$pool,
      source = provider, first = min(x$trade_date), last = max(x$trade_date),
      downloaded = nrow(x), study = sum(in_study), usable = nrow(f),
      legacy_train = length(ls$train), legacy_test = length(ls$test),
      temporal_train = length(ts$train), temporal_eval = length(ts$test))
    if (asset$pool != "index") {
      profiles[[id]] <- cbind(name = asset$name, pool = asset$pool,
                              profile_stock(sample$raw[sample$day < days[441], ]))
    }
  }
  all_quotes <- do.call(rbind, quotes)
  all_features <- do.call(rbind, design)
  excel_csv(all_quotes, file.path(dst, "quotes.csv"))
  excel_csv(all_features, file.path(dst, "features.csv"))
  excel_csv(do.call(rbind, inventory), file.path(dst, "inventory.csv"))
  excel_csv(do.call(rbind, profiles), file.path(dst, "profiles.csv"))
  cat(sprintf("Exported %d assets, %d quotes, %d usable rows into %s\n",
              nrow(assets), nrow(all_quotes), nrow(all_features), dst))
}
