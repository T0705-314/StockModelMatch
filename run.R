#!/usr/bin/env Rscript
args <- commandArgs(trailingOnly = TRUE)
script_path <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])
if (!is.na(script_path)) setwd(dirname(normalizePath(script_path)))
for (file in c("core", "features", "models", "recommend", "pipeline", "export")) {
  source(file.path("R", paste0(file, ".R")), encoding = "UTF-8")
}
action <- if (length(args)) args[1] else "audit"
stocks <- "--stocks-only" %in% args
from_export <- "--from-export" %in% args
if (any(!args[-1L] %in% c("--stocks-only", "--from-export"))) stop("Unexpected argument")
if (from_export && action %in% c("legacy", "temporal", "all", "tune")) load_export(stocks)
if (action == "tune" && stocks) stop("Index required for tuning")
if (!action %in% c("audit", "legacy", "temporal", "all", "test", "tune", "export")) {
  stop("Usage: Rscript --vanilla run.R [audit|legacy|temporal|all|test|tune|export] [--stocks-only] [--from-export]")
}
if (action %in% c("audit", "all")) audit_thesis()
if (action %in% c("legacy", "all")) run_experiment("legacy", stocks_only = stocks)
if (action %in% c("temporal", "all")) run_experiment("temporal", stocks_only = stocks)
if (action == "export") export_local(stocks)
if (action == "test") source("tests/test.R", encoding = "UTF-8")
if (action == "tune") {
  source("R/tune.R", encoding = "UTF-8")
  tune_index()
}
