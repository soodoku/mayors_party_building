root <- getwd()
# Start in a fresh output tree. Stale tables must never satisfy the comparison.
run <- tempfile("run-", tmpdir = normalizePath("data"))
dir.create(run)
stopifnot(
  file.symlink(normalizePath("data/1_data"), file.path(run, "1_data")),
  file.copy("upstream/dataverse/2_scripts", run, recursive = TRUE)
)
message("Output directory ", run)
setwd(file.path(run, "2_scripts"))
script <- if ("--appendix" %in% commandArgs(TRUE)) "code_appendix.R" else "code_analysis.R"
if (script == "code_appendix.R" && !file.exists("../1_data/raw/data_raw_PartyData.rds")) {
  code <- readLines(script, warn = FALSE)
  stopifnot(grepl("data_raw_PartyData", code[418]), grepl("FIGURE L.1", code[471]))
  code[416:470] <- ""
  script <- "partial.R"
  writeLines(code, script)
  message("K.3 omitted because data_raw_PartyData.rds is unavailable")
}
env <- new.env(parent = globalenv())
source(script, local = env)
if (script == "code_analysis.R") {
  generated <- list.files("../3_output/figures", pattern = "[.]pdf$")
  stopifnot(length(generated) == 7)
}
if (script == "code_analysis.R") {
  ref <- read.csv(file.path(root, "reproduction/results/rd.csv"))
  tables <- list(env$figure.3and4, env$figure.5, env$figure.6, env$figure.7a, env$figure7b)
  check <- do.call(rbind, lapply(seq_along(tables), function(i) {
    d <- tables[[i]]
    ci <- do.call(rbind, strsplit(gsub("\\[|\\]", "", d$Confidence), ", "))
    data.frame(
      table = paste0("C.", i), model = d$Model, estimate = d$Estimate,
      low = as.numeric(ci[, 1]), high = as.numeric(ci[, 2]), p = d$p, bandwidth = d$h, n = d$n
    )
  }))
  print(all.equal(ref, check, check.attributes = FALSE))
  stopifnot(nrow(check) == 22, all(ref == check))
  write.csv(check, file.path(root, "reproduction/results/rerun.csv"), row.names = FALSE)
} else {
  models <- list(env$mod.gap, env$mod.recruit, env$mod.recruitwomen, env$mod.recruitmen)
  ref <- read.csv(file.path(root, "reproduction/results/did.csv"))
  check <- do.call(rbind, lapply(models, function(model) {
    stopifnot(nobs(model) == 55416)
    c(coef(model), sqrt(diag(vcov(model))))
  }))
  stopifnot(all(round(check, 3) == as.matrix(ref[c("female", "male", "female_se", "male_se")])))
}
