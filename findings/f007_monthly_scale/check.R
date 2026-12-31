x <- readRDS("data/1_data/cleaned/data_cleaned_membership_PartyMunicipalityMonth.rds")
p <- readRDS("data/1_data/analysis/data_analysis_MunicipalitiesPanel.rds")
x <- subset(x, PERIODO <= 2012)
female <- paste(x$PERIODO, x$MunCode) %in% paste(p$Year, p$MunCode)[p$Treated.Women]
monthly <- function(d, scale) {
  f <- scale * colMeans(d[grep("^F[.][1-4][.][0-9]{2}$", names(d))] / d$Female.Voters)
  m <- scale * colMeans(d[grep("^M[.][1-4][.][0-9]{2}$", names(d))] / d$Male.Voters)
  stopifnot(length(f) == 48, length(m) == 48)
  data.frame(month = seq_along(f), women = f, gap = m - f)
}
out <- do.call(rbind, lapply(split(x, female), function(d) {
  actual <- monthly(d, 100000)
  label <- monthly(d, 1000000)
  stopifnot(isTRUE(all.equal(actual[-1] * 10, label[-1])))
  cbind(actual, per_million_women = label$women, per_million_gap = label$gap)
}))
out$female_mayor_flag <- rep(c(FALSE, TRUE), each = 48)
write.csv(out, "findings/f007_monthly_scale/results/scale.csv", row.names = FALSE)
