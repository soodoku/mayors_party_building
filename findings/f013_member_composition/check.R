source("R/member_rates.R")
d <- subset(women, !is.na(Gender.Gap))
d$total <- d$nm + d$nf
d$share <- d$nf / d$total
d$both <- d$nm > 0 & d$nf > 0
d$exit_gap <- d$Attrition.Rate.Male - d$Attrition.Rate.Female
stopifnot(nrow(d) == 3445, sum(d$total == 0) == 477)
fit <- function(x, outcome, spec, bw = NULL) {
  args <- list(x = x$Margin, y = x[[outcome]])
  if (!is.null(bw)) {
    args$h <- bw[1, ]
    args$b <- bw[2, ]
  }
  model <- do.call(rdrobust, args)
  cbind(row(model, outcome, spec), rows = nrow(x), mean = mean(x[[outcome]]))
}
positive <- subset(d, total > 0)
out <- list(fit(positive, "share", "positive"), fit(d, "female", "rate"),
            fit(d, "male", "rate"), fit(d, "exit_gap", "own"))
# Fit the within-race difference to retain the covariance of exit rates.
for (outcome in c("Attrition.Rate", "Attrition.Rate.Male", "Attrition.Rate.Female")) {
  bw <- rdrobust(d[[outcome]], d$Margin)$bws
  block <- do.call(rbind, lapply(c("Attrition.Rate.Male", "Attrition.Rate.Female", "exit_gap"),
                               function(k) fit(d, k, outcome, bw)))
  stopifnot(abs(block$estimate[1] - block$estimate[2] - block$estimate[3]) < 1e-8)
  out <- c(out, list(block, fit(subset(d, both), "exit_gap", paste0(outcome, "_both"), bw)))
}
out <- do.call(rbind, out)
write.csv(out, "findings/f013_member_composition/results/composition.csv", row.names = FALSE)

# A common denominator makes the two contributions add to the reported
# outcome, including the paper's zeros for parties with no recruits.
stopifnot(all(is.na(d$am) == (d$total == 0)), all(is.na(d$af) == (d$total == 0)))
d$am[d$total == 0] <- d$af[d$total == 0] <- 0
d$male_exits <- d$am / pmax(d$total, 1)
d$female_exits <- d$af / pmax(d$total, 1)
d$difference <- d$male_exits - d$female_exits
stopifnot(max(abs(d$male_exits + d$female_exits - d$Attrition.Rate)) < 1e-10)
bw <- rdrobust(d$Attrition.Rate, d$Margin)$bws
parts <- do.call(rbind, lapply(c("Attrition.Rate", "male_exits", "female_exits", "difference"),
                                function(k) fit(d, k, "common", bw)))
stopifnot(abs(parts$estimate[1] - sum(parts$estimate[2:3])) < 1e-8,
          round(parts$estimate[1], 3) == -.059, round(out$estimate[1], 3) == .056,
          round(out$estimate[2], 3) == .209, round(out$estimate[7], 3) == -.028)
write.csv(parts, "findings/f013_member_composition/results/contributions.csv", row.names = FALSE)
