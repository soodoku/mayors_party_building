source("R/member_rates.R")
results <- list()
for (group in c("women", "men")) {
  d <- get(group)
  d <- d[!is.na(d$Gender.Gap), ]
  gap <- rdrobust(d$Gender.Gap, d$Margin)
  total <- rdrobust(d$Recruit.Share, d$Margin)
  for (spec in c("gap", "total", "individual")) {
    args <- list(x = d$Margin)
    if (spec != "individual") {
      bw <- get(spec)$bws
      args$h <- bw[1, ]
      args$b <- bw[2, ]
    }
    estimates <- do.call(rbind, lapply(c("Gender.Gap", "Recruit.Share", "female", "male"), function(k) {
      fit <- do.call(rdrobust, c(list(y = d[[k]]), args))
      row(fit, k, spec)
    }))
    if (spec != "individual") stopifnot(diff(range(estimates$n)) == 0, abs(sum(estimates$estimate * c(1, 0, 1, -1))) < 1e-8)
    results[[paste(group, spec)]] <- cbind(group, estimates)
  }
}
out <- do.call(rbind, results)
print(out[1:4, ])
write.csv(out, "findings/f003_recruitment/results/recruitment.csv", row.names = FALSE)
