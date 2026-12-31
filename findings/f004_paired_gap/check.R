source("R/races.R")
w <- rdrobust(women$Gender.Gap, women$Margin)
m <- rdrobust(men$Gender.Gap, men$Margin)
# With opposite running variables, a jump in the sum is the difference in own-win effects.
d <- data.frame(x = women$Margin, y = women$Gender.Gap + men$Gender.Gap, id = women$MunCode)
d <- na.omit(d)
models <- list()
for (spec in c("paired", "women", "men")) {
  args <- list(y = d$y, x = d$x, cluster = d$id)
  if (spec != "paired") {
    bw <- if (spec == "women") w$bws else m$bws
    args$h <- bw[1, ]
    args$b <- bw[2, ]
  }
  fit <- do.call(rdrobust, args)
  models[[spec]] <- row(fit, "gap_difference", spec)
}
out <- do.call(rbind, models)
print(out)
write.csv(out, "findings/f004_paired_gap/results/paired.csv", row.names = FALSE)
