source("R/races.R")
stopifnot(identical(is.na(women$Gender.Gap), is.na(women$Gender.Gap.Lagged)))
x <- women$Margin
pre <- women$Gender.Gap.Lagged
post <- women$Gender.Gap
outcomes <- list(pre = pre, post = post, change = post - pre)
fits <- lapply(outcomes, function(y) rdrobust(y, x))
stopifnot(round(fits$pre$coef[3], 3) == -0.342, round(fits$post$coef[3], 3) == -0.790)
# A common estimation and bias-correction window keeps the weights identical.
compare <- function(window) {
  bw <- fits[[window]]$bws
  results <- lapply(names(outcomes), function(name) {
    fit <- rdrobust(outcomes[[name]], x, h = bw[1, ], b = bw[2, ])
    row(fit, name, window)
  })
  tab <- do.call(rbind, results)
  stopifnot(length(unique(tab$n)) == 1,
            abs(tab$estimate[2] - tab$estimate[1] - tab$estimate[3]) < 1e-8)
  tab
}
out <- do.call(rbind, lapply(c("post", "pre", "change"), compare))
print(out)
write.csv(out, "findings/f019_pre_balance/results/balance.csv", row.names = FALSE)
