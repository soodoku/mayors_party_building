source("R/member_rates.R")
a <- rowsum(terms[c("Female.Recruits", "Male.Recruits")], paste(terms$PERIODO, terms$MunCode))
id <- paste(women$Year, women$MunCode)
idx <- match(id, paste(terms$PERIODO, terms$MunCode))
stopifnot(!anyNA(idx))
f <- a[id, 1] * 1000 / terms$Female.Voters[idx]
m <- a[id, 2] * 1000 / terms$Male.Voters[idx]
w <- women
v <- men
d <- data.frame(x = w$Margin, id = w$MunCode, all_f = f, all_m = m, all_gap = m - f, both_f = w$female + v$female, both_m = w$male + v$male, both_gap = w$Gender.Gap + v$Gender.Gap, win_f = ifelse(w$Winner, w$female, v$female), win_gap = ifelse(w$Winner, w$Gender.Gap, v$Gender.Gap), woman_f = w$female, woman_m = w$male, woman_gap = w$Gender.Gap, prior = w$Gender.Gap.Lagged, any_f = as.numeric(w$nf > 0), any_m = as.numeric(w$nm > 0))
stopifnot(all(table(paste(terms$PERIODO, terms$MunCode)) == 35), all(is.finite(f)), all(is.finite(m)))
bw <- rdrobust(w$Gender.Gap, w$Margin)$bws
out <- list()
for (k in names(d)[-(1:2)]) {
  for (spec in c("gap", "own")) {
    args <- list(y = d[[k]], x = d$x, cluster = d$id)
    if (spec == "gap") {
      args$h <- bw[1, ]
      args$b <- bw[2, ]
    }
    fit <- do.call(rdrobust, args)
    out[[length(out) + 1]] <- row(fit, k, spec)
  }
}
write.csv(do.call(rbind, out), "findings/f011_participation/results.csv", row.names = FALSE)
