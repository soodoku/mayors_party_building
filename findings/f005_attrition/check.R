source("R/member_rates.R")
out <- list()
for (group in c("women", "men")) {
  d <- get(group)
  d <- d[!is.na(d$Gender.Gap), ]
  for (k in c("all", "men", "women")) {
    n <- switch(k,
      all = d$nm + d$nf,
      men = d$nm,
      women = d$nf
    )
    lost <- switch(k,
      all = d$am + d$af,
      men = d$am,
      women = d$af
    )
    attrition <- switch(k,
      all = d$Attrition.Rate,
      men = d$Attrition.Rate.Male,
      women = d$Attrition.Rate.Female
    )
    stopifnot(all(attrition[n == 0] == 0), max(abs(attrition[n > 0] - lost[n > 0] / n[n > 0])) < 1e-10)
    fit <- rdrobust(attrition, d$Margin)
    conditional <- rdrobust(attrition[n > 0], d$Margin[n > 0], h = fit$bws[1, ], b = fit$bws[2, ])
    availability <- rdrobust(as.integer(n > 0), d$Margin, h = fit$bws[1, ], b = fit$bws[2, ])
    out[[paste(group, k)]] <- cbind(group, empty = sum(n == 0), total = nrow(d), rbind(row(fit, k, "published"), row(conditional, k, "positive_recruits"), row(availability, k, "any_recruits")))
  }
}
write.csv(do.call(rbind, out), "findings/f005_attrition/results/attrition.csv", row.names = FALSE)
