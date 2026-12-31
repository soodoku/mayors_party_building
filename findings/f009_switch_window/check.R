source("R/transitions.R")
path <- "findings/f009_switch_window/results"
terms$same_term <- count(s$next_term == s$Term)
terms$later_term <- count(s$next_term > s$Term)
terms$same_party <- count(s$next_party == s$Party)
terms$switches <- observed
stopifnot(all(terms$same_term + terms$later_term == observed))
ledger <- aggregate(cbind(Recruits, switches, same_term, later_term, same_party) ~ PERIODO, terms, sum)
print(ledger)
write.csv(ledger, file.path(path, "timing.csv"), row.names = FALSE)
d <- subset(women, !is.na(Attrition.Rate))
i <- match(paste(d$Year, d$MunCode, d$Party), key)
fit <- rdrobust(d$Attrition.Rate, d$Margin)
keep <- d$Year < 2016
earlier <- rdrobust(d$Attrition.Rate[keep], d$Margin[keep], h = fit$bws[1, ], b = fit$bws[2, ])
# Change switch timing alone. Disaffiliations are still counted under the original rule.
alternative <- d$Attrition.Rate - terms$same_term[i] / pmax(1, d$nm + d$nf)
subsequent <- rdrobust(alternative[keep], d$Margin[keep], h = fit$bws[1, ], b = fit$bws[2, ])
out <- rbind(row(fit, "attrition", "published"), row(earlier, "attrition", "omit_2016"), row(subsequent, "attrition", "omit_2016_later_switches"))
print(out)
write.csv(out, file.path(path, "models.csv"), row.names = FALSE)
