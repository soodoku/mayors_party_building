source("R/transitions.R")
path <- "findings/f010_last_registrations/results"
last <- is.na(s$next_term)
terms$missing_f <- count(last & s$Gender == "F")
terms$missing_m <- count(last & s$Gender == "M")
terms$missing <- terms$missing_f + terms$missing_m
terms$change <- 1000 * (terms$missing_m / terms$Male.Voters - terms$missing_f / terms$Female.Voters)
ledger <- aggregate(cbind(Recruits, missing, missing_f, missing_m) ~ PERIODO, terms, sum)
print(ledger)
write.csv(ledger, file.path(path, "omitted.csv"), row.names = FALSE)
d <- subset(women, !is.na(Gender.Gap))
i <- match(paste(d$Year, d$MunCode, d$Party), key)
original <- rdrobust(d$Gender.Gap, d$Margin)
alternative <- d$Gender.Gap + terms$change[i]
out <- rbind(
  row(original, "gap", "published"),
  row(rdrobust(alternative, d$Margin, h = original$bws[1, ], b = original$bws[2, ]), "gap", "restore_fixed"),
  row(rdrobust(alternative, d$Margin), "gap", "restore_reselect")
)
print(out)
write.csv(out, file.path(path, "gap.csv"), row.names = FALSE)
# For one party, reconstruct the complete-case loss against the cleaned member records.
x <- readRDS("data/1_data/cleaned/membership_data/data_cleaned_filiados_AVANTE.rds")
x <- subset(x, Term >= 2005 & !is.na(Gender))
i <- match(paste(x$Term - 1, x$MunCode, "AVANTE"), key)
j <- terms$Party == "AVANTE"
freq <- function(x) tabulate(i[which(x)], nbins = nrow(terms))[j]
stopifnot(
  all(freq(!is.na(x$Switched.Date)) == terms$Recruits[j]),
  all(freq(is.na(x$Switched.Date)) == terms$missing[j])
)
