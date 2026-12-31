source("R/panel.R")
path <- "findings/f002_party_codes/results"
original <- build("SIGLA_PARTIDO", 0)
normalized <- build("Party", 0)
stopifnot(any(winners$Party != winners$SIGLA_PARTIDO, na.rm = TRUE))
keys <- function(x) paste(x$Party, x$MunCode, x$PERIODO)
index <- match(keys(original), keys(normalized))
both <- !is.na(index)
stopifnot(!anyDuplicated(keys(normalized)), !anyDuplicated(keys(original)))
left <- original[both, ]
right <- normalized[index[both], ]
stopifnot(identical(keys(left), keys(right)), all(left$Gender.Gap == right$Gender.Gap))
out <- rbind(
  fit(original, "year_only"), fit(normalized, "year_and_party"),
  fit(left, "same_rows_raw"), fit(right, "same_rows_party")
)
counts <- rbind(diagnostic(original, "year_only"), diagnostic(normalized, "year_and_party"))
write.csv(out, file.path(path, "panel.csv"), row.names = FALSE)
write.csv(counts, file.path(path, "counts.csv"), row.names = FALSE)
aliases <- aggregate(list(wins = rep(1, nrow(winners))), winners[c("SIGLA_PARTIDO", "Party")], sum)
write.csv(subset(aliases, SIGLA_PARTIDO != Party), file.path(path, "aliases.csv"), row.names = FALSE)
