source("R/races.R")
path <- "findings/f006_duplicate_races/results"
stopifnot(identical(duplicated(men), duplicated(men[race])))
write.csv(women[duplicated(women), c(race, "Margin", "Party")], file.path(path, "keys.csv"), row.names = FALSE)
out <- list()
for (group in c("women", "men")) {
  d <- get(group)
  for (k in c("Gender.Gap", "Recruit.Share", "Attrition.Rate", "Advanced")) {
    f <- function(x) rdrobust(x[[k]], x$Margin)
    out[[paste(group, k)]] <- cbind(group, rbind(row(f(d), k, "published"), row(f(unique(d)), k, "unique")))
  }
}
write.csv(do.call(rbind, out), file.path(path, "comparison.csv"), row.names = FALSE)
