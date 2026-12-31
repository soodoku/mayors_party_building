source("R/panel.R")
path <- "findings/f001_term_alignment/results"
published <- build("SIGLA_PARTIDO", 4)
print(all.equal(panel, published[names(panel)]))
stopifnot(nrow(panel) == 55416, all(vapply(names(panel), function(k) identical(panel[[k]], published[[k]]), logical(1))))
aligned <- build("SIGLA_PARTIDO", 0)
stopifnot(identical(published$Gender.Gap, aligned$Gender.Gap))
a <- fit(published, "published")
print(a)
b <- fit(aligned, "year_only")
print(b)
out <- rbind(a, b)
write.csv(out, file.path(path, "panel.csv"), row.names = FALSE)
counts <- rbind(diagnostic(published, "published"), diagnostic(aligned, "year_only"))
write.csv(counts, file.path(path, "counts.csv"), row.names = FALSE)
print(counts)

ref <- read.csv("reproduction/results/did.csv")
stopifnot(
  all(round(a$female, 3) == ref$female), all(round(a$male, 3) == ref$male),
  all(panel$Opposition[panel$Year == 2020] == 1), sum(panel$Year == 2020) == 11088
)
# Compare only terms for which both alignment rules have election results.
common <- rbind(
  fit(subset(published, PERIODO %in% c(2004, 2008, 2012)), "published"),
  fit(subset(aligned, PERIODO %in% c(2004, 2008, 2012)), "aligned")
)
write.csv(common, file.path(path, "overlap.csv"), row.names = FALSE)
