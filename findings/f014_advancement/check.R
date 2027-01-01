source("R/races.R")
out <- "findings/f014_advancement"
past <- women$Cumulative.Female.Recruits.Share

# Figure 7 uses the median among women with that panel's outcome in each year.
cutoff <- function(y) {
  ok <- !is.na(y)
  m <- tapply(past[ok], women$Year[ok], median, na.rm = TRUE)
  unname(m[as.character(women$Year)])
}
a <- cutoff(women$Advanced)
b <- cutoff(women$Gender.Gap)
panel.a <- !is.na(women$Advanced) & !is.na(past)
panel.b <- !is.na(women$Gender.Gap) & !is.na(past)
coverage <- do.call(rbind, lapply(split(seq_along(past), women$Year), function(i) {
  both <- i[panel.a[i] & panel.b[i]]
  data.frame(year = women$Year[i[1]], rows = length(i),
             advancement = sum(!is.na(women$Advanced[i])),
             men_advancement = sum(!is.na(men$Advanced[i])),
             panel_a = sum(panel.a[i]), panel_b = sum(panel.b[i]),
             median_a = a[i[1]], median_b = b[i[1]],
             both = length(both), changed = sum((past[both] > a[both]) != (past[both] > b[both])))
}))
print(coverage)

compare <- function(y, cutoff, include, panel) {
  fit <- function(keep, group) {
    i <- which(include & keep)
    row(rdrobust(y[i], women$Margin[i]), group, panel)
  }
  rbind(fit(past <= cutoff, "low"), fit(past > cutoff, "high"))
}
effects <- rbind(compare(women$Advanced, a, panel.a, "A"),
                 compare(women$Gender.Gap, b, panel.b, "B"),
                 compare(women$Gender.Gap, a, panel.a & panel.b, "B using A sample and split"))
# Holding both bandwidths fixed also matches the local elections in each fit.
matched <- lapply(1:2, function(k) {
  i <- which(panel.a & panel.b & (past > a) == (k == 2))
  mod <- rdrobust(women$Gender.Gap[i], women$Margin[i], h = effects$h[k], b = effects$b[k])
  row(mod, effects$name[k], "B using A sample, split and bandwidths")
})
effects <- rbind(effects, do.call(rbind, matched))
stopifnot(all(effects$n[7:8] == effects$n[1:2]))
print(effects)
stopifnot(all(round(effects$estimate[1:4], 3) == c(.164, .009, -1.342, -.634)),
          all(effects$n[1:4] == c(452, 442, 943, 1031)))

d <- subset(women, Winner & !is.na(Advanced) & !is.na(Gender.Gap))
d$narrowing <- d$Gender.Gap.Lagged - d$Gender.Gap
stopifnot(nrow(d) == 532, sum(d$Advanced) == 66, nrow(unique(d)) == 531)
association <- function(data, predictor, sample) {
  fit <- lm(reformulate(c(predictor, "factor(Year)"), "Advanced"), data)
  s <- coef(summary(fit))[2, ]
  ci <- confint(fit)[2, ]
  data.frame(sample, predictor, rows = nobs(fit), advanced = sum(model.response(model.frame(fit))),
             slope = s[1], se = s[2], low = ci[1], high = ci[2], p = s[4], row.names = NULL)
}
results <- rbind(association(d, "Gender.Gap", "published rows"),
                 association(unique(d), "Gender.Gap", "unique races"),
                 association(unique(d), "narrowing", "unique races"))
print(results)
write.csv(coverage, file.path(out, "coverage.csv"), row.names = FALSE)
write.csv(effects, file.path(out, "effects.csv"), row.names = FALSE)
write.csv(results, file.path(out, "results.csv"), row.names = FALSE)
