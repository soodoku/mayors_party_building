source("R/member_rates.R")
panel <- readRDS("data/1_data/analysis/data_analysis_MunicipalitiesPanel.rds")
summarize <- function(sample, gap, recruitment, id) {
  observed <- is.finite(gap) & is.finite(recruitment)
  summarize_rows <- function(rows, restriction) {
    g <- gap[rows]
    data.frame(sample, restriction, n = length(g), municipalities = length(unique(id[rows])),
               positive = sum(g > 0), ties = sum(g == 0), share_positive = mean(g > 0),
               mean_gap = mean(g))
  }
  rbind(summarize_rows(observed, "observed"),
        summarize_rows(observed & recruitment > 0, "positive_recruitment"))
}
stopifnot(with(women, all((Gender.Gap != 0) == (Recruit.Share > 0), na.rm = TRUE)))
out <- rbind(
  with(women, summarize("female_candidate_party", Gender.Gap, Recruit.Share, MunCode)),
  with(panel, summarize("appendix_j", Gender.Gap, Recruit.Share, MunCode)),
  with(terms, summarize("all_parties", Male.Recruit.Share - Female.Recruit.Share,
                        Recruit.Share, MunCode))
)
stopifnot(out$n[1] == 3445, round(out$mean_gap[1], 2) == 0.79,
          round(100 * out$share_positive[2], 1) == 73.5,
          nrow(terms) - out$n[5] == 70, length(unique(terms$Party)) == 35)
print(out)
write.csv(out, "findings/f018_gap_baseline/results/baseline.csv", row.names = FALSE)
