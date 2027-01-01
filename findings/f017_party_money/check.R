x <- readRDS("data/1_data/analysis/data_analysis_CareerPathFederal.rds")
d <- subset(x, Held.Mayor & !is.na(All.Donations))
d$Candidate.Transfers[is.na(d$Candidate.Transfers)] <- 0
stopifnot(sum(d$Woman)==26, sum(!d$Woman)==225, !anyNA(d$Party.Funds))
summarize <- function(field) {
  w <- sort(d[[field]][d$Woman], decreasing=TRUE)
  m <- sort(d[[field]][!d$Woman], decreasing=TRUE)
  data.frame(field, women=length(w), men=length(m), women_mean=mean(w),
    men_mean=mean(m), women_median=median(w), men_median=median(m),
    women_top2_share=sum(w[1:2])/sum(w), women_drop2=mean(w[-(1:2)]),
    men_drop2=mean(m[-(1:2)]), women_drop_fraction=mean(w[-seq_len(round(length(w)*.075))]),
    men_drop_fraction=mean(m[-seq_len(round(length(m)*.075))]),
    rank_p=wilcox.test(w,m,exact=FALSE)$p.value)
}
out <- rbind(summarize("Candidate.Transfers"), summarize("Party.Funds"))
stopifnot(round(out$women_mean[1]/1000,1)==108.7, round(out$men_mean[1]/1000,1)==47.8)
write.csv(out, "findings/f017_party_money/results.csv", row.names=FALSE)
