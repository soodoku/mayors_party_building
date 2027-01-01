d <- readRDS("data/1_data/analysis/data_analysis_CareerPathRenominationShifts.rds")
stopifnot(nrow(d)==2568, sum(d$Year==2018)==513,
          !any((d$Mayoral.Run | d$Renominated) & d$Year==2018))
summarize <- function(x, window) {
  p <- fisher.test(table(x$DESCRICAO_SEXO, x$Mayoral.Run))$p.value
  do.call(rbind, lapply(split(x, x$DESCRICAO_SEXO), function(y) {
    a <- y$Mayoral.Run
    b <- y$Renominated
    data.frame(window, sex=y$DESCRICAO_SEXO[1], n=nrow(y),
      mayor=sum(a), federal_only=sum(!a & b), both=sum(a & b),
      neither=sum(!a & !b), mayor_pct=100*mean(a),
      federal_given_no_mayor_pct=100*mean(b[!a]),
      federal_only_pct=100*mean(!a & b), federal_pct=100*mean(b),
      neither_pct=100*mean(!a & !b), mayor_fisher_p=p)
  }))
}
stopifnot(sum(duplicated(d[, c("CPF_CANDIDATO","Year")]))==2)
out <- rbind(summarize(d, "all"), summarize(subset(d, Year<2018), "through_2014"),
             summarize(unique(subset(d, Year<2018)), "through_2014_unique"))
stopifnot(all(round(out$federal_given_no_mayor_pct[1:2],1)==c(48.2,61.2)))
write.csv(out, "findings/f016_deputies/results.csv", row.names=FALSE)

# A missing match is only informative when the next election is in the source.
candidates <- readRDS("data/1_data/cleaned/data_cleaned_Candidates.rds")
counts <- table(candidates$ANO_ELEICAO, candidates$DESCRICAO_CARGO)
count <- function(year, office) {
  if (!as.character(year) %in% rownames(counts)) return(0L)
  counts[as.character(year), office]
}
years <- sort(unique(d$Year))
coverage <- data.frame(year=years,
  mayor_two_years_later=sapply(years+2, count, office="PREFEITO"),
  federal_four_years_later=sapply(years+4, count, office="DEPUTADO FEDERAL"))
stopifnot(all(coverage[1:4, 2:3]>0), all(coverage[5, 2:3]==0))
write.csv(coverage,"findings/f016_deputies/coverage.csv",row.names=FALSE)
