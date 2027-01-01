x <- readRDS("data/1_data/analysis/data_analysis_CareerPathFederal.rds")
stopifnot(nrow(x) == 26619, sum(duplicated(x$CPF_CANDIDATO)) == 58,
          min(x$ANO_ELEICAO) == 2002, sum(x$Winner & x$ANO_ELEICAO == 2002) == 514)
z <- subset(x, !Held.Local)
summarize <- function(d, period) {
  w <- subset(d, Woman)
  m <- subset(d, !Woman)
  pw <- mean(w$Winner)
  pm <- mean(m$Winner)
  # Status placeholders are separated from explicit denials.
  placeholder <- function(x) x$DESC_SIT_TOT_TURNO %in% c("#NE#", "#NULO#")
  denied <- function(x) grepl("^REGISTRO NEGADO", x$DESC_SIT_TOT_TURNO)
  a <- na.omit(w$All.Donations)
  b <- na.omit(m$All.Donations)
  data.frame(period, women=nrow(w), men=nrow(m), women_win=sum(w$Winner),
    men_win=sum(m$Winner), risk_ratio=pm/pw, odds_ratio=pm/(1-pm)/(pw/(1-pw)),
    women_placeholder=sum(placeholder(w)), women_denied=sum(denied(w)),
    men_placeholder=sum(placeholder(m)), men_denied=sum(denied(m)),
    women_money=length(a), men_money=length(b), women_mean=mean(a),
    men_mean=mean(b), mean_ratio=mean(a)/mean(b), women_median=median(a),
    men_median=median(b), median_ratio=median(a)/median(b))
}
by_year <- lapply(sort(unique(z$ANO_ELEICAO)), function(y)
  summarize(z[z$ANO_ELEICAO == y, ], y))
out <- rbind(do.call(rbind, by_year), summarize(z, "pooled"),
             summarize(subset(z, ANO_ELEICAO > 2002), "after_2002"))
stopifnot(sum(z$Woman)==6598, sum(!z$Woman)==17035,
          round(tail(out$mean_ratio, 1), 2)==0.63)
write.csv(out, "findings/f015_federal_paths/results.csv", row.names=FALSE)
