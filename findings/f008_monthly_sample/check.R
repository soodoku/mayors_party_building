source("R/panel.R")
x <- readRDS("data/1_data/cleaned/data_cleaned_membership_PartyMunicipalityMonth.rds")
x <- subset(x, PERIODO <= 2012)
x$published <- paste(x$PERIODO, x$MunCode) %in% paste(panel$Year, panel$MunCode)[panel$Treated.Women]
id <- paste(x$PERIODO, x$MunCode, x$Party)
win <- paste(winners$ANO_ELEICAO, winners$MunCode, winners$Party)
female <- id %in% win[winners$DESCRICAO_SEXO == "FEMININO"]
male <- id %in% win[winners$DESCRICAO_SEXO == "MASCULINO"]
x$match <- ifelse(female & male, "both", ifelse(female, "female", ifelse(male, "male", "no match")))
counts <- as.data.frame(table(x$PERIODO, x$published, x$match))
names(counts) <- c("period", "published_female", "winner", "rows")
stopifnot(sum(counts$rows) == nrow(x))
print(xtabs(rows ~ published_female + winner, counts))
write.csv(counts, "findings/f008_monthly_sample/results/counts.csv", row.names = FALSE)
gap <- function(rows, label) {
  d <- x[rows, ]
  f <- 1e6 * colMeans(d[grep("^F[.][1-4][.][0-9]{2}$", names(d))] / d$Female.Voters)
  m <- 1e6 * colMeans(d[grep("^M[.][1-4][.][0-9]{2}$", names(d))] / d$Male.Voters)
  stopifnot(length(f) == 48, length(m) == 48)
  data.frame(label, n = nrow(d), month = seq_along(f), gap = m - f)
}
out <- rbind(
  gap(x$published, "original_female"), gap(!x$published, "original_male"),
  gap(x$match == "female", "matched_female"), gap(x$match == "male", "matched_male")
)
print(aggregate(gap ~ label, subset(out, month %in% 25:36), mean))
write.csv(out, "findings/f008_monthly_sample/results/months.csv", row.names = FALSE)
