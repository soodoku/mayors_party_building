library(lfe)
terms <- readRDS("data/1_data/cleaned/data_cleaned_membership_PartyMunicipalityTerm.rds")
candidates <- readRDS("data/1_data/cleaned/data_cleaned_Candidates.rds")
winners <- subset(candidates, DESCRICAO_CARGO == "PREFEITO" & DESC_SIT_TOT_TURNO == "ELEITO")
print(table(winners$ANO_ELEICAO))
rm(candidates)
panel <- readRDS("data/1_data/analysis/data_analysis_MunicipalitiesPanel.rds")
build <- function(alias, offset) {
  key <- paste(winners[[alias]], winners$MunCode)
  pick <- paste(terms$Party, terms$MunCode)
  base <- pick %in% key & terms$PERIODO >= 2000
  x <- terms[base, ]
  x$Year <- x$PERIODO + offset
  x$Gender.Gap <- x$Male.Recruit.Share - x$Female.Recruit.Share
  id <- paste(pick[base], x$Year)
  votes <- paste(key, winners$ANO_ELEICAO)
  x$Treated.Women <- id %in% votes[winners$DESCRICAO_SEXO == "FEMININO"]
  x$Treated.Men <- id %in% votes[winners$DESCRICAO_SEXO == "MASCULINO"]
  x$Opposition <- as.numeric(!x$Treated.Women & !x$Treated.Men)
  x
}
diagnostic <- function(x, label) {
  z <- transform(x, n = 1, both = Treated.Men & Treated.Women)
  cbind(model = label, aggregate(cbind(n, Treated.Women, Treated.Men, both, Opposition) ~ PERIODO + Year, z, sum))
}
fit <- function(x, label) {
  do.call(rbind, lapply(c("Gender.Gap", "Recruit.Share", "Female.Recruit.Share", "Male.Recruit.Share"), function(y) {
    mod <- felm(as.formula(paste(y, "~ Treated.Women + Treated.Men | MunCode + Year | 0 | MunCode")), data = x)
    v <- vcov(mod)
    b <- as.numeric(coef(mod))
    se <- sqrt(v[1, 1] + v[2, 2] - 2 * v[1, 2])
    data.frame(model = label, outcome = y, n = nobs(mod), female = b[1], male = b[2], difference = b[1] - b[2], se, lower = b[1] - b[2] - 1.96 * se, upper = b[1] - b[2] + 1.96 * se)
  }))
}
