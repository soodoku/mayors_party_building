source("R/races.R")
terms <- readRDS("data/1_data/cleaned/data_cleaned_membership_PartyMunicipalityTerm.rds")
terms <- subset(terms, PERIODO %in% unique(women$Year))
key <- paste(terms$PERIODO, terms$MunCode, terms$Party)
stopifnot(!anyDuplicated(key))
attach_rates <- function(x) {
  i <- match(paste(x$Year, x$MunCode, x$Party), key)
  observed <- !is.na(x$Gender.Gap)
  stopifnot(all(observed == (x$Party != "PSB")), !anyNA(i[observed]))
  z <- terms[i, ]
  same <- function(v, w) isTRUE(all.equal(v[observed], w[observed], tolerance = 1e-12))
  stopifnot(same(z$Recruit.Share, x$Recruit.Share), same(z$Male.Recruit.Share - z$Female.Recruit.Share, x$Gender.Gap))
  x$male <- z$Male.Recruit.Share
  x$female <- z$Female.Recruit.Share
  x$nm <- z$Male.Recruits
  x$nf <- z$Female.Recruits
  x$am <- z$Switched.Male + z$Left.Male
  x$af <- z$Switched.Female + z$Left.Female
  x
}
women <- attach_rates(women)
men <- attach_rates(men)
