# Rebuild the history before the aggregate() complete-case filter.
s <- readRDS("data/1_data/cleaned/data_cleaned_Switchers.rds")
s <- subset(s, Year >= 2000, select = c(ID, Party, MunCode, Gender, Year, Term, Joined, Date))
stopifnot(!anyNA(s$ID), max(s$Year) == 2016)
s <- s[s$ID %in% s$ID[duplicated(s$ID)], ]
s <- s[order(s$ID, s$Joined), ]
same <- c(s$ID[-1] == s$ID[-nrow(s)], FALSE)
tie <- same & s$Date == c(s$Date[-1], NA)
s <- s[!s$ID %in% s$ID[which(tie)], ]
last <- !duplicated(s$ID, fromLast = TRUE)
s$next_term <- c(s$Term[-1], NA)
s$next_term[last] <- NA
s$next_party <- c(s$Party[-1], NA)
s$next_party[last] <- NA
s <- subset(s, Term > 2000 & !is.na(Gender))
source("R/member_rates.R")
idx <- match(paste(s$Term - 1, s$MunCode, s$Party), key)
s <- s[!is.na(idx), ]
idx <- idx[!is.na(idx)]
count <- function(mask) tabulate(idx[which(mask)], nbins = nrow(terms))
observed <- count(!is.na(s$next_term))
stored <- terms$Switched
stored[is.na(stored)] <- 0
stopifnot(all(observed == stored), sum(observed) == 944961L)
