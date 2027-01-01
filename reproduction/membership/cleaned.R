source("R/transitions.R")
dest <- "reproduction/membership"
files <- read.table(file.path(dest, "cleaned.sha256"), stringsAsFactors = FALSE)[[2]]
audit <- function(file) {
  party <- sub("^data_cleaned_filiados_(.*)\\.rds$", "\\1", basename(file))
  x <- readRDS(file)
  x <- subset(x, Term >= 2005 & !is.na(Gender))
  j <- which(terms$Party == party)
  stopifnot(length(j) > 0, all(x$Party == party))
  i <- match(paste(x$Term - 1, x$MunCode), paste(terms$PERIODO[j], terms$MunCode[j]))
  kept <- !is.na(x$Switched.Date)
  count_rows <- function(mask) tabulate(i[which(mask)], nbins = length(j))
  out <- data.frame(year = terms$PERIODO[j], cells = 1L)
  for (sex in c("F", "M")) {
    selected <- x$Gender == sex
    kept_count <- count_rows(kept & selected)
    lost_count <- count_rows(!kept & selected)
    published <- if (sex == "F") terms$Female.Recruits[j] else terms$Male.Recruits[j]
    predicted <- count(is.na(s$next_term) & s$Gender == sex)[j]
    stopifnot(all(kept_count == published), all(lost_count == predicted))
    out[[paste0("kept_", sex)]] <- kept_count
    out[[paste0("lost_", sex)]] <- lost_count
  }
  stopifnot(all(out$kept_F + out$kept_M == terms$Recruits[j]))
  print(party)
  data.frame(party, aggregate(. ~ year, out, sum))
}
result <- do.call(rbind, lapply(files, audit))
print(colSums(result[, -(1:2)]))
write.csv(result, file.path(dest, "cleaned.csv"), row.names = FALSE)
