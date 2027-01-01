dest <- "findings/f020_late_registrations"
files <- read.table(file.path(dest, "inputs/raw.sha256"), stringsAsFactors = FALSE)[[2]]
s <- readRDS("data/1_data/cleaned/data_cleaned_Switchers.rds")
stopifnot(max(s$Year, na.rm = TRUE) == 2016)
history <- which(s$Year >= 2000)
ids <- s$ID[history]
ties <- unique(ids[duplicated(data.frame(id = ids, day = s$Date[history]))])
repeat_ids <- unique(ids[duplicated(ids)])
# Use only first names with a single unambiguous deposited label.
labels <- unique(data.frame(name = as.character(s$Name), sex = s$Gender))
labels <- labels[!duplicated(labels$name) & !duplicated(labels$name, fromLast = TRUE) &
                   !is.na(labels$name) & nzchar(labels$name) & !is.na(labels$sex), ]
rm(s, ids)
gc()
audit <- function(file) {
  party <- sub("^data_raw_filiados_(.*)\\.rds$", "\\1", basename(file))
  x <- readRDS(file)
  dates <- x$DATA_DA_FILIACAO
  id <- x$NUMERO_DA_INSCRICAO
  name <- x$NOME_DO_FILIADO_REDUCED
  municipality <- x$CODIGO_DO_MUNICIPIO
  status <- x$SITUACAO_DO_REGISTRO
  parse_date <- function(v) {
    u <- unique(v)
    as.Date(u, "%d/%m/%Y")[match(v, u)]
  }
  ended <- pmin(parse_date(x$DATA_DA_DESFILIACAO), parse_date(x$DATA_DO_CANCELAMENTO), na.rm = TRUE)
  rm(x)
  # Parse distinct dates only. The membership file can have millions of rows.
  joined <- parse_date(dates)
  valid <- which(joined > as.Date("1980-01-01") & joined < as.Date("2021-01-01") & !is.na(id))
  idx <- valid[order(joined[valid])]
  first <- idx[!duplicated(id[idx])]
  recent <- first[joined[first] >= as.Date("2017-01-01")]
  late <- as.character(id[recent])
  dropped <- late %in% repeat_ids
  clean <- paste0("data/1_data/cleaned/membership_data/data_cleaned_filiados_", party, ".rds")
  matched <- NA_integer_
  checked <- disagreements <- NA_integer_
  if (party %in% c("PDT", "PHS")) {
    y <- readRDS(clean)
    observed <- as.character(y$ID[which(y$Year >= 2017 & !is.na(y$ID))])
    matched <- length(observed)
    actual <- y$Gender[match(late[!dropped], y$ID)]
    predicted <- labels$sex[match(name[recent[!dropped]], labels$name)]
    checked <- sum(!is.na(predicted))
    disagreements <- sum(!is.na(predicted) & (is.na(actual) | actual != predicted))
    print(c(checked, disagreements))
    print(c(party, length(late), sum(dropped), matched, sum(observed %in% late)))
    stopifnot(identical(sort(observed), sort(late[!dropped])))
  }
  lost <- recent[dropped]
  sex <- labels$sex[match(name[lost], labels$name)]
  same_day <- joined[idx] == joined[first[match(id[idx], id[first])]]
  first_ids <- id[idx[same_day]]
  ambiguous <- unique(first_ids[duplicated(first_ids)])
  end_conflict <- !is.na(ended[lost]) & ended[lost] <= joined[lost]
  flags <- data.frame(
    id = late[dropped], day = joined[lost], sex = sex,
    cell = match(paste(municipality[lost], party, recycle0 = TRUE), race_keys),
    prior_tie = late[dropped] %in% ties, first_tie = id[lost] %in% ambiguous,
    end_conflict = end_conflict, regular = status[lost] %in% "REGULAR"
  )
  print(c(party, length(lost), sum(!is.na(sex))))
  totals <- data.frame(
    party, first_in_party = length(late), excluded = sum(dropped),
    expected = sum(!dropped), observed = matched, labeled = sum(!is.na(sex)),
    checked, disagreements, same_party_repeats = sum(joined[idx] >= as.Date("2017-01-01")) - length(late),
    regular = sum(flags$regular), kept_regular = sum(status[recent[!dropped]] %in% "REGULAR"),
    prior_tie = sum(flags$prior_tie), first_tie = sum(flags$first_tie),
    end_conflict = sum(end_conflict)
  )
  list(flags = flags, totals = totals)
}
source("R/member_rates.R")
d <- subset(women, !is.na(Gender.Gap))
race_keys <- unique(paste(d$MunCode[d$Year == 2016], d$Party[d$Year == 2016]))
results <- lapply(files, audit)
out <- do.call(rbind, lapply(results, "[[", "totals"))
print(colSums(out[2:4]))
write.csv(out, file.path(dest, "raw.csv"), row.names = FALSE)
z <- do.call(rbind, lapply(results, "[[", "flags"))
same <- z[c("id", "day")]
tied <- duplicated(same) | duplicated(same, fromLast = TRUE)
eligible <- !z$prior_tie & !z$first_tie & !z$end_conflict & !tied
original <- rdrobust(d$Gender.Gap, d$Margin)
sensitivity <- function(include, spec) {
  add <- function(sex) tabulate(z$cell[which(include & z$sex == sex)], length(race_keys))
  delta <- data.frame(m = add("M"), f = add("F"))
  i <- match(paste(d$MunCode, d$Party), race_keys)
  j <- match(paste(d$Year, d$MunCode, d$Party), key)
  change <- numeric(nrow(d))
  use <- which(d$Year == 2016)
  change[use] <- 1000 * (delta$m[i[use]] / terms$Male.Voters[j[use]] -
                           delta$f[i[use]] / terms$Female.Voters[j[use]])
  stopifnot(all(is.finite(change)), any(change != 0))
  alt <- d$Gender.Gap + change
  coverage <- data.frame(spec, registrations = sum(include), labeled = sum(include & !is.na(z$sex)),
                         in_analysis = sum(include & !is.na(z$sex) & !is.na(z$cell)),
                         changed_rows = sum(change != 0))
  print(coverage)
  cbind(coverage[, -1], rbind(
    row(rdrobust(alt, d$Margin, h = original$bws[1, ], b = original$bws[2, ]), "gap", paste0(spec, "_fixed")),
    row(rdrobust(alt, d$Margin), "gap", paste0(spec, "_reselect"))
  ))
}
models <- rbind(
  cbind(registrations = 0, labeled = 0, in_analysis = 0, changed_rows = 0, row(original, "gap", "published")),
  sensitivity(rep(TRUE, nrow(z)), "all"),
  sensitivity(eligible, "screened"),
  sensitivity(eligible & z$regular, "regular")
)
print(models)
write.csv(models, file.path(dest, "effects.csv"), row.names = FALSE)
