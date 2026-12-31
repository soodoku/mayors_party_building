library(rdrobust)
women <- readRDS("data/1_data/analysis/data_analysis_RDD_women.rds")
men <- readRDS("data/1_data/analysis/data_analysis_RDD_men.rds")
race <- c("MunCode", "Year")
stopifnot(
  nrow(women) == 3684, identical(women[race], men[race]) || all(women$MunCode == men$MunCode & women$Year == men$Year),
  sum(duplicated(women)) == 4, identical(duplicated(women), duplicated(men)), identical(duplicated(women), duplicated(women[race])), all(women$Margin == -men$Margin), all(women$Winner == (women$Margin > 0)), all(men$Winner == (men$Margin > 0))
)
row <- function(model, name, spec) {
  data.frame(spec, name, estimate = model$coef[3], se = model$se[3], low = model$ci[3, 1], high = model$ci[3, 2], p = model$pv[3], h = model$bws[1, 1], b = model$bws[2, 1], n = sum(model$N_h))
}
