# Separate zero recruitment from observed retention

## Published evidence

[Article](https://doi.org/10.1017/S0003055423001168) · Figure 5 and C.2

> Membership Attrition

## Implications

In 477 of 3,445 rows no member was recruited. Restricting to positive recruitment changes the attrition estimate from −5.87 to −6.51 points at the same bandwidth. The direction survives.

Wrangling RDD lines 34–44 and 255–256 set missing rates to zero. With zero recruits the exit fraction is undefined. Dropping them selects on a post-election outcome. The conditional estimate is descriptive. The check separately models the chance of having any recruits.

## Reproduce

After restoring the inputs and running `make reproduce`, run `sh findings/f005_attrition/run.sh` from the project root.

[check.R](check.R) · [attrition.csv](results/attrition.csv) · [run.sh](run.sh)
