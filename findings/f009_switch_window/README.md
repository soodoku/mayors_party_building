# Distinguish same-term switches from subsequent-term exits

## Published evidence

[Article](https://doi.org/10.1017/S0003055423001168) · Figure 5 and surrounding text

> during any subsequent term

## Implications

Of 944,961 switches in the four analysis cohorts, 269,706 occurred in the recruitment term. No switches were recorded for the 2016 cohort. Removing that cohort and counting only later-term switches moves the attrition estimate from −5.87 to −4.24 points (SE 2.58).

The switcher history ends in 2016. Every one of the 150,228 recorded switches in the 2012 cohort occurred by the end of that term. Rebuild counts by party, municipality and term before changing the window. Dropping 2016 alone gives −6.37 points. Disaffiliations still follow the published calendar-year rule. Earlier cohorts have more follow-up. This sensitivity does not estimate equal exposure.

## Reproduce

After restoring the inputs and running `make reproduce`, run `sh findings/f009_switch_window/run.sh` from the project root.

[check.R](check.R) · [models.csv](results/models.csv) · [timing.csv](results/timing.csv) · [run.sh](run.sh)
