# Identify which races enter the baseline gap

## Published evidence

[Article](https://doi.org/10.1017/S0003055423001168) · Figure 2 and accompanying text

> The average gender gap is 0.79

> Women members were recruited at a lower rate than men in 73.5% of municipalities.

## Implications

Both numbers reproduce for the female candidate’s party in races with a woman and a man as the top two candidates. The mean gap of 0.788 recruits per 1,000 covers 3,445 observed rows across 2,136 municipalities. The percentage counts 2,180 positive gaps among 2,968 rows with recruits across 1,916 municipalities. A municipality can count more than once. Including the 477 zero-recruitment rows (13.8%) gives **63.3%**. The density plot also excludes those rows. See `code_analysis.R` lines 59–86.

The deposited [Appendix J panel](../f002_party_codes) gives a mean of 1.352 across all 55,416 rows and a positive share of 79.8% among active rows. It selects parties based on electoral success and spans [five terms](../f001_term_alignment). Across all 35 parties in the cleaned file for the four study terms, the corresponding figures are 0.304 across 785,715 finite rows and 75.2% among 318,422 active rows. Seventy rows lack finite rates. These comparisons describe how the sample changes the baseline. They leave the close-election estimates unchanged.

## Reproduce

After restoring the inputs and running `make reproduce`, run `sh findings/f018_gap_baseline/run.sh` from the project root.

[check.R](check.R) · [baseline.csv](results/baseline.csv) · [run.sh](run.sh)

[Published excerpt](../../evidence/average.png) · [Source index](../../evidence/README.md)
