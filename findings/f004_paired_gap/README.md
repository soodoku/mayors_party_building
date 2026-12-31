# Compare the two parties within each close election

## Published evidence

[Article](https://doi.org/10.1017/S0003055423001168) · Figure 4, panel B and surrounding text

> significant difference in how the two types of mayors affect the gender composition of their parties’ recruits

## Implications

In races with both outcomes observed, the direct difference is −0.828 per 1,000 (95% interval −1.884 to +0.227). The narrower gap in female candidates’ parties reproduces. Evidence that the two effects differ is weaker.

The running variables have opposite signs. As the woman crosses zero, her party wins and the opposing party loses, so the discontinuity in the sum is the difference in own-win effects. The check uses common races and bandwidths and clusters by municipality. This changes the sample relative to C.1. Both published bandwidth choices also yield intervals spanning zero.

## Reproduce

After restoring the inputs and running `make reproduce`, run `sh findings/f004_paired_gap/run.sh` from the project root.

[check.R](check.R) · [paired.csv](results/paired.csv) · [run.sh](run.sh)
