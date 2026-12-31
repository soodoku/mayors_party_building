# Measure women’s and men’s recruitment on the same close races

## Published evidence

[Article](https://doi.org/10.1017/S0003055423001168) · Figure 4 and Appendix C.1

> Gender Gap in Recruitment

## Implications

At the published gap bandwidth, women’s recruitment rises 0.764 and men’s falls 0.027 per 1,000. At the total-rate bandwidth the estimates are +0.145 and −0.853. Both comparisons show a narrower gap. Neither precisely identifies its composition.

Match by municipality, party and term. Verify both the total and the gap before fitting the two rates directly. Use the same estimation and bias bandwidths for all four outcomes within each comparison. In 2,361 observations the interval for women is −0.275 to +1.802. Recombining the two rates recovers the fitted gap. Separate bandwidths cannot be used for this identity.

## Reproduce

After restoring the inputs and running `make reproduce`, run `sh findings/f003_recruitment/run.sh` from the project root.

[check.R](check.R) · [recruitment.csv](results/recruitment.csv) · [run.sh](run.sh)
