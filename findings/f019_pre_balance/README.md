# Compare the recruitment gap before and after the election

## Published evidence

[Article](https://doi.org/10.1017/S0003055423001168) · Appendix D, Table D.1

> All of the p-values were greater than 0.05

## Implications

The prior-term gap in female candidates’ parties shows a jump of −0.342 recruits per 1,000 at the election threshold (95% interval −1.247 to +0.562, p = .458). This is consistent with balance and also allows sizable differences. Dividing by the post-election estimate of −0.790 gives 43%, but these estimates use different election margins. In the post-election window, the prior estimate is −0.170, or 22% of the post estimate. Neither ratio measures bias.

The check subtracts each party’s prior gap from its subsequent gap before fitting the same local regression. This accounts for the relationship between the two measurements. With the window selected for change, the estimated jump is **−0.617** (95% interval −1.581 to +0.348, p = .210). Fixing both estimation and bias-correction windows to the published post-election choices gives −0.620 (p = .139). The direction holds. Taking differences adds uncertainty and does not establish a preexisting imbalance or invalidate the estimate in levels.

## Reproduce

After restoring the inputs and running `make reproduce`, run `sh findings/f019_pre_balance/run.sh` from the project root. In the output, `spec` identifies the outcome used to select the windows and `name` identifies the outcome tested.

[check.R](check.R) · [balance.csv](results/balance.csv) · [run.sh](run.sh)

[Published excerpt](../../evidence/balance.png) · [Source index](../../evidence/README.md)
