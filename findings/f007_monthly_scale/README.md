# Reconcile the monthly chart’s units

## Published evidence

[Article](https://doi.org/10.1017/S0003055423001168) · Appendix Q, Figure Q.1

> Recruits per Million Voters

## Implications

The chart multiplies rates by 100,000. Values per million are ten times the plotted heights. This leaves relative patterns unchanged.

Appendix lines 691–701 supply the multiplier and label. Recompute all 48 months for each original group and check the factor of ten for both women and the gap.

## Reproduce

After restoring the inputs and running `make reproduce`, run `sh findings/f007_monthly_scale/run.sh` from the project root.

[check.R](check.R) · [scale.csv](results/scale.csv) · [run.sh](run.sh)
