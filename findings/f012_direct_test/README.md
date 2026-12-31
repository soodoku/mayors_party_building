# Test the published female and male mayor effects against each other

## Published evidence

[Article](https://doi.org/10.1017/S0003055423001168) · Figure 4B, p. 1849

> significant difference in how the two types of mayors affect the gender composition of their parties’ recruits

## Implications

The published effects on the gender gap differ by −0.657 recruits per 1,000 (SE 0.427, 95% interval −1.494 to +0.179, p = .123). The gap narrows in female candidates’ parties. This direct comparison leaves uncertainty about whether it narrows more than in male candidates’ parties.

Keep each published sample and bandwidth. Subtract the two bias-corrected estimates. Drop each of 2,244 municipalities in turn from both fits together to account for shared races and repeat elections. The jackknife standard error uses the dispersion of these differences, holding bandwidths fixed. Check the full fits and the three most influential omissions per fit against rdrobust. The interval uses a normal approximation. The common-sample comparison in finding 4 gives a similar p-value. Neither test establishes equal effects.

## Reproduce

After restoring the inputs and running `make reproduce`, run `sh findings/f012_direct_test/run.sh` from the project root.

[check.R](check.R) · [results.csv](results.csv) · [run.sh](run.sh)
