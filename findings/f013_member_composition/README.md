# Separate recruitment composition from who stays

## Published evidence

[Abstract, p. 1840](../../evidence/abstract.png) · [Tables C.1 and C.2](../../evidence/recruitment.png) · [Discussion, pp. 1850–51](https://doi.org/10.1017/S0003055423001168)

> women’s increased membership improves party resilience

The paper explicitly recognizes that the estimated reduction in exits is particularly strong for men. It also discusses inactive members who never deregister.

## Recruitment

In the female candidate's party, winning a close race changes the estimated recruitment gap by −0.790 per 1,000 voters (p = .003). That finding survives. Two other quantities answer different questions.

* **Share of recruits.** Among the 2,968 rows with recruits, women average 38.91% of new members. The estimated jump is +5.57 percentage points (95% interval +0.47 to +10.68, p = .032). This comparison excludes 477 zero-recruitment rows and conditions on recruitment after the election. The mean is descriptive, not the control mean at the cutoff.
* **Rate per 1,000 female voters.** The estimate is +0.209 (−1.053 to +1.470, p = .746). The corresponding estimate for men is −0.918 (−2.483 to +0.648). These use separately selected windows. The [common-window estimates](../f003_recruitment) also leave the change for women uncertain. A larger fraction of women among recruits can occur without a higher recruitment rate for women.

## Attrition

For each party, divide male exits and female exits by **all recruits** and add them. This exactly reproduces the paper's attrition outcome, including its zero convention for empty cohorts. Both components use the same 1,826 local rows and the same estimation and bias-correction windows as the total.

| Exits per 100 recruits | Estimate | 95% interval |
|---|---:|---:|
| Men | −4.03 | −7.90 to −0.16 |
| Women | −1.84 | −3.73 to +0.04 |
| Total | −5.87 | −10.52 to −1.23 |
| Men minus women | −2.19 | −6.11 to +1.74 |

The estimated male contribution is larger, but the difference is uncertain (p = .275). Comparing exits within each sex instead, the common-window difference is −2.79 points (p = .249). Fitting the difference within each race retains the covariance. Table C.2 estimates each rate on a different window, so subtracting the printed rates cannot recover either test.

The design compares narrow election wins and losses. It does not independently vary the share of recruits who are women. These results cannot establish how much of the decline came from a change in membership composition. The [timing check](../f009_switch_window) also finds that some switches occurred during the recruitment term.

## Reproduce

After restoring inputs, run `sh findings/f013_member_composition/run.sh`. These are exploratory checks using the paper's local regression and robust inference. No adjustment for testing multiple outcomes is applied.

[Script](check.R) · [Recruitment and exit rates](results/composition.csv) · [Additive contributions](results/contributions.csv)
