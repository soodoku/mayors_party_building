# Compare nomination and recruitment in the same elections

## Published evidence

[Article](https://doi.org/10.1017/S0003055423001168) · Abstract, Figure 7 and pp. 1852–53 · Supplementary Tables C.4–C.5

> women are more likely to be promoted in constituencies where they most lower the gender gap in party membership.

## Implications

Figure 7 groups municipalities by **prior recruitment of women across all parties**. It sums earlier female recruits per 1,000 female voters and splits at each election year's median. Both panels compare narrow winners with narrow losers within each group. This can show where winning office helps women secure later nominations. It cannot tell whether a party rewarded an individual mayor for narrowing its recruitment gap.

For women, the nomination outcome is observed on 1,355 of 3,684 rows, all in 2004 and 2008. Missing prior recruitment removes 65 more. Panel B includes 3,445 rows through 2016. The two panels recompute their medians separately, moving 16 of 1,290 shared rows between groups.

The published low-recruitment nomination effect reproduces at +16.4 percentage points (95% interval +2.3 to +30.4). The corresponding recruitment result depends on which elections enter. Negative estimates mean a smaller male minus female recruitment gap per 1,000 voters of each sex.

| Low prior recruitment, women candidates | Local rows | Gap effect | 95% interval |
|---|---:|---:|---:|
| Published Panel B | 943 | −1.342 | −2.181 to −0.502 |
| Panel A sample and split, reselect bandwidths | 369 | −0.681 | −1.849 to +0.487 |
| Same elections and both bandwidths as Panel A | 452 | −0.273 | −1.226 to +0.680 |

Matching the elections leaves considerable uncertainty. These intervals allow meaningful narrowing. The matched comparison is a sensitivity check, since the bandwidths in the last row were chosen for nomination.

Among the 532 winning rows with both outcomes, 66 advanced. A linear regression comparing winners within election years associates a one-unit larger current gap with −0.044 percentage points in nomination probability (95% interval −0.827 to +0.739, p = .912). One row repeats. Across 531 distinct races, p = .910 for the current gap and .355 for narrowing since the previous term. These descriptive checks use conventional standard errors. Neither observed gaps nor changes isolate a mayor's contribution.

## Reproduce

After restoring inputs and running `make reproduce`, run `sh findings/f014_advancement/run.sh` from the project root. See [construction](../../upstream/dataverse/2_scripts/code_wrangling_RDD.R#L56-L81) and [panel splits](../../upstream/dataverse/2_scripts/code_analysis.R#L204-L242).

[check.R](check.R) · [coverage.csv](coverage.csv) · [effects.csv](effects.csv) · [results.csv](results.csv) · [run.sh](run.sh)

[Published excerpt](../../evidence/figure7.png) · [Source index](../../evidence/README.md)
