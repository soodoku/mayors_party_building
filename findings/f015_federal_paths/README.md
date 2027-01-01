# Compare federal election outcomes and donations within election years

## Published evidence

[Article](https://doi.org/10.1017/S0003055423001168), p. 1844, Tables M.1 and N.1

> three times less likely to win

> 37% less campaign donations

## Implications

Both pooled comparisons reproduce for candidates without a recorded local win. The differences vary sharply over time. The first ratio compares men's win rates to women's. The second compares women's mean donations to men's among rows with recorded amounts.

| Year | Women winning | Men winning | Win rate ratio | Donation ratio |
|---|---:|---:|---:|---:|
| 2002 | 40/506 | 443/3,817 | 1.47 | unavailable |
| 2006 | 17/581 | 131/3,388 | 1.32 | unavailable |
| 2010 | 12/1,167 | 117/2,981 | 3.82 | 0.51 |
| 2014 | 16/1,964 | 95/3,029 | 3.85 | 0.30 |
| 2018 | 28/2,380 | 108/3,820 | 2.40 | 1.04 |
| Pooled | 113/6,598 | 894/17,035 | 3.06 | 0.63 |

[Construction](../../upstream/dataverse/2_scripts/code_wrangling_Supplementary.R#L191-L227) takes the first observed federal run per identifier. The window starts in 2002 for federal races, so earlier candidacies cannot be ruled out. The file has 26,619 rows and 58 repeated identifiers beyond their first row. Omitting 2002 gives a pooled win rate ratio of 2.85. [Table M.1](../../upstream/dataverse/2_scripts/code_appendix.R#L565-L585) labels the ratio of rounded rates an odds ratio. The actual pooled odds ratio is 3.18.

The denominator includes 295 women coded `#NE#` and 78 with explicit registration denials in 2010. Together they account for 32% of those 1,167 rows. The placeholder alone does not establish why a result is missing. These changes in composition cannot identify a quota effect.

[Table N.1](../../upstream/dataverse/2_scripts/code_appendix.R#L589-L609) averages available amounts for 3,859 women and 7,433 men. In 2018 women's median was R$10,000 versus R$6,763 for men, 48% higher. These selected samples cannot establish how holding office changes fundraising.

## Reproduce

After restoring the inputs run `sh findings/f015_federal_paths/run.sh` at the project root.

[check.R](check.R) · [results.csv](results.csv) · [run.sh](run.sh)

[Published excerpt](../../evidence/winning.png) · [Source index](../../evidence/README.md)
