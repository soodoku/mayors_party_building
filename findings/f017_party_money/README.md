# Separate reported transfers from direct party funds

## Published evidence

[Article](https://doi.org/10.1017/S0003055423001168), p. 1844, Table N.2

> greater financial support from their parties

## Implications

[Table N.2](../../upstream/dataverse/2_scripts/code_appendix.R#L613-L632) uses transfers from other candidates or committees. The [construction script](../../upstream/dataverse/2_scripts/code_wrangling_Supplementary.R#L217-L229) records money classified as political party resources separately. Both means are higher for women in the available data on former mayors. Neither field by itself measures party preference.

| Thousands of reais | Women (26) | Men (225) |
|---|---:|---:|
| Published transfers, mean | 108.7 | 47.8 |
| Published transfers, median | 1.0 | 3.2 |
| Direct party funds, mean | 253.2 | 165.5 |
| Direct party funds, median | 38.1 | 4.8 |

Two women account for 72.4% of the women's reported transfers. Omitting them lowers the women's mean to 32.5. Removing the two largest amounts from each group gives 32.5 versus 38.1. Removing roughly the same fraction from each group (2 women and 17 men) gives 32.5 versus 14.9. These checks show sensitivity to unusually large receipts and the rule chosen to omit them. There is no evidence here that those receipts are erroneous.

A two-sided Wilcoxon rank-sum test gives p = .572 for transfers and .506 for party funds. This compares ranks and does not test equality of means.

## Reproduce

After restoring the inputs run `sh findings/f017_party_money/run.sh` at the project root. The CSV records amounts in reais.

[check.R](check.R) · [results.csv](results.csv) · [run.sh](run.sh)

[Published excerpt](../../evidence/transfers.png) · [Source index](../../evidence/README.md)
