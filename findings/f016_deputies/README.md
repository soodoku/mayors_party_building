# Distinguish a midterm candidacy from leaving Congress

## Published evidence

[Article](https://doi.org/10.1017/S0003055423001168), p. 1844, Table O.1

> end their congressional terms early

## Implications

The [code](../../upstream/dataverse/2_scripts/code_wrangling_Supplementary.R#L233-L259) checks for a mayoral candidacy two years later. It observes neither resignation nor motive. The reported 35% relative difference reproduces for candidacies, 40/260 women versus 263/2,308 men (15.4% versus 11.4%, two-sided Fisher p = .067).

All 513 rows from 2018 receive two negative outcomes. The [source coverage](coverage.csv) shows neither the 2020 mayoral election nor the 2022 federal election. Excluding 2018 and removing two duplicate rows **strengthens** the candidacy difference to 40/183 versus 262/1,870 (21.9% versus 14.0%, p = .006). Fisher tests here treat deputy terms as independent. Repeated terms for the same person limit this interpretation.

[Table O.1's calculation](../../upstream/dataverse/2_scripts/code_appendix.R#L638-L653) divides federal reruns by the number who skipped the mayoral race, then subtracts that percentage and the all-deputy mayoral percentage from 100. Mixing denominators gives an incorrect residual. The export also passes the donations object to the table writer.

| Deputy terms | Women | Men |
|---|---:|---:|
| Published federal rerun among those skipping mayoral race | 48.2% | 61.2% |
| Federal rerun without a mayoral run, all rows | 40.8% | 54.2% |
| Neither race, all rows | 43.8% | 34.4% |
| Any federal rerun, observed cohorts after deduplication | 73.2% | 75.3% |

Both races are possible. In the observed cohorts, 28 women and 159 men ran for both. These records cover federal deputies generally, without requiring prior service as mayor.

## Reproduce

After restoring both the career shifts and cleaned candidates files run `sh findings/f016_deputies/run.sh` at the project root.

[check.R](check.R) · [results.csv](results.csv) · [run.sh](run.sh)

[Published excerpt](../../evidence/deputies.png) · [Source index](../../evidence/README.md)
