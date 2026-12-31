# Restrict the monthly figure to the mayor’s party

## Published evidence

[Article](https://doi.org/10.1017/S0003055423001168) · Appendix Q, Figure Q.1

> local incumbent party under female mayors and male mayors

## Implications

Of 15,665 party rows in the female-mayor group, 906 match a female winner alone. The chart includes opposition parties. Restricting to uniquely classified winner parties still gives a smaller third-year gap under women.

Appendix lines 680–698 join by municipality and year, without party. The complement also contains terms with no matching winner. Using harmonized party keys, the third-year average monthly gaps are 92.7 versus 126.6 per million, compared with 59.2 versus 81.3 on the original groups. These comparisons omit party-month histories absent from the monthly file. Unmatched rows remain unclassified.

## Reproduce

After restoring the inputs and running `make reproduce`, run `sh findings/f008_monthly_sample/run.sh` from the project root.

[check.R](check.R) · [counts.csv](results/counts.csv) · [months.csv](results/months.csv) · [run.sh](run.sh)
