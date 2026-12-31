# Count repeated municipality elections once

## Published evidence

[Article](https://doi.org/10.1017/S0003055423001168) · Appendix C.1

> Gender Gap, Female Mayors

## Implications

Both files contain 3,684 rows for 3,680 distinct elections. Removing four exact copies changes the women’s gap estimate from −0.790 to −0.793. This is a small change.

Each repeated municipality-year duplicates all fields in both files. The identical rows have opposite candidate margins across files. Report keys and reselect bandwidths after deduplication. This does not locate the upstream join that caused duplication.

## Reproduce

After restoring the inputs and running `make reproduce`, run `sh findings/f006_duplicate_races/run.sh` from the project root.

[check.R](check.R) · [comparison.csv](results/comparison.csv) · [keys.csv](results/keys.csv) · [run.sh](run.sh)
