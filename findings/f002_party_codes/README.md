# Use consistent party identifiers on both sides of the panel join

## Published evidence

[Article](https://doi.org/10.1017/S0003055423001168) · Appendix J, sample definition

> won the mayorship at least once between 2000 and 2020

## Implications

After aligning years, harmonizing party codes expands the sample from 55,416 to 87,356 rows. The recruitment-gap contrast is −0.029 (SE 0.065). Holding the smaller sample fixed gives −0.047 (0.079).

The candidates script maps historical abbreviations onto the membership registry, including PMDB to MDB. The supplementary script joins on SIGLA_PARTIDO instead of Party. Compare the original codes, harmonized codes on common keys, and the enlarged sample. Both-gender winner flags remain possible and are counted separately. The historical mapping is the authors’ convention.

## Reproduce

After restoring the inputs and running `make reproduce`, run `sh findings/f002_party_codes/run.sh` from the project root.

[check.R](check.R) · [aliases.csv](results/aliases.csv) · [counts.csv](results/counts.csv) · [panel.csv](results/panel.csv) · [run.sh](run.sh)
