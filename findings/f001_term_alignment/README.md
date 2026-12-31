# Align recruitment with the election preceding each term

## Published evidence

[Article](https://doi.org/10.1017/S0003055423001168) · Appendix J, Table J.1

> having a female mayor in office reduced the gender gap in recruitment

## Implications

The female-minus-male mayor contrast changes from −0.990 (SE 0.118) to −0.010 (0.080) per 1,000. The contrast in women’s recruitment changes from +0.514 (0.214) to −0.177 (0.143). Appendix J no longer supplies independent support for a boost. Figure 4 uses another join.

MemberGender lines 77 and 210 label 2005–08 as 2004. Supplementary lines 141–163 add four before matching the winner. The candidate file ends in 2016, so all 11,088 rows labeled 2020 are coded as opposition. The check reproduces all nine columns on all 55,416 rows, then removes the four-year shift without changing the sample or outcomes. With just the three common interior periods, the gap contrast moves from −0.758 to −0.056. AVANTE’s recorded joining dates independently confirm the calendar. Its date counts are before aggregation exclusions.

## Reproduce

After restoring the inputs and running `make reproduce`, run `sh findings/f001_term_alignment/run.sh` from the project root.

[check.R](check.R) · [date.sha256](date.sha256) · [dates.R](dates.R) · [avante_dates.csv](results/avante_dates.csv) · [counts.csv](results/counts.csv) · [overlap.csv](results/overlap.csv) · [panel.csv](results/panel.csv) · [run.sh](run.sh)
