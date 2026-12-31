# Test whether women join at higher rates across the municipality

## Published evidence

[Article](https://doi.org/10.1017/S0003055423001168) · Abstract and Figure 4

> women’s increased membership

## Implications

The gap narrows across the 35 observed parties (−1.83 per 1,000, SE 0.85). The estimates for women (−0.37, SE 1.84) and men (−2.20, SE 2.20) are individually imprecise. These data cannot distinguish higher participation among women from shifts across parties or declines among men.

At the Figure 4 gap bandwidth, the female candidate’s party gains an estimated 0.76 female recruits per 1,000 female voters (SE 0.52). For the wider comparison, sum registrations across parties within municipality and term, then divide by the corresponding electorate. PSB is missing throughout. These are registrations, potentially multiple per person. This is an extension beyond the paper’s party-level outcome. The CSV also shows outcome-specific bandwidths, the two finalists combined, the winning party alone, the prior gap and the probability of any recruitment. Each regression clusters by municipality. The winning party changes identity at the cutoff.

## Reproduce

After restoring the inputs and running `make reproduce`, run `sh findings/f011_participation/run.sh` from the project root.

[check.R](check.R) · [results.csv](results.csv) · [run.sh](run.sh)
