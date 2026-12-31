# Mayors and party building in Brazil

[APSR article](https://doi.org/10.1017/S0003055423001168) · [Replication deposit](https://doi.org/10.7910/DVN/TEQYCH) · [Original scripts](upstream/dataverse/2_scripts) · [Input hashes](upstream/dataverse/inputs.sha256)

The original Goyal and Sells replication scripts come from [Harvard Dataverse](https://doi.org/10.7910/DVN/TEQYCH). The [DataCite record](https://api.datacite.org/dois/10.7910/DVN/TEQYCH) lists CC0 for that deposit. This independent review keeps the analysis datasets local.

## Computational reproduction

From the deposited analysis datasets, the main script generated all seven figures, Table 1 and five appendix tables. [All 22 rows](reproduction/results/rerun.csv) in C.1–C.5 matched the [publisher PDF extraction](reproduction/results/rd.csv), including estimates, intervals, p-values, bandwidths and effective sample sizes. All eight coefficients and their eight clustered standard errors matched in [Table J.1](reproduction/results/did.csv). The checks use printed precision.

The [runner](reproduction/run.R) invokes the analysis scripts individually in a fresh directory. The RStudio lookup reports a caught error outside RStudio. The working directory is already set. Figure K.3 is skipped when data_raw_PartyData.rds is unavailable. We have not rebuilt all raw membership histories or visually compared every figure. The review uses rdrobust 4.1.1. The original master script lists 0.99.8.

## Reproduce

Use R, Python 3, Poppler, curl and shasum. Run `make restore` then `make reproduce` from this directory. The lock records the working environment. The archived rdd 0.57 package is required for the density test. Fresh installation of every package remains unverified.

The original scripts came from the local softverse TEQYCH archive. Keep data local. Put the seven data_analysis files in data/1_data/analysis, the cleaned candidate and monthly and term membership datasets in data/1_data/cleaned, and Codebook.pdf, README.rtf and the two supplementary PDFs in data/1_data. Retain original filenames as listed in the manifest. The article and Cambridge supplement are downloaded to data/ if absent.

## Evidence by consequence

The election calendar changes Appendix J substantially. The main close-election result for the recruitment gap survives the data checks below. Ranking reflects my assessment of consequences. The final column distinguishes checks of interpretation from changes to the data.

| Evidence | PR | Implications |
|---|---|---|
| [Align recruitment with the election preceding each term](findings/f001_term_alignment) | [#3](https://github.com/in-rolls/mayors_party_building/pull/3) | The female-minus-male mayor contrast changes from −0.990 (SE 0.118) to −0.010 (0.080) per 1,000. The contrast in women’s recruitment changes from +0.514 (0.214) to −0.177 (0.143). Appendix J no longer supplies independent support for a boost. Figure 4 uses another join. |
| [Test the published female and male mayor effects against each other](findings/f012_direct_test) | [#26](https://github.com/in-rolls/mayors_party_building/pull/26) | The published effects on the gender gap differ by −0.657 recruits per 1,000 (SE 0.427, 95% interval −1.494 to +0.179, p = .123). The gap narrows in female candidates’ parties. This direct comparison leaves uncertainty about whether it narrows more than in male candidates’ parties. |
| [Test whether women join at higher rates across the municipality](findings/f011_participation) | [#24](https://github.com/in-rolls/mayors_party_building/pull/24) | The gap narrows across the 35 observed parties (−1.83 per 1,000, SE 0.85). The estimates for women (−0.37, SE 1.84) and men (−2.20, SE 2.20) are individually imprecise. These data cannot distinguish higher participation among women from shifts across parties or declines among men. |
| [Distinguish same-term switches from subsequent-term exits](findings/f009_switch_window) | [#19](https://github.com/in-rolls/mayors_party_building/pull/19) | Of 944,961 switches in the four analysis cohorts, 269,706 occurred in the recruitment term. No switches were recorded for the 2016 cohort. Removing that cohort and counting only later-term switches moves the attrition estimate from −5.87 to −4.24 points (SE 2.58). |
| [Trace missing terminal registrations through aggregation](findings/f010_last_registrations) | [#21](https://github.com/in-rolls/mayors_party_building/pull/21) | The reconstruction identifies 1,183,507 final registrations with known gender and matched keys that the complete-case rule excludes across 2004–16 election cohorts. Adding them back moves the gap from −0.790 to −0.758 at fixed bandwidth and −0.866 with bandwidth reselection. The central gap finding survives. |
| [Restrict the monthly figure to the mayor’s party](findings/f008_monthly_sample) | [#17](https://github.com/in-rolls/mayors_party_building/pull/17) | Of 15,665 party rows in the female-mayor group, 906 match a female winner alone. The chart includes opposition parties. Restricting to uniquely classified winner parties still gives a smaller third-year gap under women. |
| [Compare the two parties within each close election](findings/f004_paired_gap) | [#9](https://github.com/in-rolls/mayors_party_building/pull/9) | In races with both outcomes observed, the direct difference is −0.828 per 1,000 (95% interval −1.884 to +0.227). The narrower gap in female candidates’ parties reproduces. Evidence that the two effects differ is weaker. |
| [Measure women’s and men’s recruitment on the same close races](findings/f003_recruitment) | [#7](https://github.com/in-rolls/mayors_party_building/pull/7) | At the published gap bandwidth, women’s recruitment rises 0.764 and men’s falls 0.027 per 1,000. At the total-rate bandwidth the estimates are +0.145 and −0.853. Both comparisons show a narrower gap. Neither precisely identifies its composition. |
| [Use consistent party identifiers on both sides of the panel join](findings/f002_party_codes) | [#5](https://github.com/in-rolls/mayors_party_building/pull/5) | After aligning years, harmonizing party codes expands the sample from 55,416 to 87,356 rows. The recruitment-gap contrast is −0.029 (SE 0.065). Holding the smaller sample fixed gives −0.047 (0.079). |
| [Separate zero recruitment from observed retention](findings/f005_attrition) | [#11](https://github.com/in-rolls/mayors_party_building/pull/11) | In 477 of 3,445 rows no member was recruited. Restricting to positive recruitment changes the attrition estimate from −5.87 to −6.51 points at the same bandwidth. The direction survives. |
| [Reconcile the monthly chart’s units](findings/f007_monthly_scale) | [#15](https://github.com/in-rolls/mayors_party_building/pull/15) | The chart multiplies rates by 100,000. Values per million are ten times the plotted heights. This leaves relative patterns unchanged. |
| [Count repeated municipality elections once](findings/f006_duplicate_races) | [#13](https://github.com/in-rolls/mayors_party_building/pull/13) | Both files contain 3,684 rows for 3,680 distinct elections. Removing four exact copies changes the women’s gap estimate from −0.790 to −0.793. This is a small change. |

Run `make check` for the full review. Include data_cleaned_Switchers.rds under data/1_data/cleaned and data_cleaned_filiados_AVANTE.rds under data/1_data/cleaned/membership_data. Both have checksums in findings. Shared code is in R/. Each finding contains a quotation, a script and results. The AVANTE check covers one party. We have not rebuilt the entire roster from raw files.
