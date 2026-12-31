# Mayors and party building in Brazil

[APSR article](https://doi.org/10.1017/S0003055423001168) · [Replication deposit](https://doi.org/10.7910/DVN/TEQYCH) · [Original scripts](upstream/dataverse/2_scripts) · [Input hashes](upstream/dataverse/inputs.sha256)

## Computational reproduction

From the deposited analysis datasets, the main script generated all seven figures, Table 1 and five appendix tables. [All 22 rows](reproduction/results/rerun.csv) in C.1–C.5 matched the [publisher PDF extraction](reproduction/results/rd.csv), including estimates, intervals, p-values, bandwidths and effective sample sizes. All eight coefficients and their eight clustered standard errors matched in [Table J.1](reproduction/results/did.csv). The checks use printed precision.

The [runner](reproduction/run.R) invokes the analysis scripts individually in a fresh directory. The RStudio lookup reports a caught error outside RStudio. The working directory is already set. Figure K.3 is skipped when data_raw_PartyData.rds is unavailable. We have not rebuilt all raw membership histories or visually compared every figure. The review uses rdrobust 4.1.1. The original master script lists 0.99.8.

## Reproduce

Use R, Python 3, Poppler, curl and shasum. Run `make restore` then `make reproduce` from this directory. The lock records the working environment. The archived rdd 0.57 package is required for the density test. Fresh installation of every package remains unverified.

The original scripts came from the local softverse TEQYCH archive. Keep data local. Put the seven data_analysis files in data/1_data/analysis, the cleaned candidate and monthly and term membership datasets in data/1_data/cleaned, and Codebook.pdf, README.rtf and the two supplementary PDFs in data/1_data. Retain original filenames as listed in the manifest. The article and Cambridge supplement are downloaded to data/ if absent. The [previous review](https://github.com/in-rolls/brazil_membership) used printed cells alone. Its hypothetical decompositions are superseded by directly measured rates.
