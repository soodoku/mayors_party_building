# Trace missing terminal registrations through aggregation

## Published evidence

[Article](https://doi.org/10.1017/S0003055423001168) · Figure 4 and Appendix C.1

> Recruitment Rate, Female Mayors

## Implications

The reconstruction identifies 1,183,507 final registrations with known gender and matched keys that the complete-case rule excludes across 2004–16 election cohorts. Adding them back moves the gap from −0.790 to −0.758 at fixed bandwidth and −0.866 with bandwidth reselection. The central gap finding survives.

MemberGender lines 149–176 assign a missing next date to the last switcher record and an empty string to ordinary records. Lines 217–230 propagate missing values into the formula aggregation, which drops the entire row. Rebuild the recorded 944,961 switches cell by cell. Independently verify both retained and excluded counts for AVANTE. The count covers registrations across the party panel, not unique people or solely close races.

## Reproduce

After restoring the inputs and running `make reproduce`, run `sh findings/f010_last_registrations/run.sh` from the project root.

[check.R](check.R) · [gap.csv](results/gap.csv) · [omitted.csv](results/omitted.csv) · [run.sh](run.sh) · [switchers.sha256](switchers.sha256)
