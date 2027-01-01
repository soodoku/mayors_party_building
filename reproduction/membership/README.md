# Recount registrations from cleaned party files

[Figure 4](../../evidence/recruitment.png) reports a recruitment gap based on individual registrations. [The original aggregation](../../upstream/dataverse/2_scripts/code_wrangling_MemberGender.R#L208-L230) drops rows with missing switch dates. This matters because the last record for a person who switched parties has a missing date, while an ordinary record has an empty string.

Across the 14 available cleaned files, the recount matches the deposited female and male recruitment totals in **314,314 party, municipality and election combinations**, including zeros. In the same cells, the counts excluded because of missing switch dates match an independent reconstruction from the switcher file for each sex. Both checks use the deposited municipality codes and gender classifications.

| Registrations in matched cells | Women | Men | Total |
|---|---:|---:|---:|
| Counted | 1,300,579 | 1,792,472 | 3,093,051 |
| Missing switch date | 136,523 | 314,698 | 451,221 |

For example, in PDT after the 2012 election, 38,310 women and 51,950 men count as recruits. Another 9,981 women and 24,719 men have missing switch dates. These are registrations across municipalities. The [35-party estimate](../../findings/f010_last_registrations) already includes these exclusions in its sensitivity check.

After restoring the project inputs, put the files in [cleaned.sha256](cleaned.sha256) at the listed paths and run `make recount` from the repository root. [cleaned.R](cleaned.R) stops on any disagreement and writes [cleaned.csv](cleaned.csv) by party and election. This optional check starts after raw data processing. It cannot detect registrations removed before that stage.
