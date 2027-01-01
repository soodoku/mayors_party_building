# What counts as a recruit after an earlier party switch?

The [abstract](../../evidence/abstract.png) describes “administrative data on party membership from 2004 to 2020.” Figure 4 measures recruitment into a particular party. A voter can be new to that party despite previously joining two others.

## What the cleaning does

1. [The original script](../../upstream/dataverse/2_scripts/code_wrangling_MemberGender.R#L65-L77) keeps the earliest record per voter ID within each party. That makes sense for first entry into that party. It prevents a mass renewal from looking like a surge in recruitment. It also means genuine returns after a break do not count.
2. [The history used to code switches](../../upstream/dataverse/2_scripts/code_wrangling_MemberGender.R#L99-L156) ends in 2016. The script identifies people with at least two entries from 2000 through 2016. It sets aside people with simultaneous entries.
3. [The update](../../upstream/dataverse/2_scripts/code_wrangling_MemberGender.R#L170-L177) removes those IDs across **all years**, then restores only the history through 2016 for people without tied dates. For example, joining A in 2006 and B in 2012 removes a first entry into C in 2018. A voter with only the 2012 entry keeps the same 2018 registration. A cutoff for observing switches thus changes who counts as a recruit.

A consistent implementation would keep the first-entry table intact and attach switch information by ID, party and entry date. Leave subsequent switching unknown where follow-up is unavailable. Flag ambiguous histories separately. The [missing-date issue](../f010_last_registrations) occurs later during aggregation.

## How far the data take us

[Across 17 raw files](raw.csv), the rule removes 121,630 of 1,392,972 first observed party registrations in 2017–20 (8.73%). These are registrations with a nonmissing ID and a valid date in the paper's window, before assigning gender or selecting races. The same person can enter several parties. The file counts separately how many later records the within-party rule already removed.

Only PDT and PHS have both files locally. For PDT, the retained 100,361 IDs match the cleaned file exactly after excluding 12,403 of 112,764 first registrations. PHS has zero eligible entries, so only PDT provides a positive cross-check. The other 15 counts follow from applying the code to the raw files and deposited switch histories.

The sensitivity check uses the original classifications for exact first names with one consistent, nonmissing label in the switcher file. The inferred labels agree with all 95,467 comparable retained PDT records. This checks consistency with the deposited coding. It cannot establish that a name correctly identifies a person's gender. Unmatched names stay unclassified.

## Implications for Figure 4

The [estimates](effects.csv) change only the 2016 election cohort. The first estimate column keeps the published election margins for estimation and bias correction. The second lets the software choose both again. Each estimate is the change in the male minus female recruitment gap per 1,000 voters when the woman narrowly wins.

| Records considered for addition | Eligible registrations | Labeled and matched to study party and municipality | Fixed margins | Reselected |
|---|---:|---:|---:|---:|
| Published | 0 | 0 | −0.790 | −0.790 |
| All excluded first entries | 121,630 | 1,172 | −0.757 | −0.746 |
| Screened | 119,564 | 1,153 | −0.759 | −0.749 |
| Screened and still marked REGULAR | 104,227 | 1,069 | −0.763 | −0.754 |

The within-party rule already removed 28,216 repeat records dated 2017–20. The screened version additionally excludes earlier simultaneous enrollments, tied first dates within a party, same-day entries across the 17 available files for the excluded IDs, and cancellations or disaffiliations dated on or before entry. Ties with unavailable parties can escape detection. A later exit still permits a genuine recruitment. Requiring REGULAR status for additions favors those who stayed, so the last row is a stress test.

The screened addition changes 235 of 3,445 analysis rows. The fixed estimate has a 95% interval of −1.281 to −0.237. **The narrower gap survives.** These are partial sensitivity checks. We have 17 of 35 raw party files, use deposited classifications where available and leave the other parties unchanged. No original records are overwritten.

## Reproduce

After the main reproduction, restore the [raw party files](inputs/raw.sha256), [two cleaned files](inputs/overlap.sha256) and [switcher history](../f010_last_registrations/switchers.sha256) under the listed paths. Run `make late` from the project root. [raw.R](raw.R) exports only aggregates. The matched counts precede the close-election window restriction. The 2016 race file can repeat a municipality and party, so each registration counts once in the matched totals even if it affects two rows.
