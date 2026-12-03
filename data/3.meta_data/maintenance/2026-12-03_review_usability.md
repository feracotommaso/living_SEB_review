# Country recovery and public coding-note maintenance

Prepared on 2026-12-03 for local review. No publication or deployment is part of this update.

## Country evidence

| Paper | Previous value | Recovered countries / territories | Evidence and limits |
| --- | --- | --- | --- |
| 0027 | mixed | Australia; Canada; Germany; Ireland; New Zealand; United Kingdom; United States; other unspecified countries | Main PDF pp.3-4. These are the explicitly identified countries across samples. Internet samples also include unnamed countries and missing geographical information; this is not an exhaustive geographical distribution. |
| 0042 | mixed | Germany; Italy; United States | The main PDF p.5 describes the constituent cohorts without naming countries. The first author's [YLC presentation](https://feracotommaso.github.io/Slides/YLC/YLC_slides.html), section “Normative skill change”, identifies IT/US/GER for the same N=4106 cohort. Country membership is recovered from this explicit statement, not affiliations. No participant counts or other descriptives are changed. |
| 0061 | mixed | Italy; United States | Main PDF p.2, Participants. Recruitment is explicitly described for both countries. |
| 0080 | mixed | Israel; Italy; Spain | Main PDF p.4, section 3.1. The source reports 126/65/128 participants respectively. |
| 0138 | mixed | Austria; Germany; Switzerland; other unspecified countries | PDF p.7 (printed p.6): residence, 26%/26%/47%, plus 1% in other countries. Italian nationality is reported separately and is not evidence of residence in Italy. The nationality percentages are not treated as an exclusive geographical distribution. |
| 0150 | mixed | 132 identified countries / territories, plus unresolved entries | Original SAV Country field in the previously approved 30,719-person analytic cohort. The existing exclusion of 596 H-prefixed overlapping IDs is reused only to identify the relevant cohort; no new exclusions are applied. The complete list is in the recovery CSV and the article card. Country entries are self-reported, not independently verified residence. |

The 0150 list uses case-insensitive exact names and an explicit, versioned alias dictionary. Names of UK constituent countries are grouped under United Kingdom. Ambiguous replies, non-country regions, addresses and uninterpretable entries are not guessed; Antarctica is excluded from the country-name vocabulary. No state, ZIP code or institutional affiliation is used to infer missing countries. There are 9,925 matched entries, 20,142 blank entries and 652 unresolved nonblank entries in this retained cohort. These figures describe country-field interpretability, not participant exclusions. Person-level replies and identifiers remain private and Git-ignored.

`config/coding/2026-12-03_country_recovery.csv` records the six recovered lists, source locators and evidence. `config/coding/country_name_dictionary.csv` records the exact vocabulary/aliases used for 0150. The dictionary was initialized from the installed maps ISO3166 names, with explicitly listed common-name aliases; it is versioned so reproduction does not depend on later package vocabulary changes. Source checksums and evidence also appear in the canonical coding sources/evidence tables. Original retrieval dates remain unknown where not documented; consultation on 2026-12-03 is not substituted for a download date.

## Coding notes and scope

All nonempty current notes were reviewed. Forty-two records receive editorial changes, including removal of the internal short-form extraction question for 0027, obsolete acquisition headings, approval-history prefixes and informal shorthand. Notes for the review-only article 0023 are shared across its historical rows by the general coding interface. Methodological limitations, missing data, overlap, measurement differences and unresolved author clarifications remain explicit. Scientific inclusion/exclusion decisions are unchanged.

The versioned `2026-12-03_review_usability_changes.csv` retains the exact original and revised values. Detailed extraction scripts and historical audits remain in place. The update is reproducible with `scripts/coding/04_review_usability_2026_12.R`: its default prepares the comparison; `--apply` imports the authorized cells through the general workbook and calls `workflow.R` for integration. It refuses to overwrite an edited workbook.

CSV remains canonical; the coding, review and quantitative metadata XLSX files are generated interfaces. The coding workbook now allows country maintenance for review-only articles; quantitative countries are edited per sample, with their union displayed at article level. Both JSON import routes retain explicit country lists instead of collapsing new multiple-country inputs to `mixed`.

The integration retained 54 review articles and 40 quantitative matrices. All matrix-file SHA256 hashes were unchanged. The only changes to analytical metadata were country strings and public notes: no correlations, reference Ns, participant membership, bibliographic dates or eligibility decisions changed. The existing local manual backup was refreshed and verified by the workflow.
