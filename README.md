# Cancer in Indonesia’s JKN, 2015-2024

ARC Working Paper No. 23, version 1 (29 November 2026). ARC Research Center, Non-Communicable Diseases. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/23/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-023-cancer/releases/tag/v1) (ARC-WP-023-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Cancer affects hundreds of thousands of people in Indonesia each year, and national estimates indicate a large need for diagnosis and treatment (International Agency for Research on Cancer, 2026). Jaminan Kesehatan Nasional (JKN), the national health insurance scheme, covers most of the Indonesian population. Little is known from JKN claims about the number of people receiving cancer care, the cancers most often recorded, patients’ routes into hospital care, care costs or equality of access between members. The analysis described cancer in JKN claims from 2015 to 2024. Eight questions covered the size and trend of the population served, patient profile and geography, care pathways and treatment, hospital care and outcomes, spending, inequality and the difference from community prevalence.

<details><summary>Abstract</summary>

Background. Cancer affects hundreds of thousands of people in Indonesia each year, and national estimates indicate a large need for diagnosis and treatment (International Agency for Research on Cancer, 2026). Jaminan Kesehatan Nasional (JKN), the national health insurance scheme, covers most of the Indonesian population. Little is known from JKN claims about the number of people receiving cancer care, the cancers most often recorded, patients’ routes into hospital care, care costs or equality of access between members. The analysis described cancer in JKN claims from 2015 to 2024. Eight questions covered the size and trend of the population served, patient profile and geography, care pathways and treatment, hospital care and outcomes, spending, inequality and the difference from community prevalence.

Methods. The analysis used the regular sample of the BPJS Kesehatan Sample Data (about one per cent of members), weighted to national projections. A patient was a member with at least one claim coded ICD-10 C00 to C97. The cohort included 36,589 patients among 2,590,751 sampled members. The analysis described patients served per 100,000 members, cancer site, level of care and referral, and treatment modality. Among 35,254 patients with a hospital claim, the analysis described length of stay, readmission, recorded death and comorbidity. The analysis also described hospital spending on the verified amount, inequality by membership segment and island, and the difference from diagnosed cancer prevalence in the 2018 Riskesdas survey. A second count from individual claims reproduced the summary-table cohort. The rebuilt definitions matched 131 of 142 values from an earlier calculation of the same data. The descriptive analysis interprets the exhibits in light of the framework’s seven hypotheses.

Findings. The weighted number of patients served rose from 257,347 in 2015 to 644,117 in 2024, while the served rate rose from 164.1 to 231.8 per 100,000 members. Breast cancer accounted for 22.4% of patients. Hospital claims alone recorded 49.4% of patients. Among hospital patients, 47.2% had a claim for surgery or a procedure, 18.4% for chemotherapy and 7.4% for radiotherapy. The share of admissions followed by another admission within 30 days was 46.2%. Spending on the verified amount reached IDR 6,739 billion in 2024, equal to 5.23% of the scheme’s hospital spending, and the costliest 10% of patients accounted for 54.5% of spending. The served rate for self-paying members was 4.0 times the rate for members subsidised by the national budget, while the served rate varied 6.9-fold between provinces. Over the decade, JKN served 9.64 patients per 1,000 members, against a community prevalence of 1.79 per 1,000.

Interpretation. JKN pays for a growing volume of cancer care, centred on hospital outpatient treatment, and use differs between membership segments and islands in the direction of the inverse care law. The served rate is a floor under the disease because people who are undiagnosed or treated outside the scheme are absent. Claims record no stage, diagnosis date or survival, so the analysis cannot establish whether care is early or effective. Radiotherapy reaches few patients, and claims record almost no palliative care. The served rate in 2015 and 2016 is low against 2017 because two diagnosis fields contain no cancer code in those years. The rate denominators lack a verified source, so the rates support comparisons but cannot establish national levels. The served rate by membership segment and province, the share of hospital patients with radiotherapy, the share of hospital claims with a referral link and the share of spending taken by the costliest patients would show whether access improves.

Keywords: cancer; national health insurance; claims data; radiotherapy; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_cancer_jkn_EN.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (19 scripts in R, with the style files of the render; 23 files in all). |
| `outputs/` | 3 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 117 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `bit64`, `dplyr`, `ggplot2`, `ggrepel`, `gt`, `haven`, `jsonlite`, `knitr`, `lubridate`, `openxlsx`, `scales`, `stringr`, `tibble`, `tidyr`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`, `code/R/sql_engine/01_engine_cancer.R`, `code/R/sql_engine/02_engine_cost_fkl48.R`.
5. The render reads intermediate files written by the analysis steps (`cancer_jkn_aggregates.rds`, `cancer_jkn_cost_fkl48.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render report_cancer_jkn_EN.qmd`. The header comment of `report_cancer_jkn_EN.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/23/ and update the suppression first.

## Disclosure control in the code

No count of people, claims, episodes or deaths under 10 may reach the paper, and the code enforces the rule each time
the paper is rendered, not only in this version:

- `code/R/sdc.R` is sourced by the number register: a registered count of 1 to 9 prints as "fewer than 10" in the text
  (numbers that are not counts of people, such as medians of days or numbers of checks, are listed in `SDC_KEEP`), and
  `sdc_fold()` folds the categories of a bar chart that hold fewer than 10 into a larger category;
- `paper/disclosure/gate.py` runs after every render (post-render step in `paper/_quarto.yml`). In every table it
  writes a count under 10 as `<10`, a value computed from it as `n<10`, and a further cell as `withheld` where a total
  or another printed number would reveal the hidden count by subtraction; it then stops the render with an error when a
  count under 10 is still written in the text or in a figure label. The phrases it accepts (proportions, category labels,
  definitions) are listed in `paper/disclosure/allow.json`;
- `.github/workflows/disclosure.yml` runs the same gate on every push and pull request (`gate.py --tree .`).

The gate needs Python 3 with `beautifulsoup4` (`pip install -r paper/disclosure/requirements.txt`).

## Disclosure check of the tables

Every table of the analysis was checked before it entered `outputs/`, and anything the check could not verify was left out. A table is kept only when it holds aggregates, with no row-level or person-level column; when every row that carries a number also carries the raw number of people it describes and that number is 10 or more; when every count cell is 10 or more; when no share implies a group of fewer than 10 people; and when no cell can be recovered by subtracting it from a total or from another published number of the paper or of another table.

<details><summary>Tables in outputs/ (3)</summary>

- `outputs/tables/L0_CohortFlow.csv`
- `outputs/tables/framework_fig1.csv`
- `outputs/tables/median-cost-per-patient-090_fig1.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (117)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/A_AgeSex.csv`
- `tables/A_District.csv`
- `tables/A_GeoIsland.csv`
- `tables/A_GeoProv.csv`
- `tables/A_Incidence.csv`
- `tables/A_PrevYear.csv`
- `tables/A_Site2024.csv`
- `tables/A_SiteTotal.csv`
- `tables/A_SiteYear.csv`
- `tables/A_TopICD3.csv`
- `tables/B_Coverage.csv`
- `tables/B_FktpDx.csv`
- `tables/B_FktpYear.csv`
- `tables/C_Emergency.csv`
- `tables/C_HospClass.csv`
- `tables/C_LOS.csv`
- `tables/C_Ownership.csv`
- `tables/C_Severity.csv`
- `tables/C_UtilYear.csv`
- `tables/D_RefGateLevel.csv`
- `tables/D_ReferralGeo.csv`
- `tables/D_ReferralRate.csv`
- `tables/D_Referrer.csv`
- `tables/E_MFgeo.csv`
- `tables/E_MFgeoProv.csv`
- `tables/E_ServiceDeserts.csv`
- `tables/F_LateFirstInp.csv`
- `tables/F_LateSevereSite.csv`
- `tables/F_LateSevereYear.csv`
- `tables/F_ModalityPt.csv`
- `tables/F_ModalitySite.csv`
- `tables/F_ModalityTotal.csv`
- `tables/F_MortSite.csv`
- `tables/F_MortYear.csv`
- `tables/F_PaedCost.csv`
- `tables/F_PaedSites.csv`
- `tables/F_Palliative.csv`
- `tables/F_Readmit30.csv`
- `tables/F_Readmit30Site.csv`
- `tables/G_Comorbid.csv`
- `tables/G_ComorbidCount.csv`
- `tables/H_CBGtop.csv`
- `tables/H_CancerShare.csv`
- `tables/H_CostSetting.csv`
- `tables/H_CostSite.csv`
- `tables/H_CostYear.csv`
- `tables/H_Pareto.csv`
- `tables/I_AgeStdSeg.csv`
- `tables/I_ConcIndex.csv`
- `tables/I_EquityIsland.csv`
- `tables/I_EquitySegment.csv`
- `tables/I_SESgradTest.csv`
- `tables/I_SESgradient.csv`
- `tables/J_RiskesdasNat.csv`
- `tables/J_RiskesdasProv.csv`
- `tables/L0_Design.csv`
- `tables/L0_Excluded.csv`
- `tables/Summary.csv`
- `tables/Tabel1_Karakteristik.csv`
- `tables/a-3-latest-year-snapshot-2024-020_fig1.csv`
- `tables/a-4-age-sex-structure-022_fig1.csv`
- `tables/admission-via-ed-per-year-043_fig1.csv`
- `tables/age-standardised-burden-ratio-i7-098_fig1.csv`
- `tables/b-1-cancer-related-fktp-contacts-per-yea-029_fig1.csv`
- `tables/b-2-cancer-sites-appearing-at-fktp-031_fig1.csv`
- `tables/b-3-fktp-fkrtl-coverage-pattern-033_fig1.csv`
- `tables/c-2-length-of-stay-los-per-cancer-site-037_fig1.csv`
- `tables/cancer-share-of-jkn-fkrtl-spending-085_fig1.csv`
- `tables/casemix-severity-042_fig1.csv`
- `tables/childhood-cancer-site-062_fig1.csv`
- `tables/claim-volume-per-modality-057_fig1.csv`
- `tables/concentration-index-i6-094_fig1.csv`
- `tables/d-1-referral-via-fktp-per-year-gatekeepi-045_fig1.csv`
- `tables/d-2-referring-facility-type-047_fig1.csv`
- `tables/d-3-referral-geography-cross-area-049_fig1.csv`
- `tables/deaths-per-year-pstv18-066_fig1.csv`
- `tables/e-1-care-within-own-area-national-052_fig1.csv`
- `tables/e-2-cross-province-variation-care-within-053_fig1.csv`
- `tables/e-3-oncology-service-deserts-055_fig1.csv`
- `tables/f-2-modality-mix-per-cancer-site-060_fig1.csv`
- `tables/f-6-30-day-readmission-scheduled-cycle-v-069_fig1.csv`
- `tables/fields_by_year.csv`
- `tables/first-contact-inpatient-advanced-present-071_fig1.csv`
- `tables/g-1-main-comorbidities-073_fig1.csv`
- `tables/g-2-number-of-comorbidities-per-patient-075_fig1.csv`
- `tables/gap-ratio-served-community-102_fig1.csv`
- `tables/h-1-total-cancer-fkrtl-spending-per-year-077_fig1.csv`
- `tables/h-3-costliest-ina-cbg-packages-082_fig1.csv`
- `tables/hospital-class-trend-039_fig1.csv`
- `tables/i-1-served-rate-by-membership-segment-087_fig1.csv`
- `tables/i-3-between-island-inequality-092_fig1.csv`
- `tables/intensity-visits-inpatient-089_fig1.csv`
- `tables/j-1-community-vs-served-prevalence-natio-100_fig1.csv`
- `tables/mortality-per-site-per-1-000-patients-067_fig1.csv`
- `tables/new-paediatric-cases-per-year-063_fig1.csv`
- `tables/ownership-public-vs-private-040_fig1.csv`
- `tables/pareto-curve-084_fig1.csv`
- `tables/patients-ever-receiving-coverage-058_fig1.csv`
- `tables/per-island-024_fig1.csv`
- `tables/per-year-012_fig1.csv`
- `tables/raw_vs_published.csv`
- `tables/referral-gate-trend-proxy-050_fig1.csv`
- `tables/revision-changes.csv`
- `tables/revision_raw_vs_frozen.csv`
- `tables/sample-design-validation-regular-007_fig1.csv`
- `tables/served-incidence-new-cases-018_fig1.csv`
- `tables/served-prevalence-016_fig1.csv`
- `tables/served-vs-community-scatter-101_fig1.csv`
- `tables/ses-gradient-test-chi-square-cramer-v-i5-096_fig1.csv`
- `tables/severe-casemix-palliative-by-site-072_fig1.csv`
- `tables/spending-per-setting-op-vs-ip-080_fig1.csv`
- `tables/spending-per-site-079_fig1.csv`
- `tables/top-icd-10-detail-014_fig1.csv`
- `tables/top-provinces-026_fig1.csv`
- `tables/total-cumulative-010_fig1.csv`
- `tables/visit-volume-035_fig1.csv`

</details>

## How to cite

ARC Research Center, Non-Communicable Diseases (2026). *Cancer in Indonesia’s JKN, 2015-2024* (ARC Working Paper No. 23, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/23/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
