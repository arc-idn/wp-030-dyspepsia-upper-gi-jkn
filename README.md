# Dyspepsia and Upper Gastrointestinal Disease in JKN, 2015-2024

ARC Working Paper No. 30, version 1 (29 November 2026). ARC Research Center, Non-Communicable Diseases. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/30/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-030-dyspepsia-upper-gi-jkn/releases/tag/v1) (ARC-WP-030-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Dyspepsia comprises upper abdominal symptoms with no structural cause in most patients, while peptic ulcer disease and bleeding from the stomach or duodenum are less common and more dangerous (Ford et al., 2020; Lanas & Chan, 2017; Stanley & Laine, 2019). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for primary care and hospital services (Agustina et al., 2019). Little is known from JKN claims about how many patients with dyspepsia and other upper gastrointestinal disease the scheme serves, who the patients are, where the patients receive care, how many admissions primary care could prevent, how often endoscopy is recorded, how severe the bleeding is, what the care costs and whether access is equal. The analysis described the patients served by JKN from 2015 to 2024 and addressed eight questions on patient numbers and characteristics, care, admissions primary care could prevent, endoscopy, disease severity, cost and equity.

<details><summary>Abstract</summary>

Background. Dyspepsia comprises upper abdominal symptoms with no structural cause in most patients, while peptic ulcer disease and bleeding from the stomach or duodenum are less common and more dangerous (Ford et al., 2020; Lanas & Chan, 2017; Stanley & Laine, 2019). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for primary care and hospital services (Agustina et al., 2019). Little is known from JKN claims about how many patients with dyspepsia and other upper gastrointestinal disease the scheme serves, who the patients are, where the patients receive care, how many admissions primary care could prevent, how often endoscopy is recorded, how severe the bleeding is, what the care costs and whether access is equal. The analysis described the patients served by JKN from 2015 to 2024 and addressed eight questions on patient numbers and characteristics, care, admissions primary care could prevent, endoscopy, disease severity, cost and equity.

Methods. The analysis used the regular sample of the BPJS Kesehatan Sample Data, weighted to national projections. The sample included 577,913 patients with a claim coded K21, K25 to K31 or K92 (183,623 with a hospital claim, 482,157 with a primary-care claim and 87,867 with both). The analysis described patients served per 100,000 members and compared patient diagnoses, age, sex, segment and province with all members. The analysis also described primary and hospital care, referral, admissions for ambulatory care sensitive conditions, recorded endoscopy in relation to alarm features, ulcer complications and bleeding, deaths, other diseases, the amount verified by BPJS Kesehatan and spending concentration. The analysis assessed equity across membership segments with a representation index, inverse care law ratios and a concentration index. The descriptive analysis examines the results against six hypotheses in the framework.

Findings. JKN served 12.93 million weighted patients in 2024, or 4,654 per 100,000 members, compared with 4.08 million patients and 2,604 in 2015. Patient numbers fell in 2020 and 2021. Functional dyspepsia and gastritis accounted for 95.0% of patients by diagnostic group, women made up 58.9% of patients, and of weighted patients, 69.2% were seen only in primary care. Admissions for dyspepsia, gastritis or reflux without bleeding or ulcer accounted for 30% of inpatient episodes. Claims recorded an upper gastrointestinal endoscopy for 0.19% of patients. Case fatality was 12.0% for bleeding admissions, compared with 2.91% for all admissions. The verified amount of hospital claims totalled IDR 7,253 billion in 2024 and IDR 42.2 trillion over ten years. The costliest 10% of patients accounted for 47.9% of the amount. The endoscopy rate in segments without subsidies was 5.39 times the rate in subsidised segments.

Interpretation. JKN claims record a large and growing number of patients with dyspepsia and gastritis, most seen in primary care, and a small group with bleeding and ulcer disease. Admissions for patients with bleeding and ulcer disease are costly and end in death more often than other admissions, while endoscopy is rare and concentrated in segments that are not subsidised. Patient numbers are a lower bound because claims do not capture people who do not seek care or are not enrolled. The share of admissions for ambulatory care sensitive conditions frames the analysis without establishing whether primary care could prevent any individual admission. Dyspepsia care could be tracked by recording endoscopy, Helicobacter pylori tests and dispensed drugs, and by monitoring endoscopy rates by membership segment and case fatality of bleeding admissions by age.

Keywords: dyspepsia; peptic ulcer disease; upper gastrointestinal bleeding; endoscopy; national health insurance; claims data; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_dyspepsia_upper_gi.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (17 scripts in R, with the style files of the render; 21 files in all). |
| `outputs/` | 4 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 39 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `data.table`, `dplyr`, `ggplot2`, `gt`, `jsonlite`, `knitr`, `ragg`, `readxl`, `rmapshaper`, `sf`, `stringr`, `svglite`, `tibble`, `tidyr`, `tidyselect`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`.
5. The render reads intermediate files written by the analysis steps (`fkrtl_cohort_dx.rds`, `fkrtl_ugi_claims.rds`, `fktp_ugi_claims.rds`, `member_geo.rds`, `pop_latest.rds`, `reference_counts.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render report_dyspepsia_upper_gi.qmd`. The header comment of `report_dyspepsia_upper_gi.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/30/ and update the suppression first.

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

<details><summary>Tables in outputs/ (4)</summary>

- `outputs/tables/A1_served_prev_per100k.csv`
- `outputs/tables/A4_age_dist.csv`
- `outputs/tables/A5_geo_island.csv`
- `outputs/tables/G1_comorbidity.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (39)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/A2_stable_cohort.csv`
- `tables/A3_diagnostic_subgroups.csv`
- `tables/A4_age_sex.csv`
- `tables/A5_geo_prov.csv`
- `tables/B1_coverage.csv`
- `tables/B2_fktp_dx.csv`
- `tables/C1_setting.csv`
- `tables/C2_los_class.csv`
- `tables/C2_los_group.csv`
- `tables/C3_ownership.csv`
- `tables/C4_emergency.csv`
- `tables/D1_referral_rate.csv`
- `tables/D2_referrer.csv`
- `tables/D3_referral_geo.csv`
- `tables/E1_member_facility.csv`
- `tables/E2_out_of_district.csv`
- `tables/F0_cohort_flow.csv`
- `tables/F1_acsc_summary.csv`
- `tables/F1_acsc_year.csv`
- `tables/F2_egd_appropriateness.csv`
- `tables/F2_egd_year.csv`
- `tables/F3_years_active.csv`
- `tables/F4_complications.csv`
- `tables/F5_ugib_cfr_age.csv`
- `tables/F5_ugib_year.csv`
- `tables/F6_nsaid_link.csv`
- `tables/F7_mortality.csv`
- `tables/G2_comorbid_count.csv`
- `tables/H1_cost_year.csv`
- `tables/H2_cost_setting.csv`
- `tables/H3_pareto.csv`
- `tables/H4_cbg_top.csv`
- `tables/I1_representation_index.csv`
- `tables/I2_served_rate_prov.csv`
- `tables/I3_ses_gradient_egd.csv`
- `tables/I3_ses_gradient_ugi.csv`
- `tables/I5_formal_equity.csv`
- `tables/Table1_characteristics.csv`

</details>

## How to cite

ARC Research Center, Non-Communicable Diseases (2026). *Dyspepsia and Upper Gastrointestinal Disease in JKN, 2015-2024* (ARC Working Paper No. 30, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/30/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
