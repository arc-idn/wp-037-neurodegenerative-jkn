# Parkinson’s Disease and Dementia in Health Insurance Claims, 2015-2024

ARC Working Paper No. 37, version 1 (29 November 2026). ARC Research Center, Non-Communicable Diseases. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/37/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-037-neurodegenerative-jkn/releases/tag/v1) (ARC-WP-037-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Parkinson’s disease and dementia are chronic neurodegenerative diseases affecting more people as populations age (GBD 2016 Parkinson’s Disease Collaborators, 2018; GBD 2019 Dementia Forecasting Collaborators, 2022), and dementia is often recognised late (Kusoro et al., 2025). Little is known from the claims of the national health insurance scheme (JKN) about how many patients with the diseases the scheme serves, where and at which point of care the patients first appear in the claims, how much of the expected dementia the claims record, what the care costs and whether service is spread equally.

<details><summary>Abstract</summary>

Background. Parkinson’s disease and dementia are chronic neurodegenerative diseases affecting more people as populations age (GBD 2016 Parkinson’s Disease Collaborators, 2018; GBD 2019 Dementia Forecasting Collaborators, 2022), and dementia is often recognised late (Kusoro et al., 2025). Little is known from the claims of the national health insurance scheme (JKN) about how many patients with the diseases the scheme serves, where and at which point of care the patients first appear in the claims, how much of the expected dementia the claims record, what the care costs and whether service is spread equally.

Methods. The analysis used the regular sample of the BPJS Kesehatan Sample Data for 2015 to 2024, a household sample of JKN members weighted to national membership. The cohort holds 6,543 patients with a code of Parkinson’s disease, dementia or another degenerative disease in a hospital or primary-care claim and represents 561,407 weighted patients. The paper describes the number, profile and geography of patients served, the first claim and referral link, and the share of expected dementia recorded in claims. The analysis covers hospital care, deaths, other conditions, the amount verified by BPJS Kesehatan and equality of the served rate across membership segments and provinces. The paper reports weighted estimates without confidence intervals.

Findings. JKN served 164,083 weighted patients in 2024 and 32,569 in 2015, with served rates of 59 and 21 per 100,000 members, respectively, because patient numbers grew faster than membership. The share aged 60 years or older was 57.9% among patients versus 16.7% among members. Of the patients, 64.8% were seen only in hospital and 18.2% were first recorded at an admission. The ten-year count of weighted patients with dementia was about 18.2 per cent of an illustrative external estimate of 1.2 million people with dementia. The claims record 267 patients with dementia per 100,000 members aged 60 years and over, against 5,000 to 7,000 per 100,000 implied by a prevalence of 5 to 7 per cent. The verified amount of hospital claims was IDR 2,039.7 billion over the ten years, and the 10 per cent of patients with the highest spending held 55.9% of the amount. The ten-year served rate varied 12.2-fold between provinces and was 3.04 times as high in unsubsidised as in subsidised segments.

Interpretation. The claims record a small and growing fraction of patients with both diseases; patients reach JKN mostly through hospitals and often at an admission, with the largest differences by province and membership segment. The served rate signals detection and access without measuring disease, and the number of patients is a lower bound for the number of people with the diseases. Gaps across provinces and segments are therefore interpreted as gaps in detection and access until code validation and a national survey of dementia show otherwise.

Keywords: Parkinson’s disease; dementia; neurodegenerative diseases; national health insurance; claims data; under-diagnosis; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_neurodegenerative.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R`, `paper/engine_neurodegenerative.R` point to the code it runs. |
| `code/` | The analysis code (21 scripts in R, with the style files of the render; 25 files in all). |
| `outputs/` | 1 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 42 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `bit64`, `dplyr`, `ggplot2`, `gt`, `jsonlite`, `knitr`, `lubridate`, `ragg`, `readxl`, `rmapshaper`, `sf`, `svglite`, `tibble`, `tidyr`, `tidyselect`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`, `code/R/engine_neurodegenerative.R`, `code/engine_neurodegenerative.R`.
5. The render reads intermediate files written by the analysis steps (`neurodegenerative_jkn_aggregates.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render report_neurodegenerative.qmd`. The header comment of `report_neurodegenerative.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`, `paper/engine_neurodegenerative.R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/37/ and update the suppression first.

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

<details><summary>Tables in outputs/ (1)</summary>

- `outputs/tables/A6_aging_denominator.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (42)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/A1_served_prev_per100k.csv`
- `tables/A2_diagnostic_subgroups.csv`
- `tables/A2_stable_cohort.csv`
- `tables/A2b_subgroup_trend.csv`
- `tables/A3_age_sex.csv`
- `tables/A4_geo_island.csv`
- `tables/A4_geo_prov.csv`
- `tables/A5_dementia_gap.csv`
- `tables/B1_fktp_dx.csv`
- `tables/B2_coverage.csv`
- `tables/C1_setting.csv`
- `tables/C2_los.csv`
- `tables/C2_los_class.csv`
- `tables/C3_ownership.csv`
- `tables/D1_referral_rate.csv`
- `tables/D2_referrer.csv`
- `tables/D3_referral_geo.csv`
- `tables/E1_member_facility.csv`
- `tables/E2_out_of_district.csv`
- `tables/F1_cohort_flow.csv`
- `tables/F1_first_contact.csv`
- `tables/F1b_age_at_dx.csv`
- `tables/F2_inpatient_share.csv`
- `tables/F3_mortality.csv`
- `tables/F3b_cfr_grp.csv`
- `tables/F4_continuity.csv`
- `tables/G1_comorbidity.csv`
- `tables/G2_comorbid_count.csv`
- `tables/H1_cost_year.csv`
- `tables/H1b_cost_grp.csv`
- `tables/H1c_claimed_verified.csv`
- `tables/H2_cost_setting.csv`
- `tables/H3_pareto.csv`
- `tables/H4_cbg_top.csv`
- `tables/I1_representation_index.csv`
- `tables/I2_served_rate_prov.csv`
- `tables/I2b_dementia_prov.csv`
- `tables/I3_ses_gradient.csv`
- `tables/I3b_ses_gradient_dem.csv`
- `tables/I5_formal_equity.csv`
- `tables/Table1_characteristics.csv`

</details>

## How to cite

ARC Research Center, Non-Communicable Diseases (2026). *Parkinson’s Disease and Dementia in Health Insurance Claims, 2015-2024* (ARC Working Paper No. 37, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/37/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
