# Iron-Deficiency and Nutritional Anaemia in National Health Insurance, 2015-2024

ARC Working Paper No. 20, version 1 (29 November 2026). ARC Research Center, Non-Communicable Diseases. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/20/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-020-anemia/releases/tag/v1) (ARC-WP-020-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Anaemia affected 24.3% of the world population in 2021 (GBD 2021 Anaemia Collaborators, 2023). The Indonesia Health Survey of 2023 measured low haemoglobin in 17.4% of Indonesia’s population (Ministry of Health, Republic of Indonesia, 2023). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), covers most of the population. Little is known from JKN claims about the number and profile of patients served with a diagnosis of iron-deficiency or nutritional anaemia, where the diagnosis is recorded, hospital care, cost or differences between members. The study described nutritional anaemia in JKN claims from 2015 to 2024. Eight research questions covered the patient count and profile, the gap between claims and anaemia measured in the community, the care pathway, hospital care and deaths, other diseases, cost and equity.

<details><summary>Abstract</summary>

Background. Anaemia affected 24.3% of the world population in 2021 (GBD 2021 Anaemia Collaborators, 2023). The Indonesia Health Survey of 2023 measured low haemoglobin in 17.4% of Indonesia’s population (Ministry of Health, Republic of Indonesia, 2023). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), covers most of the population. Little is known from JKN claims about the number and profile of patients served with a diagnosis of iron-deficiency or nutritional anaemia, where the diagnosis is recorded, hospital care, cost or differences between members. The study described nutritional anaemia in JKN claims from 2015 to 2024. Eight research questions covered the patient count and profile, the gap between claims and anaemia measured in the community, the care pathway, hospital care and deaths, other diseases, cost and equity.

Methods. The analysis used the regular sample of the BPJS Kesehatan Sample Data, weighted to national projections. The sample included 57,226 patients with a claim coded D50 or D64 (47,232 in hospital and 13,094 in primary care). The analysis also used measured haemoglobin from the 2023 and 2018 national surveys. The analysis described patients served per 100,000 members and compared patients with all members by age, sex, segment and province. The study also described the gap against measured anaemia, primary care, hospital care, referral, length of stay, deaths, other conditions, the amount verified by BPJS Kesehatan and spending concentration. The study assessed equity across membership segments with a representation index, the inverse care law ratio, a concentration index and a chi-square test. The descriptive analysis interpreted the exhibits against five hypotheses in the framework.

Findings. In 2024, JKN served 860,776 weighted patients, or 310 per 100,000 members. The 2024 rate was 1.14 times the rate of 2015, while the 2023 survey projects 48.5 million persons with low haemoglobin, and one woman of reproductive age was served for every 46 women with low haemoglobin. Women made up 65.0% of patients, and women of reproductive age and children under five made up 40.2% combined. Of the weighted patients, 76.6% were recorded in hospital only. Anaemia was the main diagnosis of a hospital claim for 21.4% of the patients in 2024. The inpatient case fatality was 6.52%, and hospital claims recorded a digestive disorder or bleeding for 21.4% of the patients. From 2015 to 2024, hospital claims with the code in any position cost IDR 34.81 trillion, 6.4 times the amount for claims with the code as the main diagnosis. The top 10% of patients accounted for 45.1% of the amount. Self-paying members were served 2.59 times as often as subsidised members. The proportion of members served by province did not follow the prevalence measured in the community.

Interpretation. JKN claims record a growing but small part of the anaemia in the community, mostly in hospital and mostly as an accompaniment of other disease, and the proportion of members served follows access to services more than the burden of anaemia. The number of patients is a lower bound because members who are not tested or not coded do not appear. Anaemia control could be tracked by linking claims to haemoglobin values, dispensing of iron and folic acid tablets and deaths, and by monitoring the proportion of members served by segment and province alongside measured prevalence.

Keywords: iron-deficiency anaemia; nutritional anaemia; national health insurance; claims data; haemoglobin; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_anemia_EN.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (19 scripts in R, with the style files of the render; 23 files in all). |
| `outputs/` | Empty in version 1: no table of this analysis passed the disclosure check below; the withheld tables are listed there. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 48 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `dplyr`, `ggplot2`, `gt`, `haven`, `jsonlite`, `knitr`, `lubridate`, `patchwork`, `ragg`, `readxl`, `rmapshaper`, `sf`, `svglite`, `tibble`, `tidyr`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values; `ARC_DATAVERSE` points to the folder that holds the data files.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`.
5. The render reads intermediate files written by the analysis steps (`Data Integrasi Stabil Riskesdas 2018.rds`, `Data Integrasi Stabil SKI 2023.rds`, `fkrtl_an_claims.rds`, `fktp_an_claims.rds`, `member_an.rds`, `member_latest.rds` and others); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render report_anemia_EN.qmd`. The header comment of `report_anemia_EN.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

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

<details><summary>Tables available on request under the data owner's terms (48)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/A_cohort_flow.csv`
- `tables/A_strata_group.csv`
- `tables/A_subtype.csv`
- `tables/B_incidence.csv`
- `tables/B_prev_year.csv`
- `tables/B_primary_year.csv`
- `tables/B_stable.csv`
- `tables/C_age_sex.csv`
- `tables/C_preg_linked.csv`
- `tables/C_priority.csv`
- `tables/C_wus_year.csv`
- `tables/D_comm_trend.csv`
- `tables/D_community_prev.csv`
- `tables/D_gap_funnel.csv`
- `tables/D_prov_prev.csv`
- `tables/D_urban.csv`
- `tables/E_coverage.csv`
- `tables/E_fktp_year.csv`
- `tables/F_acsc.csv`
- `tables/F_emergency.csv`
- `tables/F_los.csv`
- `tables/F_ownership.csv`
- `tables/F_setting.csv`
- `tables/F_transfuse_year.csv`
- `tables/F_util_year.csv`
- `tables/G_referral_geo.csv`
- `tables/G_referral_rate.csv`
- `tables/G_referrer.csv`
- `tables/H_comorbid.csv`
- `tables/H_comorbid_count.csv`
- `tables/I_cbg_top.csv`
- `tables/I_cost_any_year.csv`
- `tables/I_cost_group.csv`
- `tables/I_cost_primary_year.csv`
- `tables/I_cost_setting.csv`
- `tables/I_pareto.csv`
- `tables/J_mort_inhosp.csv`
- `tables/J_mortality.csv`
- `tables/K_deserts.csv`
- `tables/K_icl.csv`
- `tables/K_island.csv`
- `tables/K_repr_index.csv`
- `tables/K_served_rate_prov.csv`
- `tables/K_ses_gradient.csv`
- `tables/K_ses_gradient_admit.csv`
- `tables/K_table1.csv`
- `tables/M_qa.csv`

</details>

## How to cite

ARC Research Center, Non-Communicable Diseases (2026). *Iron-Deficiency and Nutritional Anaemia in National Health Insurance, 2015-2024* (ARC Working Paper No. 20, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/20/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
