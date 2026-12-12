# Energy access for marginalized communities: Evidence from rural North India, 2015–2018

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25122623.svg)](https://doi.org/10.5281/zenodo.25122623)

Archived on Zenodo: https://doi.org/10.5281/zenodo.25122623 (all versions).

Replication archive for:

> Pelz, S., Chindarkar, N. and Urpelainen, J. (2021). Energy access for
> marginalized communities: Evidence from rural North India, 2015–2018.
> *World Development* 137, 105204. https://doi.org/10.1016/j.worlddev.2020.105204

Replication deposit (2020 code and data): Harvard Dataverse,
https://doi.org/10.7910/DVN/YNDP93 (CC0 1.0). Replication notes: `REPLICATION.md`.

## Data access

| File | Contents | Source | Licence | In repo |
| --- | --- | --- | --- | --- |
| `Data/raw/access_2015_2018_appended.dta` | ACCESS 2015 and 2018 household survey, appended (17,635 households, 594 columns); deposited as `CEEW - ACCESS20152018 Appended.dta` | ACCESS 2018 deposit, doi:10.7910/DVN/AHFINM, version 2.1 (CEEW, August 2026), Dataverse file id 14135297, md5 `3a5ba9578730d731a2163bd87fa7127e` | CC0 1.0 | no (downloaded by `Code/00_download_inputs.R`, 64 MB) |
| `Data/raw/weights.dta` | Survey weights by village and wave (1,470 rows) | doi:10.7910/DVN/YNDP93 | CC0 1.0 | yes |

The paper used the 2019 release of the household file (AHFINM version 1, also
deposited in YNDP93 until its version 3.0, which holds the 2026 release). CEEW's 2026 release drops the interviewer name and
replaces supervisor and hamlet names with ids; every column the analysis uses
is identical, and so are all tables, models and figure data. The 2019 file is
not in this repository.

The survey data come from ACCESS 2015 (Aklin et al. 2016,
https://doi.org/10.7910/DVN/0NV9LF) and ACCESS 2018 (Mani et al. 2019,
https://doi.org/10.7910/DVN/AHFINM), both CC0 1.0.

Fig. 1 uses NSSO values typed into `Code/02_make_fig1_nsso.R` from NSSO reports 511, 542
and 567. The deposit's `nsso_dataextraction.xlsx` holds the same values; no
script reads it and it is not in this repository. The reports are published by
the National Sample Survey Office, Ministry of Statistics and Programme
Implementation (MoSPI), Government of India. MoSPI's copyright policy
(https://www.mospi.gov.in/copyright-policy, as archived on 17 Nov 2021) allows
reproduction free of charge with permission and the source prominently
acknowledged. Fig. 1 reproduces these values with permission, credited to
MoSPI/NSSO.

## Requirements

R 4.2.3. Packages are pinned in `renv.lock`. fixest is pinned to 0.4.1 (fixest
0.4.1, 0.6.0 and 0.12.0 give identical estimates); on R 4.2 or later it needs a
build flag:

```bash
R_MAKEVARS_USER="$PWD/renv/build/Makevars.fixest060" Rscript -e 'renv::restore()'
```

## Run

```bash
git clone <this repository>
cd repl_2021_scstaccess
R_MAKEVARS_USER="$PWD/renv/build/Makevars.fixest060" Rscript -e 'renv::restore()'
Rscript run_all.R
```

`run_all.R` empties `Manuscript/`, downloads the household file, runs
`Code/01_run_analysis.R` (which sources the scripts in `Code/analysis/`), then
`Code/02_make_fig1_nsso.R` (Fig. 1) and `Code/03_make_updated_figs4to7.R`.
Runtime about 17 minutes, most of it the probit marginal effects. Afterwards,
`Rscript Code/checks/check_published_values.R` prints the checks quoted in
`REPLICATION.md`.

`Code/01_run_analysis.R` is run expression by expression because two expressions
in `Code/analysis/descriptive_figures.R` (the energy cost burden panel of Fig. 8)
refer to a column, `fuel_cost`, that no script creates. `run_all.R` skips those
two and stops on any other error. The deposited analysis code is unchanged apart
from file paths and header comments.

## Scripts and outputs

Tables go to `Manuscript/Tables/`, figures to `Manuscript/Figures/`. Where an
output differs from the published version, both are kept, with the suffixes
`_as_published` and `_updated` (see `REPLICATION.md`).

| Script | Output | Paper |
| --- | --- | --- |
| `Code/02_make_fig1_nsso.R` | `fig1_nsso_access_states.png` | Fig. 1 |
| `Code/01_run_analysis.R` | `table1_pooled_observations.tex` | Table 1 |
| `Code/analysis/descriptive_figures.R` | `fig2_descriptive_access.png` | Fig. 2 |
| `Code/analysis/descriptive_figures.R` | `fig3_descriptive_electricity.png` | Fig. 3 |
| `Code/01_run_analysis.R` | `table3_weighted_differences.tex` | Table 3 |
| `Code/analysis/did_access_scst.R` | `table4_did_access_scst.tex` | Table 4 |
| `Code/analysis/did_access_scst.R`, `Code/03_make_updated_figs4to7.R` | `fig4_improvement_access_scst_as_published.png` | Fig. 4 as published |
| `Code/01_run_analysis.R` with `Code/analysis/did_access_state_*.R`; `Code/03_make_updated_figs4to7.R` | `fig5_improvement_state_access_as_published.png` | Fig. 5 as published |
| `Code/analysis/did_electricity_scst.R` | `table5a_did_electricity_scst_vfe.tex`, `table5b_did_electricity_scst_hfe.tex` | Table 5(a), (b) |
| `Code/analysis/did_electricity_scst.R`, `Code/03_make_updated_figs4to7.R` | `fig6_improvement_electricity_scst_as_published.png` | Fig. 6 as published |
| `Code/01_run_analysis.R` with `Code/analysis/did_electricity_state_*.R`; `Code/03_make_updated_figs4to7.R` | `fig7_improvement_state_electricity_as_published.png` | Fig. 7 as published |
| `Code/03_make_updated_figs4to7.R` | `fig4_..._updated.png` to `fig7_..._updated.png` | Figs. 4 to 7 with all standard errors clustered |
| `Code/03_make_updated_figs4to7.R` | `fig4to7_bar_intervals.csv` | Every bar of Figs. 4 to 7 with both intervals |
| `Code/analysis/descriptive_figures.R` | none: `fig8a_energy_burden.png` cannot be made (`fuel_cost` is not defined) | Fig. 8 left, not reproducible |
| `Code/analysis/descriptive_figures.R` | `fig8b_theft_perception.png` | Fig. 8 right |
| `Code/analysis/did_access_bplaay.R` | `table6_did_access_bplaay.tex` | Table 6 |
| `Code/analysis/did_electricity_bplaay.R` | `table7a_did_electricity_bplaay_vfe.tex`, `table7b_did_electricity_bplaay_hfe.tex` | Table 7(a), (b) |
| `Code/01_run_analysis.R` | `figA1_correlation_controls_wave0.png`, `figA1_correlation_controls_wave1.png` | SI Fig. A1 |
| `Code/01_run_analysis.R` with `Code/analysis/sumstats_controls.R` | `tableA1_summary_controls_wave1.tex`, `_wave2.tex` | SI Table A1 |
| `Code/01_run_analysis.R` with `Code/analysis/sumstats_outcomes.R` | `tableA2_summary_outcomes_wave1.tex`, `_wave2.tex` | SI Table A2 |
| `Code/analysis/robustness_probit_access_scst.R` | `tableA3a_robustness_ols.tex`, `tableA3b_robustness_probit.tex` | SI Table A3(a), (b) |
| `Code/analysis/robustness_probit_access_scst.R` | `tableA4_probit_ame_lpg.tex`, `tableA4_probit_ame_grid.tex` | SI Table A4 |
| `Code/analysis/did_access_scst.R` | `tableA5_did_access_sc_st.tex` | SI Table A5 |
| `Code/analysis/did_electricity_scst.R` | `tableA6_did_electricity_sc_st.tex` | SI Table A6 |
| `Code/analysis/did_access_state_*.R` | `tableA7_did_access_state_{up,bi,wb}.tex`, `tableA8_did_access_state_{jk,od,mp}.tex` | SI Tables A7, A8 |
| `Code/analysis/did_electricity_state_*.R` | `tableA9_did_electricity_state_{up,bi,wb}.tex`, `tableA10_did_electricity_state_{jk,od,mp}.tex` | SI Tables A9, A10 |

Table 2 is written by hand in the manuscript. Two sets of outputs of the
deposited code are not in the paper and go to `Data/processed/unused/` (not tracked):
the village fixed-effects versions of the state supply models
(`dd_elec_scst_state_*_vfe.tex`) and the all-India version of Fig. 1
(`nsso_access_allindia.png`).

## Layout

```
run_all.R             entry point
Code/                 00 to 03, run in order by run_all.R
Code/analysis/        scripts sourced by Code/01_run_analysis.R (deposited in R/ and R/Heterogeneity Analysis/)
Code/checks/          check_published_values.R, the checks quoted in REPLICATION.md
Data/raw/             weights.dta; the household file is downloaded here (not in git)
Data/processed/       workspace, on-screen plots and, in unused/, outputs not in the paper, written by run_all.R (not in git)
Manuscript/           Tables/ and Figures/, named by the paper's numbering (the paper itself: see the DOI above)
renv/, renv.lock      pinned R environment; renv/build/ holds the fixest build flag
repl_2021_scstaccess.Rproj   marks the archive root for here()
REPLICATION.md        replication notes
```
