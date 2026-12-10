# Replication notes

Pelz, S., Chindarkar, N. and Urpelainen, J. (2021). Energy access for marginalized communities: Evidence from rural North India, 2015–2018. *World Development* 137, 105204. https://doi.org/10.1016/j.worlddev.2020.105204

The repository has been audited and updated since publication. The following minor changes were identified.

The archive was rerun against the published article and its journal supplement. Every regression table in the article and the supplement (Tables 1, 3 to 7 and A1 to A10) and every figure except one panel of Fig. 8 was regenerated from the deposited code and data and compared. Table 2 is fixed text and was not regenerated.

## Changes to results

**1. Figs. 4, 5, 6 and 7: with all terms clustered, most error bars are wider.**

The figures plot the change between 2015 and 2018 for each group, with a 95% interval. Footnote 4 gives the standard error of a sum as √(Var(A) + Var(B) + 2·Cov(A,B)). In the code, the two variances are unclustered while the covariance is clustered, and the "All Others" bars use the unclustered standard error alone. Tables 4 and 5 use clustered standard errors throughout.

Recomputed with all terms clustered:
- the intervals are 11% to 40% wider in Fig. 4 and up to 24% wider in Fig. 6;
- in Figs. 5 and 7 they change by −24% to +139%;
- the points are unchanged.

| Fig. 4, grid connection | Published 95% interval | Fully clustered 95% interval |
| --- | --- | --- |
| All others | 0.165 to 0.190 | 0.163 to 0.192 |
| SC | 0.176 to 0.220 | 0.170 to 0.226 |
| ST | 0.084 to 0.148 | 0.077 to 0.154 |

The readings in Section 4 still hold. ST households improved less than SC and all other households in grid connection likelihood, as the Conclusion states. The LPG gain draws mainly from SC households (fully clustered: SC 0.393 to 0.458, all others 0.324 to 0.358).

In the state figures, four intervals change whether they include zero, all close to the boundary, and the text discusses none of them:
- Fig. 5, Odisha, SC/ST, LPG home delivery: 0.278, now excludes zero;
- Fig. 5, West Bengal, all others, grid connection: 0.026, now excludes zero;
- Fig. 7, Bihar, SC/ST, low-voltage days: −1.61, now excludes zero;
- Fig. 7, Odisha, all others, fluctuating-voltage days: −0.28, now includes zero.

Both versions of each figure are in `Manuscript/Figures/`, with the suffixes `_as_published` and `_updated`. Every bar, with both intervals, is listed in `Manuscript/Figures/fig4to7_bar_intervals.csv`. The script is `Code/03_make_updated_figs4to7.R`.

## Text and labels

**2. Abstract, Section 1 and Section 5: the interval for the headline LPG result is from another model.** The estimate is unchanged and its interval excludes zero either way.

The abstract, the introduction and the conclusion state that inequities in LPG connection likelihood "reduced (by 4.6%-points [CI: 0.7 to 7.7])". The estimate is from Table 4, Model 4 (household fixed effects, 0.046, SE 0.016). Its interval is **1.5 to 7.7**, as Section 4 states. The interval 0.7 to 7.7 belongs to Model 1 (village fixed effects, 0.042, SE 0.018).

**3. Section 4, grid connection for all other households:** "17.5%-points [CI: 16.4 to 19.2]" combines the estimate from Table 4, Model 3 with the interval from Model 6. Model 6, which the rest of the paragraph uses, gives **17.8 [16.4 to 19.2]**.

**4. Section 4, BPL/AAY households, LPG connection:** the text gives the interval as 9.7 to 14.9; Table 6, Model 4 gives **8.7 to 14.9**.

**5. Section 4, BPL/AAY households, LPG home delivery:** the text gives the interval as 0.03 to 17.6; Table 6, Model 5 (−0.090, SE 0.044) gives **0.4 to 17.6** percentage points.

**6. Supplementary Table A3(b):**
- The second column is the probit model of **grid connection**, labelled "LPG Home Delivery".
- The caption says standard errors are clustered at village level. They are heteroskedasticity-robust (HC3) and unclustered. With village clustering, the SE of SC/ST × 2018 is 0.070 instead of 0.065 (LPG connection) and 0.084 instead of 0.071 (grid connection); significance is unchanged.

**7. Supplementary Table A1, "Religion (Others == 1)":** the rows show 0 for every group because the indicator tests for "Others" while the category is named "Other". 88 households report another religion. The regressions use the religion variable directly and are not affected.

**8. Tables 5 and 7:** the note under both panels reads "One-way (Village) standard-errors". Panel (b) uses household fixed effects and household-clustered standard errors.

**9. Footnote 3:** it says the panel regressions use the plm package and that all regression tables are formatted with stargazer. The regressions use `fixest::feols`, and the OLS tables are formatted with `fixest::esttex`. stargazer formats the descriptive tables and the probit table.

**10. Fig. 8 caption:** it says sampling weights are applied in all estimations. The right panel (theft perception) shows unweighted shares of respondents.

**11. Wave labels:** the code labels the first survey wave 2014. The paper calls it 2015 everywhere. Tables 1 and 3 were relabelled 2015 for publication, but the axes of Figs. 2, 3 and 8 still read 2014.

## Notes on method

**12. Fig. 8, left panel (energy cost burden): not regenerated from the deposited code.**

`Code/analysis/descriptive_figures.R` (deposited as `R/descr_vis_new.R`) uses a variable `fuel_cost` that neither the data nor the code defines, and stops there. The published panel matches an image produced in April 2020 by earlier code that is not in the archive. Rebuilding the panel from the kerosene spending in `Code/01_run_analysis.R` reproduces 23 of the 24 electricity labels; the cooking-fuel half could not be rebuilt. The right panel (theft perception) regenerates with the same values.

**13. Survey design in the descriptive statistics.** The weighted design treats villages as strata, not as clusters, although villages are the sampling units. Weighted means (Figs. 2 and 3, Tables 3, A1 and A2) are unaffected. The confidence intervals and p-values in Table 3 likely understate the uncertainty; they were not recomputed.

**14. Fig. 5, Jharkhand, LPG home delivery.** Standard errors cannot be computed for these two estimates, as the text notes, and the published figure omits them. The rerun draws the two points without error bars; the values are 0.05 (all others) and −0.08 (SC/ST).

## Changes made to run the archive

These fix the software environment or add files beside the deposited code. No analysis code was changed.

- **Run wrapper.** `run_all.R` runs `Code/01_run_analysis.R` (deposited as `R/analysis_weighted.R`) expression by expression, so the two expressions behind the Fig. 8 energy cost burden panel (item 12) are skipped and the rest of the analysis still runs. Any other expression that stops ends the run. The panel's image is not written.
- **Fig. 1.** `Code/02_make_fig1_nsso.R` (deposited as `R/nsso_graph.R`) is not called by `Code/01_run_analysis.R` and is run separately.
- **Package versions.** Versions are pinned in `renv.lock`. fixest is pinned to 0.4.1, the version current when the tables were made; versions 0.4.1, 0.6.0 and 0.12.0 give identical results. On R 4.2 or later, fixest 0.4.1 needs a build flag (`-DDOUBLE_EPS=DBL_EPSILON`). `etable` and `lmtest` are installed beforehand, so that `p_load` does not install packages during the run.
- **Data.** `Code/00_download_inputs.R` downloads the survey file from its owner's deposit, ACCESS 2018, doi:10.7910/DVN/AHFINM, version 2.1 (CEEW). Against the file deposited with this paper in 2020, it drops interviewer names and replaces supervisor and hamlet names with numeric identifiers; every column the analysis uses is identical, and all tables, models and figure data are identical. The 2020 file, still served by doi:10.7910/DVN/YNDP93, contains those names and is not in this repository.
