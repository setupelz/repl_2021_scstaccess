# Recomputes the checks quoted in REPLICATION.md: which outcome sits in which column of the
# probit table, probit SEs with village clustering, and the Figs. 4 and 6 interval SEs with the
# deposited formula against fully clustered SEs. Prints to the console; writes no files.
# Reads Data/processed/workspace.RData, which run_all.R saves after Code/01_run_analysis.R.
# Usage, from the archive root after run_all.R: Rscript Code/checks/check_published_values.R
source("renv/activate.R")
suppressMessages({library(fixest); library(dplyr)})
load("Data/processed/workspace.RData")

cat("\n== Probit models: which outcome is in which column\n")
for (m in models.vfe.dd_access_scst_probit) cat(deparse(formula(m)[[2]]), round(coef(m)[c("scst", "wave", "scst:wave")], 3), "\n")
cat("SE type used for probit table: sandwich::vcovHC default (HC3), not clustered\n")
v_cl <- sandwich::vcovCL(model.dd.vfe.uselpg.scst_glm, cluster = ~village)
cat("LPG probit scst:wave SE  HC3:", round(coefs.dd.vfe.uselpg.scst_glm["scst:wave", 2], 3),
    " village-clustered:", round(sqrt(v_cl["scst:wave", "scst:wave"]), 3), "\n")
v_cl2 <- sandwich::vcovCL(model.dd.vfe.usegrid.scst_glm, cluster = ~village)
cat("Grid probit scst:wave SE HC3:", round(coefs.dd.vfe.usegrid.scst_glm["scst:wave", 2], 3),
    " village-clustered:", round(sqrt(v_cl2["scst:wave", "scst:wave"]), 3), "\n")

cat("\n== lincom SEs: deposited (fit$se mixed with clustered cov) vs fully clustered\n")
lc <- function(fit, a, b, label) {
  V <- summary(fit, se = "cluster")$cov.scaled
  dep <- sqrt(fit$se[a]^2 + fit$se[b]^2 + 2 * summary(fit)$cov.scaled[a, b])
  cl <- sqrt(V[a, a] + V[b, b] + 2 * V[a, b])
  data.frame(model = label, term = b, est = unname(coef(fit)[a] + coef(fit)[b]),
             se_deposited = unname(dep), se_clustered = unname(cl), se_wave_iid = unname(fit$se[a]),
             se_wave_cl = unname(sqrt(V[a, a])))
}
fig4 <- bind_rows(
  lc(model.dd.hfe.uselpg.sc_st, "wave", "sc:wave", "LPG"), lc(model.dd.hfe.uselpg.sc_st, "wave", "wave:st", "LPG"),
  lc(model.dd.hfe.convenience.sc_st, "wave", "sc:wave", "Delivery"), lc(model.dd.hfe.convenience.sc_st, "wave", "wave:st", "Delivery"),
  lc(model.dd.hfe.usegrid.sc_st, "wave", "sc:wave", "Grid"), lc(model.dd.hfe.usegrid.sc_st, "wave", "wave:st", "Grid"))
fig6 <- bind_rows(lapply(list(day = model.dd.hfe.duration_day.sc_st, eve = model.dd.hfe.duration_night.sc_st,
                              outage = model.dd.hfe.reliability.sc_st, fluc = model.dd.hfe.quality_fluc.sc_st,
                              low = model.dd.hfe.quality_low.sc_st), function(f) NULL))
for (nm in c("duration_day", "duration_night", "reliability", "quality_fluc", "quality_low")) {
  f <- get(paste0("model.dd.hfe.", nm, ".sc_st"))
  fig6 <- bind_rows(fig6, lc(f, "wave", "sc:wave", nm), lc(f, "wave", "wave:st", nm))
}
out <- bind_rows(fig4, fig6) %>% mutate(ratio = se_deposited / se_clustered)
print(out %>% mutate(across(where(is.numeric), ~ round(.x, 4))))
cat("ratio deposited/clustered: min", round(min(out$ratio), 2), "max", round(max(out$ratio), 2), "\n")
cat("wave-only bars: iid/clustered min", round(min(out$se_wave_iid / out$se_wave_cl), 2),
    "max", round(max(out$se_wave_iid / out$se_wave_cl), 2), "\n")

cat("\n== Religion 'Others' recode\n"); print(table(pool$religion, useNA = "ifany")); cat("religion_others sum:", sum(pool$religion_others, na.rm = TRUE), "\n")

cat("\n== Text CIs recomputed (coef +/- 1.96 SE, clustered)\n")
# The state scripts overwrite model.dd.*.scst with the last state's fits; refit the pooled ones.
hf <- function(y, d) feols(as.formula(paste(y, "~ scst*wave + hhsize + lnexp + bplaay | hh")), data = d, weights = d$weights)
vf <- function(y, d) feols(as.formula(paste(y, "~ scst*wave + age + gender + religion + education + hhsize + lnexp + bplaay | village")), data = d, weights = d$weights)
pool_elec <- pool %>% dplyr::select(all_of(elec_respvars), village, hh, age, hhsize, bplaay, scst, sc, st, wave,
                                    gender, religion, education, lnexp, weights) %>% na.omit()
model.dd.hfe.uselpg.scst <- hf("uselpg", pool); model.dd.hfe.convenience.scst <- hf("convenience", pool)
model.dd.vfe.usegrid.scst <- vf("usegrid", pool); model.dd.hfe.usegrid.scst <- hf("usegrid", pool)
for (nm in elec_respvars) assign(paste0("model.dd.hfe.", nm, ".scst"), hf(nm, pool_elec))
ci <- function(m, term, lab) { s <- summary(m, se = "cluster")$coeftable[term, 1:2]
  cat(sprintf("%-40s %.3f [%.3f, %.3f]\n", lab, s[1], s[1] - 1.96 * s[2], s[1] + 1.96 * s[2])) }
ci(model.dd.hfe.uselpg.scst, "scst:wave", "LPG SC/ST x 2018 (T4 m4)")
ci(model.dd.hfe.convenience.scst, "wave", "Delivery 2018 (T4 m5)")
ci(model.dd.vfe.usegrid.scst, "wave", "Grid 2018 (T4 m3)")
ci(model.dd.hfe.usegrid.scst, "wave", "Grid 2018 (T4 m6)")
ci(model.dd.hfe.duration_day.scst, "scst:wave", "Day hours (T5b m1)")
ci(model.dd.hfe.duration_night.scst, "scst:wave", "Evening hours (T5b m2)")
ci(model.dd.hfe.reliability.scst, "scst:wave", "Outage days (T5b m3)")
ci(model.dd.hfe.quality_fluc.scst, "scst:wave", "Fluct days (T5b m4)")
ci(model.dd.hfe.quality_low.scst, "scst:wave", "Low volt days (T5b m5)")
ci(model.dd.hfe.uselpg.bplaay, "bplaay:wave", "BPL LPG (T6 m4)")
ci(model.dd.hfe.usegrid.bplaay, "bplaay:wave", "BPL grid (T6 m6)")
ci(model.dd.hfe.convenience.bplaay, "bplaay:wave", "BPL delivery (T6 m5)")
ci(model.dd.hfe.duration_day.bplaay, "bplaay:wave", "BPL day hours (T7b m1)")

cat("\n== Fig. 8: weights used?\n")
cat("energy burden: plain mean() of shares (unweighted); theft: dplyr::count (unweighted)\n")
