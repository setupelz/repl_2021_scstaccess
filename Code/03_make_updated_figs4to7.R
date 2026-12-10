# Figs. 4 to 7 as published and updated (REPLICATION.md item 1). Runs in its own R process.
# The deposited lincom_custom() builds the SE of (2018 + group x 2018) from fit$se, which in
# fixest holds iid (unclustered) SEs, plus the clustered covariance from summary(fit). The
# "All Others" bars use fit$se alone. This script redraws the four figures twice from the same fits:
#   *_as_published.png  deposited formula (byte-identical to the files Code/01_run_analysis.R writes)
#   *_updated.png       every variance and covariance clustered as in the tables
#                       (village FE models: village; household FE models: household)
# Plot code is copied from the deposited scripts; only the SE column changes.
# Reads Data/processed/workspace.RData (saved by run_all.R after Code/01_run_analysis.R).
# Writes Manuscript/Figures/fig4 to fig7 (_as_published, _updated) and fig4to7_bar_intervals.csv.
source("renv/activate.R")
suppressMessages({library(fixest); library(dplyr); library(ggplot2)})
load("Data/processed/workspace.RData")
out <- "Manuscript/Figures"

lincom2 <- function(fit, a, b) {
  Vc <- summary(fit, se = "cluster")$cov.scaled
  data.frame(term = c(a, b),
             coef = c(coef(fit)[[a]], coef(fit)[[a]] + coef(fit)[[b]]),
             se_pub = c(fit$se[[a]], sqrt(fit$se[[a]]^2 + fit$se[[b]]^2 + 2 * Vc[a, b])),
             se_cl = c(sqrt(Vc[a, a]), sqrt(Vc[a, a] + Vc[b, b] + 2 * Vc[a, b])))
}
lincom3 <- function(fit, model) {
  x <- lincom2(fit, "wave", "sc:wave"); y <- lincom2(fit, "wave", "wave:st")[2, ]
  rbind(x, y) %>% mutate(model = model)
}
grp3 <- function(term) case_when(grepl("sc", term) ~ "SC", grepl("st", term) ~ "ST", TRUE ~ "All Others")
plot_fig4 <- function(d) ggplot(d, aes(model, coef, colour = term, shape = term,
                                      ymin = coef - 1.96 * se, ymax = coef + 1.96 * se)) +
  geom_point(position = position_dodge(width = 0.5)) +
  geom_errorbar(position = position_dodge(width = 0.5), width = 0.5) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(x = "Outcome Variable", y = "Access likelihood change in percentage points",
       colour = "Social Group", shape = "Social Group") +
  theme_bw() + theme(strip.background = element_rect(fill = NA, color = "black"))
plot_fig6 <- function(d) ggplot(d, aes(model, coef, colour = term, shape = term,
                                      ymin = coef - 1.96 * se, ymax = coef + 1.96 * se)) +
  geom_point(position = position_dodge(width = 0.5)) +
  geom_errorbar(position = position_dodge(width = 0.5), width = 0.5) +
  geom_hline(yintercept = 0, color = "red", linetype = 2) +
  labs(x = "Outcome Variable", y = "Absolute change in the outcome variable",
       colour = "Social Group", shape = "Social Group") +
  theme_bw() + theme(strip.background = element_rect(fill = NA, color = "black"))

# Fig. 4 and Fig. 6: SC and ST split, household FE (models from dd_*_vfe.hfe_scst.R)
f4 <- bind_rows(lincom3(model.dd.hfe.uselpg.sc_st, "LPG Connection"),
                lincom3(model.dd.hfe.convenience.sc_st, "LPG Home Delivery"),
                lincom3(model.dd.hfe.usegrid.sc_st, "Grid Connection")) %>% mutate(term = grp3(term))
f6 <- bind_rows(lincom3(model.dd.hfe.duration_day.sc_st, "Daily Supply Hours"),
                lincom3(model.dd.hfe.duration_night.sc_st, "Evening Supply Hours"),
                lincom3(model.dd.hfe.reliability.sc_st, "Outage Days"),
                lincom3(model.dd.hfe.quality_fluc.sc_st, "Fluctuation Voltage Days"),
                lincom3(model.dd.hfe.quality_low.sc_st, "Low Voltage Days")) %>% mutate(term = grp3(term))

# Fig. 5 and Fig. 7: by state, household FE, refitted exactly as in the state scripts
st_names <- c(BI = "Bihar", JK = "Jharkhand", MP = "Madhya Pradesh", OD = "Odisha", UP = "Uttar Pradesh", WB = "West Bengal")
st_code <- c("Uttar Pradesh" = 9, "Bihar" = 10, "West Bengal" = 19, "Jharkhand" = 20, "Odisha" = 21, "Madhya Pradesh" = 23)
hf <- function(y, d) feols(as.formula(paste(y, "~ scst*wave + hhsize + lnexp + bplaay | hh")), data = d, weights = d$weights)
f5 <- f7 <- NULL
for (s in names(st_names)) {
  ps <- pool %>% filter(state == st_code[[st_names[[s]]]])
  for (y in c("uselpg", "convenience", "usegrid"))
    f5 <- bind_rows(f5, lincom2(hf(y, ps), "wave", "scst:wave") %>% mutate(state = s, model = y))
  pe <- ps %>% dplyr::select(all_of(elec_respvars), village, hh, age, hhsize, bplaay, scst, sc, st, wave,
                             gender, religion, education, lnexp, weights) %>% na.omit()
  for (y in elec_respvars)
    f7 <- bind_rows(f7, lincom2(hf(y, pe), "wave", "scst:wave") %>% mutate(state = s, model = y))
}
f5 <- f5 %>% mutate(model = recode(model, uselpg = "LPG Connection", convenience = "LPG Home Delivery", usegrid = "Grid Connection"),
                    term = ifelse(grepl("scst", term), "SC/ST", "All Others"))
f7 <- f7 %>% mutate(model = recode(model, duration_day = "Daily Supply Hours", duration_night = "Evening Supply Hours",
                                   reliability = "Outage Days", quality_fluc = "Fluctuation Voltage Days", quality_low = "Low Voltage Days"),
                    term = ifelse(grepl("scst", term), "SC/ST", "All Others"))
# Sanity check: the deposited formula recomputed here equals the deposited figure data
chk <- function(a, b) max(abs(sort(as.numeric(a)) - sort(as.numeric(b))), na.rm = TRUE)
cat("max |se_pub - deposited coefs_access$se|:", signif(chk(f5$se_pub, coefs_access$se), 3), "\n")
cat("max |se_pub - deposited coefs_elec$se|:", signif(chk(f7$se_pub, coefs_elec$se), 3), "\n")
cat("max |coef - deposited coefs_elec$coef|:", signif(chk(f7$coef, coefs_elec$coef), 3), "\n")

plot_fig5 <- function(d) ggplot(d, aes(state, coef, colour = term, shape = term,
                                      ymin = coef - 1.96 * se, ymax = coef + 1.96 * se)) +
  geom_point(position = position_dodge(width = 0.5)) +
  geom_errorbar(position = position_dodge(width = 0.5), width = 0.5) +
  geom_hline(yintercept = 0, colour = "black", linetype = 2) +
  facet_wrap(~model, ncol = 2) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(x = "State", y = "Access likelihood change in percentage points", colour = "Social Group", shape = "Social Group") +
  coord_cartesian(ylim = c(-0.1, 0.6)) + theme_bw() +
  theme(strip.background = element_rect(fill = NA, color = "black"), legend.position = c(0.75, 0.25))
plot_fig7 <- function(d) ggplot(d, aes(state, coef, colour = term, shape = term,
                                      ymin = coef - 1.96 * se, ymax = coef + 1.96 * se)) +
  geom_point(position = position_dodge(width = 0.5)) +
  geom_errorbar(position = position_dodge(width = 0.5), width = 0.5) +
  geom_hline(yintercept = 0, colour = "black", linetype = 2) +
  facet_wrap(~model) +
  labs(x = "State", y = "Absolute change in the outcome variable", colour = "Social Group", shape = "Social Group") +
  theme_bw() + theme(strip.background = element_rect(fill = NA, color = "black"), legend.position = c(0.85, 0.25))

figs <- list(
  list("fig4_improvement_access_scst", f4, plot_fig4, 6, 6 * 0.618),
  list("fig5_improvement_state_access", f5, plot_fig5, 6, 6),
  list("fig6_improvement_electricity_scst", f6, plot_fig6, 9, 9 * 0.618),
  list("fig7_improvement_state_electricity", f7, plot_fig7, 8, 10 * 0.618))
for (f in figs) for (v in c("as_published", "updated")) {
  d <- f[[2]] %>% mutate(se = if (v == "as_published") se_pub else se_cl)
  ggsave(file.path(out, sprintf("%s_%s.png", f[[1]], v)), plot = f[[3]](d), device = "png",
         width = f[[4]], height = f[[5]], units = "in")
}

# Table of every bar: published vs corrected 95% CI, and whether "excludes zero" changes
fig_id <- c(fig4_improvement_access_scst = "Fig. 4", fig5_improvement_state_access = "Fig. 5",
            fig6_improvement_electricity_scst = "Fig. 6", fig7_improvement_state_electricity = "Fig. 7")
tab <- bind_rows(lapply(figs, function(f) f[[2]] %>% mutate(figure = fig_id[[f[[1]]]], state = if ("state" %in% names(.)) state else "all"))) %>%
  transmute(figure, state, outcome = model, group = term, estimate = coef, se_published = se_pub, se_corrected = se_cl,
            lo_published = coef - 1.96 * se_pub, hi_published = coef + 1.96 * se_pub,
            lo_corrected = coef - 1.96 * se_cl, hi_corrected = coef + 1.96 * se_cl,
            sig_published = lo_published > 0 | hi_published < 0, sig_corrected = lo_corrected > 0 | hi_corrected < 0)
write.csv(tab, file.path(out, "fig4to7_bar_intervals.csv"), row.names = FALSE)
cat("bars:", nrow(tab), " ratio se_corrected/se_published: median", round(median(tab$se_corrected / tab$se_published, na.rm = TRUE), 2),
    "range", round(min(tab$se_corrected / tab$se_published, na.rm = TRUE), 2), "to", round(max(tab$se_corrected / tab$se_published, na.rm = TRUE), 2), "\n")
cat("\nBars whose 95% CI changes from excluding to including zero (or back):\n")
print(tab %>% filter(sig_published != sig_corrected) %>% mutate(across(where(is.numeric), ~ round(.x, 3))), row.names = FALSE)
