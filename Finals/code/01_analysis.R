# 01_analysis.R
# Author: Abishek Nippani | Created: 10 Dec 2026 | Last updated: 11 Dec 2026
# Runs every estimate in the paper and saves them as CSV files in output/estimates/: the event study with the
# district migration measure (CMM), the within-district design with the SECC-Census gap, the stage split, the
# decomposition, HonestDiD sensitivity, the did_had diagnostics and the village regressions.

source("code/00_setup.R")
panel <- fread(file.path(DATA, "ac_panel.csv"))
cross <- fread(file.path(DATA, "ac_cross.csv"))
vil   <- fread(file.path(DATA, "village.csv"))

# Exposures in SD units across constituencies (CMM: 235 ACs; gap: the 234 with a value)
sd_cmm <- sd(panel[year == 2020, outmig]); sd_gap <- sd(panel[year == 2020, gap_pct], na.rm = TRUE)
for (d in list(panel, cross)) d[, `:=`(cmm_z = outmig / sd_cmm, gap_z = gap_pct / sd_gap)]
panel[, dist_year := paste(district, year)]

# ---- 1. Event study, CMM (between districts): AC FE + election FE --------------------------------------------
x_cmm <- event_vars(panel, "cmm_z", CONTROLS)
OUT <- c("lel_tot", "lel_m", "lel_f", "lvo_tot", "lvo_m", "lvo_f", "to_tot")
es_cmm <- lapply(setNames(OUT, OUT), function(y) fit(panel, y, x_cmm, fe = "ac_no", time = "year",
                                                     report = c("M_2015", "M_2025")))
fwrite(rbindlist(lapply(es_cmm, `[[`, "table")), file.path(EST, "es_cmm.csv"))

# ---- 2. Within districts, SECC-Census gap: AC FE + district x election FE -------------------------------------
pg <- panel[!is.na(gap_z)]
x_gap <- event_vars(pg, "gap_z", CONTROLS_W)
es_gap <- rbindlist(lapply(c("lel_tot", "lel_m", "lel_f", "lvo_tot"), function(y)
  fit(pg, y, x_gap, fe = c("ac_no", "dist_year"), report = c("M_2015", "M_2025"))$table))
fwrite(es_gap, file.path(EST, "es_gap_within.csv"))

# ---- 3. Stage split: 2020-25 change = routine revision + SIR deletions + claims and additions ------------------
# Each piece on the exposure, one row per AC; the three coefficients add up to the total.
cs <- cross[!is.na(stage1)]
stages <- rbind(
  rbindlist(lapply(c("d_el", "stage1", "stage2", "stage3"), function(y)
    fit(cs, y, c("cmm_z", CONTROLS), boot = NULL)$table))[, design := "CMM, all electors"],
  rbindlist(lapply(c("d_el_m", "stage1_m", "stage2_m", "stage3_m"), function(y)
    fit(cs[!is.na(gap_z)], y, c("gap_z", CONTROLS_W), fe = "district", boot = NULL)$table))[, design := "Gap within district, men"])
fwrite(stages, file.path(EST, "stage_split.csv"))

# ---- 4. Decomposition: does the SIR deletion rate account for the electors and votes gaps? ---------------------
decomp <- rbindlist(lapply(c("d_el", "d_vo"), function(y) rbind(
  fit(cross, y, c("cmm_z", CONTROLS), boot = NULL)$table[, model := "exposure only"],
  fit(cross, y, c("cmm_z", CONTROLS, "del_rate"), boot = NULL)$table[, model := "plus SIR deletion rate"],
  fit(cross, "del_rate", c("cmm_z", CONTROLS), boot = NULL)$table[, model := "deletion rate on exposure"])))
fwrite(decomp, file.path(EST, "decomposition.csv"))

# ---- 5. HonestDiD: relative magnitudes, one pre-period (2015) ----------------------------------------------------
honest <- rbindlist(lapply(c("lel_tot", "lvo_tot"), function(y) {
  f <- es_cmm[[y]]
  r <- createSensitivityResults_relativeMagnitudes(betahat = f$table$coef, sigma = (f$V + t(f$V)) / 2,
                                                   numPrePeriods = 1, numPostPeriods = 1, Mbarvec = seq(0, 1, 0.25))
  data.table(outcome = y, Mbar = r$Mbar, lb = r$lb, ub = r$ub)
}))
fwrite(honest, file.path(EST, "honestdid.csv"))

# ---- 6. did_had diagnostics (de Chaisemartin et al. 2025): adoption without untreated units ------------------
# Dose = CMM in 2025, 0 before. The did_had estimator needs "quasi-stayers" with dose near 0; the lowest CMM is 13.1,
# so it is expected to fail, and we record whether it does. The Yatchew and Stute tests check the condition under which the
# TWFE slope is still a valid summary: E[change in y | dose] is linear in the dose (2020-25), and, as a placebo, in
# the 2015-20 change. Heteroskedasticity-robust version.
hd <- panel[, .(ac_no, year, lvo_tot, lel_tot, dose = fifelse(year == 2025, outmig, 0))][, t := match(year, c(2015, 2020, 2025))]
had_status <- tryCatch({ did_had(df = as.data.frame(hd), outcome = "lvo_tot", group = "ac_no", time = "t",
                                 treatment = "dose", effects = 1, graph_off = TRUE); "ran" },
                       error = function(e) paste("failed:", conditionMessage(e)))
# The dose varies by district, so the test is run on district means (37 points; ties at AC level break it).
wide <- dcast(panel, ac_no + district + outmig ~ year, value.var = c("lel_tot", "lvo_tot"))
yat <- rbindlist(lapply(c("lel_tot", "lvo_tot"), function(y) rbindlist(lapply(c("2020-25", "2015-20 (placebo)"), function(per) {
  yrs <- if (per == "2020-25") c(2025, 2020) else c(2020, 2015)
  wide[, dy := get(paste0(y, "_", yrs[1])) - get(paste0(y, "_", yrs[2]))]
  dd <- as.data.frame(wide[, .(dy = mean(dy)), by = .(district, dose = outmig)])
  r <- yatchew_test(dd, Y = "dy", D = "dose", het_robust = TRUE)$results
  s <- stute_test(df = dd, Y = "dy", D = "dose", seed = SEED)   # the test recommended in the current did_had paper
  data.table(outcome = y, period = per, statistic = r[1, 3], p = r[1, 4], stute_stat = s$results[1, 1], stute_p = s$results[1, 2],
             n_districts = nrow(dd))
}))))
yat[, did_had_estimator := had_status]
fwrite(yat, file.path(EST, "did_had_yatchew.csv"))

# ---- 7. Villages within constituencies: AC FE, weights = pre-SIR electors, SE clustered by AC ------------------
wins <- function(z) pmin(pmax(z, quantile(z, .01, na.rm = TRUE)), quantile(z, .99, na.rm = TRUE))
for (z in c("gap", "gap_sc", "gap_nsc", "secc_old")) set(vil, j = z, value = wins(vil[[z]]))
vreg <- function(d, y, x, spec, iv = NULL) {
  d <- copy(d)[, xs := get(x) / sd(get(x))]
  f <- if (is.null(iv)) paste(y, "~ xs | ac") else { d[, zs := get(iv) / sd(get(iv))]; paste(y, "~ 1 | ac | xs ~ zs") }
  m <- feols(as.formula(f), data = d, weights = ~pre_tot, cluster = ~ac)
  data.table(spec, outcome = y, coef = coef(m)[[1]], se = se(m)[[1]], p = pvalue(m)[[1]], n = nobs(m),
             mean_y = d[, weighted.mean(get(y), pre_tot)])
}
halves <- vil[n_sc >= 50 & n_nsc >= 50 & !is.na(gap_sc) & !is.na(gap_nsc)]
village <- rbind(
  vreg(vil, "y_men_away_1845", "gap", "Gap"), vreg(vil, "y_all", "gap", "Gap"),
  vreg(halves, "y_men_away_1845", "gap_nsc", "Non-SC gap, IV with SC gap", "gap_sc"),
  vreg(vil[!is.na(secc_old)], "y_men_away_46up", "secc_old", "Positive control: SECC share 61+"))
fwrite(village, file.path(EST, "village.csv"))

cat("01_analysis: done\n")
