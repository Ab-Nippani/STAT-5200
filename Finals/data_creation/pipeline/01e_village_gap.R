# 01e_village_gap.R  (copy of code/current/01e_village_gap.R, for reference; internal use only)
# Author: Abishek Nippani | Created: Nov 2026 | Last updated: 13 Nov 2026 | Copied: 10 Dec 2026
# Village-level migration measures for the booth regressions (05c), rural Census 2011 villages of Bihar:
#
# 01e_village_gap.R
# Village-level migration measures for the booth regressions (05c), rural Census 2011 villages of Bihar:
#   gap        SECC-Census gap, ages 7+ (as in 01b, one village at a time):
#              100 x [(SECC men 7+ / Census men 7+) / (SECC women 7+ / Census women 7+) - 1]
#   gap_sc     the same gap for SC residents only (all ages; neither source splits SC counts by age)
#   gap_nsc    the same gap for non-SC residents only (all ages). The two halves are separate counts of different
#              households, so one can instrument the other (enumeration noise that is specific to a household roster
#              cancels; noise common to the whole village does not).
#   gap_child  the same gap for children 0-6: a placebo. Young children do not migrate for work, so it measures
#              enumeration differences between the two sources, not migration.
#   census_sr  Census 2011 adult sex ratio, men 7+ per 100 women 7+ (lower = more men away). Independent of SECC.
#   secc_old   SECC share of residents aged 61+ (%): a positive control for the linkage (older villages should lose
#              more electors as "dead").
#   census_m7, census_f7, census_pop  sizes, for sample restrictions.
# SECC tot_m / tot_f are shares of tot_p; m_06, f_06, sc_m, sc_f are counts. Gaps are left unwinsorised here.
#
# Output: data/clean/village_gap.csv
source("code/current/00_setup.R")
shrug <- function(f, ...) fread(file.path(SHRUG_DIR, f), ...)

s <- shrug("shrug-secc-mord-rural-csv/secc_rural_shrid.csv",
           select = c("shrid2", "tot_p", "tot_m", "tot_f", "m_06", "f_06", "sc_m", "sc_f", "age_61_above_m", "age_61_above_f"))[startsWith(shrid2, "11-10-")]
p <- shrug("shrug-pca11-csv/pc11_pca_clean_shrid.csv",
           select = c("shrid2", "pc11_pca_tot_p", "pc11_pca_tot_m", "pc11_pca_tot_f", "pc11_pca_m_06", "pc11_pca_f_06",
                      "pc11_pca_m_sc", "pc11_pca_f_sc"))
v <- merge(s, p, by = "shrid2")
cat("villages in both SECC and Census:", nrow(v), "; dropped for SECC sex shares above 1:", v[!(tot_m <= 1 & tot_f <= 1), .N], "\n")
v <- v[tot_m <= 1 & tot_f <= 1]

v[, `:=`(secc_m = tot_p * tot_m, secc_f = tot_p * tot_f)]
gapf <- function(sm, sf, cm, cf) 100 * ((sm / cm) / (sf / cf) - 1)
v[, `:=`(census_m7 = pc11_pca_tot_m - pc11_pca_m_06, census_f7 = pc11_pca_tot_f - pc11_pca_f_06)]
v[, gap       := gapf(secc_m - m_06, secc_f - f_06, census_m7, census_f7)]
v[, gap_sc    := gapf(sc_m, sc_f, pc11_pca_m_sc, pc11_pca_f_sc)]
v[, gap_nsc   := gapf(secc_m - sc_m, secc_f - sc_f, pc11_pca_tot_m - pc11_pca_m_sc, pc11_pca_tot_f - pc11_pca_f_sc)]
v[, gap_child := gapf(m_06, f_06, pc11_pca_m_06, pc11_pca_f_06)]
v[, census_sr := 100 * census_m7 / census_f7]
v[, secc_old := 100 * (age_61_above_m + age_61_above_f) / tot_p]
# smallest group behind each half and the child gap (for minimum-size restrictions)
v[, n_sc  := pmin(sc_m, sc_f, pc11_pca_m_sc, pc11_pca_f_sc)]
v[, n_nsc := pmin(secc_m - sc_m, secc_f - sc_f, pc11_pca_tot_m - pc11_pca_m_sc, pc11_pca_tot_f - pc11_pca_f_sc)]
v[, n_child := pmin(m_06, f_06, pc11_pca_m_06, pc11_pca_f_06)]
for (x in c("gap", "gap_sc", "gap_nsc", "gap_child", "census_sr", "secc_old")) set(v, which(!is.finite(v[[x]])), x, NA_real_)

out <- v[, .(shrid2, gap, gap_sc, gap_nsc, gap_child, census_sr, secc_old, census_m7, census_f7, census_pop = pc11_pca_tot_p, n_sc, n_nsc, n_child)]
check(nrow(out) > 36000 && !anyDuplicated(out$shrid2), "village gap file: too few villages or duplicates")
setorder(out, shrid2)
fwrite(out, file.path(CLEAN, "village_gap.csv"))
cat("01e_village_gap: done;", nrow(out), "villages; gap median", round(median(out$gap, na.rm = TRUE), 2), "\n")
