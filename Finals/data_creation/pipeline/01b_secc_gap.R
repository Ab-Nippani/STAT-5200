# 01b_secc_gap.R  (copy of code/current/01b_secc_gap.R, for reference; internal use only)
# Author: Abishek Nippani | Created: Nov 2026 | Last updated: 23 Nov 2026 | Copied: 10 Dec 2026
# Constituency-level male out-migration from the gap between two 2011 enumerations of the same villages:
#
# 01b_secc_gap.R
# Constituency-level male out-migration from the gap between two 2011 enumerations of the same villages:
#   extra_men = (SECC men 7+ / Census men 7+) / (SECC women 7+ / Census women 7+)
# The Census (9-28 Feb 2011) counts a man at home only if he is back by 28 Feb 2011; otherwise he is counted where
# found. SECC (2011-13; rosters pre-filled from the 2010 National Population Register) records as members men away on
# short-term seasonal migration expected back within 6 months, and by rule excludes men away longer (SECC rural
# enumerator manual, pp. 24-25). So the gap measures short-term male absence, plus any long-term migrants left on the
# pre-filled rosters; see design and process/secc_enumeration_rule.md. Across districts the gap is r = 0.79 with CMM
# (Spearman 0.32; 06d_secc_checks.R). gap_pct = 100 x (extra_men - 1).
# Rural villages only (SECC urban covers 133 towns). Each village is assigned wholly to the AC holding most of it.
# AC 22 (Sheohar) has no SHRUG constituency link; it is the whole of Sheohar district, so it gets the district value.
# AC 230 (Gaya Town) is entirely urban and has no value.
#
# Output: data/clean/secc_gap_ac.csv (ac_no, extra_men, gap_pct, n_villages, census_pop7)
source("code/current/00_setup.R")
shrug <- function(f, ...) fread(file.path(SHRUG_DIR, f), ...)

# SECC tot_m / tot_f are shares of tot_p; m_06 / f_06 are counts
sv <- shrug("shrug-secc-mord-rural-csv/secc_rural_shrid.csv", select = c("shrid2", "tot_p", "tot_m", "tot_f", "m_06", "f_06"))[startsWith(shrid2, "11-10-")]
pv <- shrug("shrug-pca11-csv/pc11_pca_clean_shrid.csv", select = c("shrid2", "pc11_pca_tot_m", "pc11_pca_tot_f", "pc11_pca_m_06", "pc11_pca_f_06"))
v <- merge(sv, pv, by = "shrid2")
v[, `:=`(secc_m7 = tot_p * tot_m - m_06, secc_f7 = tot_p * tot_f - f_06,
         cens_m7 = pc11_pca_tot_m - pc11_pca_m_06, cens_f7 = pc11_pca_tot_f - pc11_pca_f_06)]
v <- v[secc_m7 > 0 & secc_f7 > 0 & cens_m7 > 0 & cens_f7 > 0]
check(nrow(v) > 36000, "fewer than 36,000 usable rural villages")

key <- shrug("shrug-con-keys-csv/shrid_frag_con08_key.csv", select = c("shrid2", "ac08_id", "fragment_wt_con08"))[startsWith(ac08_id, "2008-10-")]
key <- key[order(-fragment_wt_con08)][, .SD[1], by = shrid2][, ac_no := as.integer(substr(ac08_id, 9, 11))]
v <- merge(v, key[, .(shrid2, ac_no)], by = "shrid2", all.x = TRUE)
v[substr(shrid2, 7, 9) == "205", ac_no := 22L]   # Sheohar district (pc11 code 205) = AC 22
cat("villages without an AC:", v[is.na(ac_no), .N], " population 7+:", v[is.na(ac_no), sum(cens_m7 + cens_f7)], "\n")

gap <- v[!is.na(ac_no), .(extra_men = (sum(secc_m7) / sum(cens_m7)) / (sum(secc_f7) / sum(cens_f7)),
                          n_villages = .N, census_pop7 = sum(cens_m7 + cens_f7)), by = ac_no]
gap[, gap_pct := 100 * (extra_men - 1)]
main <- load_panel()[year == REF_YEAR & in_main == 1, ac_no]
check(setequal(setdiff(main, gap$ac_no), 230L), "main-sample ACs without a gap value other than Gaya Town")
setorder(gap, ac_no)
fwrite(gap[, .(ac_no, extra_men, gap_pct, n_villages, census_pop7)], file.path(CLEAN, "secc_gap_ac.csv"))
cat("01b_secc_gap: done;", nrow(gap), "ACs; gap_pct mean", round(mean(gap$gap_pct), 2), "sd", round(sd(gap$gap_pct), 2), "\n")
