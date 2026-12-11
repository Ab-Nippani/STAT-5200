# make_analysis_data.R
# Author: Abishek Nippani | Created: 10 Dec 2026 | Last updated: 10 Dec 2026
# Internal use only. Builds the three analysis files in data/ from the project's cleaned data (built by the
# scripts in data_creation/pipeline/, which need raw ECI, Census, SHRUG and deletion-list files not shared here).
#   data/ac_panel.csv   235 constituencies x 3 elections (2015, 2020, 2025): electors, votes, exposures, controls
#   data/ac_cross.csv   one row per constituency: 2020-25 changes, the stage split, SIR deletion rates
#   data/village.csv    rural villages linked to booths: deletion rates and the village SECC-Census gap
# Run from the submission folder: Rscript data_creation/make_analysis_data.R

library(data.table)
SRC <- "../data"   # the project's data folder (clean/ and raw/parsed/)

panel <- fread(file.path(SRC, "clean/panel.csv"))[in_main == 1]
gap   <- fread(file.path(SRC, "clean/secc_gap_ac.csv"))[, .(ac_no, gap_pct)]
booth <- fread(file.path(SRC, "clean/booth_counts.csv"))

# ---- 1. Constituency panel -----------------------------------------------------------------------------------
keep <- c("ac_no", "year", "district", "division", "outmig", "sr_adult", "urban_share", "sc_share", "lit_rate",
          "muslim_share", "el_tot", "el_m", "el_f", "vo_tot", "vo_m", "vo_f",
          "lel_tot", "lel_m", "lel_f", "lvo_tot", "lvo_m", "lvo_f", "to_tot", "to_m", "to_f")
acp <- merge(panel[year %in% c(2015, 2020, 2025), ..keep], gap, by = "ac_no", all.x = TRUE)
stopifnot(uniqueN(acp$ac_no) == 235, uniqueN(acp$district) == 37)
fwrite(acp, "data/ac_panel.csv")

# ---- 2. Constituency cross-section: changes, stages, deletion rates ----------------------------------------
ac <- booth[, .(pre = sum(pre_tot), pre_m = sum(pre_m), pre_f = sum(pre_f),
                draft = sum(draft_tot), draft_m = sum(draft_m), draft_f = sum(draft_f), deleted = sum(del_tot, na.rm = TRUE)),
            by = .(ac_no = ac)]
w <- dcast(acp, ac_no ~ year, value.var = c("el_tot", "el_m", "el_f", "vo_tot"))
cross <- merge(acp[year == 2020, .(ac_no, district, division, outmig, sr_adult, gap_pct, urban_share, sc_share,
                                   lit_rate, muslim_share)], w, by = "ac_no")
cross <- merge(cross, ac, by = "ac_no")
cross[, `:=`(d_el    = 100 * log(el_tot_2025 / el_tot_2020),
             d_el_pre = 100 * log(el_tot_2020 / el_tot_2015),
             d_vo    = 100 * log(vo_tot_2025 / vo_tot_2020),
             stage1  = 100 * log(pre / el_tot_2020),      # routine revision, 2020 roll -> June 2025
             stage2  = 100 * log(draft / pre),            # the SIR's deletions
             stage3  = 100 * log(el_tot_2025 / draft),    # claims, objections and additions
             stage1_m = 100 * log(pre_m / el_m_2020), stage2_m = 100 * log(draft_m / pre_m),
             stage3_m = 100 * log(el_m_2025 / draft_m), d_el_m = 100 * log(el_m_2025 / el_m_2020),
             del_rate = 100 * deleted / el_tot_2020)]
# ACs 181 and 208 have a booth with a missing draft count, so their stages are NA (233 ACs in the stage split)
stopifnot(nrow(cross) == 235, sum(is.na(cross$stage1)) == 2,
          max(abs(cross$d_el - cross$stage1 - cross$stage2 - cross$stage3), na.rm = TRUE) < 1e-9)
fwrite(cross, "data/ac_cross.csv")

# ---- 3. Villages -------------------------------------------------------------------------------------------
links <- fread(file.path(SRC, "clean/booth_village.csv"))[link != "", .(ac, part, shrid2)]
del <- fread(file.path(SRC, "raw/parsed/asd_full_counts.csv"))
away <- del[sex == "M" & reason %in% c("absent", "shifted"),
            .(m_away_1845 = sum(n[age_band %in% c("18-25", "26-35", "36-45")]),
              m_away_46up = sum(n[age_band %in% c("46-60", "61-80", "81+")])), by = .(ac, part)]
b <- merge(merge(links, booth, by = c("ac", "part")), away, by = c("ac", "part"), all.x = TRUE)
b <- b[!is.na(pre_tot)]
for (x in c("m_away_1845", "m_away_46up")) set(b, which(is.na(b[[x]])), x, 0L)
main_ac <- b[, .(el = sum(pre_tot)), by = .(shrid2, ac)][order(shrid2, -el)][, .SD[1], by = shrid2][, .(shrid2, ac)]
v <- b[, lapply(.SD, sum), by = shrid2, .SDcols = c("pre_tot", "pre_m", "del_tot", "m_away_1845", "m_away_46up")]
v <- merge(merge(v, main_ac, by = "shrid2"), fread(file.path(SRC, "clean/village_gap.csv")), by = "shrid2")
v <- v[census_m7 >= 100 & census_f7 >= 100 & pre_tot >= 100 & !is.na(gap)]
v[, `:=`(y_all = 100 * del_tot / pre_tot, y_men_away_1845 = 100 * m_away_1845 / pre_m,
         y_men_away_46up = 100 * m_away_46up / pre_m)]
fwrite(v[, .(shrid2, ac, pre_tot, y_all, y_men_away_1845, y_men_away_46up, gap, gap_sc, gap_nsc, n_sc, n_nsc, secc_old)],
       "data/village.csv")
cat("Built data/ac_panel.csv, data/ac_cross.csv, data/village.csv\n")
