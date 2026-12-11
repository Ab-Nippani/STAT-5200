# 01_build_data.R  (copy of code/current/01_build_data.R, for reference; internal use only)
# Author: Abishek Nippani | Created: Nov 2026 | Last updated: 06 Nov 2026 | Copied: 10 Dec 2026
# Raw files -> analysis data.
#
# 01_build_data.R
# Raw files -> analysis data.
#   1. ECI results 2010-2025 -> data/clean/eci_ac_year.csv (electors, votes by sex; AC x election)
#   2. Exposure and covariates -> data/clean/district_exposure.csv, data/clean/ac_covariates.csv
#   3. AC x election panel     -> data/clean/panel.csv
#   4. ASD deletion lists      -> data/clean/asd_counts.csv, data/clean/asd_booths.csv
#
# Definitions
#   el_*: all electors (general + service; total also includes third gender)
#   vo_*: EVM votes, excluding postal ballots
#   outmig = -100 x male CMM: % of the 2001 male 10-19 cohort missing at 20-29 in 2011, net of survival 0.975
#   AC covariates: Census 2011 via SHRUG v2.1 (2008 AC boundaries); Muslim share from the district C-1 table
source("code/current/00_setup.R")

# ---- 1. ECI ------------------------------------------------------------------------------------
# 2010, 2015: statistical-report PDFs ('CONSTITUENCY DATA - SUMMARY' blocks; needs poppler's pdftotext).
# The last four integers on the electors TOTAL and voters GENERAL lines are men, women, others, total.
parse_pdf_report <- function(file, year) {
  txt <- paste(system2("pdftotext", c("-layout", shQuote(file), "-"), stdout = TRUE), collapse = "\n")
  blocks <- strsplit(txt, "CONSTITUENCY DATA\\s*-\\s*SUMMARY", perl = TRUE)[[1]][-1]
  last4 <- function(sec, label) {
    line <- grep(label, strsplit(sec, "\n")[[1]], value = TRUE)
    check(length(line) == 1, paste(year, label, "line not unique"))
    x <- as.integer(regmatches(line, regexec("(\\d+)\\s+(\\d+)\\s+(\\d+)\\s+(\\d+)\\s*$", line))[[1]][2:5])
    check(sum(x[1:3]) == x[4], paste(year, label, "components != total"))
    x
  }
  rbindlist(lapply(blocks, function(blk) {
    el <- last4(regmatches(blk, regexec("ELECTORS(.*?)VOTERS", blk))[[1]][2], "TOTAL")
    vo <- last4(regmatches(blk, regexec("VOTERS(.*?)POLLING PERCENTAGE", blk))[[1]][2], "GENERAL")
    data.table(ac_no = as.integer(regmatches(blk, regexec("CONSTITUENCY\\s*:\\s*(\\d+)", blk, ignore.case = TRUE))[[1]][2]),
               year = year, el_m = el[1], el_f = el[2], el_tot = el[4], vo_m = vo[1], vo_f = vo[2], vo_tot = vo[4])
  }))
}
# 2020: one sheet per AC ('S04-1-Valmikinagar'); column 2 = row labels, columns 3-6 = men, women, third gender, total
parse_2020 <- function(file) rbindlist(lapply(excel_sheets(file), function(s) {
  d <- suppressMessages(read_excel(file, sheet = s, col_names = FALSE))
  sec <- tolower(trimws(as.character(d[[1]]))); lab <- tolower(trimws(as.character(d[[2]])))
  i_el <- which(sec == "ii. electors"); i_vo <- which(sec == "iii. voters")
  r_el <- which(seq_along(lab) > i_el & seq_along(lab) < i_vo & startsWith(lab, "4. total"))
  r_vo <- which(seq_along(lab) > i_vo & startsWith(lab, "1. general"))[1]
  el <- as.integer(unlist(d[r_el, 3:6])); vo <- as.integer(unlist(d[r_vo, 3:6]))
  check(sum(el[1:3]) == el[4] && sum(vo[1:3]) == vo[4], paste("2020 sheet", s, "components != total"))
  data.table(ac_no = as.integer(strsplit(s, "-")[[1]][2]), year = 2020L,
             el_m = el[1], el_f = el[2], el_tot = el[4], vo_m = vo[1], vo_f = vo[2], vo_tot = vo[4])
}))
# 2025: table 11 'All Electors' columns 10-13 (men, women, third gender, total); table 12 'Electors who Voted' columns 9-11
parse_2025 <- function(f_el, f_vo) {
  rd <- function(f) { d <- as.data.table(suppressMessages(read_excel(f, col_names = FALSE)))
                      d[, ac_no := suppressWarnings(as.integer(...1))][!is.na(ac_no)] }
  h_el <- suppressMessages(read_excel(f_el, col_names = FALSE, n_max = 3))
  h_vo <- suppressMessages(read_excel(f_vo, col_names = FALSE, n_max = 3))
  check(h_el[[10]][2] == "All Electors" && h_el[[13]][3] == "TOTAL", "2025 table 11 layout changed")
  check(h_vo[[9]][2] == "Electors who Voted" && h_vo[[12]][3] == "POSTAL", "2025 table 12 layout changed")
  el <- rd(f_el)[, .(ac_no, el_m = as.integer(...10), el_f = as.integer(...11), el_oth = as.integer(...12), el_tot = as.integer(...13))]
  check(el[, all(el_m + el_f + el_oth == el_tot)], "2025 electors components != total")
  vo <- rd(f_vo)[, .(ac_no, vo_m = as.integer(...9), vo_f = as.integer(...10), vo_tot = as.integer(...9) + as.integer(...10) + as.integer(...11))]
  merge(el, vo, by = "ac_no")[, .(ac_no, year = 2025L, el_m, el_f, el_tot, vo_m, vo_f, vo_tot)]
}
e <- file.path(RAW, "eci")
eci <- rbind(parse_pdf_report(file.path(e, "bihar2010_statistical_report.pdf"), 2010L),
             parse_pdf_report(file.path(e, "bihar2015_statistical_report.pdf"), 2015L),
             parse_2020(file.path(e, "bihar2020_8_constituency_data_summary.xlsx")),
             parse_2025(file.path(e, "bihar2025_11_AC_wise_electors.xlsx"), file.path(e, "bihar2025_12_AC_wise_voters.xlsx")))
setorder(eci, ac_no, year)
check(eci[, .(ok = setequal(ac_no, 1:N_AC) && .N == N_AC), by = year][, all(ok)], "each election must have ACs 1-243 once")
check(eci[, all(vo_tot < el_tot)], "votes exceed electors")
check(all(eci[, round(sum(el_tot) / 1e7, 2), keyby = year]$V1 == STATE_ELECTORS_CRORE), "state elector totals changed")
fwrite(eci, file.path(CLEAN, "eci_ac_year.csv"))

# ---- 2. Exposure (district) and covariates (AC) -------------------------------------------------
c13 <- function(file) {
  j <- fromJSON(file.path(RAW, "census", file)); k <- grep("District - ", names(j), fixed = TRUE, value = TRUE)
  rbindlist(lapply(k, function(x) as.data.table(j[[x]])))[, district := census_name(k)]
}
c01 <- c13("census_c13_bihar_2001_extract.json")
c11 <- c13("census_c13_bihar_2011_extract.json")[district == "arwal", district := "jehanabad"]   # Arwal was carved out of Jehanabad
c11 <- c11[, lapply(.SD, sum), by = district, .SDcols = c("m10_19", "m20_29", "f10_19", "f20_29", "tot_m", "tot_f")]
c11[, youth_share_1019 := (m10_19 + f10_19) / (tot_m + tot_f)]
dex <- merge(c01[, .(district, m10_19_01 = m10_19, f10_19_01 = f10_19)],
             c11[, .(district, m20_29_11 = m20_29, f20_29_11 = f20_29)], by = "district")
check(nrow(c01) == N_DIST && nrow(dex) == N_DIST, "2001 and 2011 districts do not match one-to-one")
S <- CMM_SURVIVAL
dex[, `:=`(cmm_male = (m20_29_11 - S * m10_19_01) / (S * m10_19_01), cmm_female = (f20_29_11 - S * f10_19_01) / (S * f10_19_01))]
dex[, outmig := -100 * cmm_male]

rel_file <- file.path(RAW, "census", "DDW10C-01_MDDS_bihar_religion.XLS")
check(all(suppressMessages(read_excel(rel_file, col_names = FALSE, n_max = 5))[[14]][3:4] == c("Muslim", "Persons")), "C-1: column 14 is not Muslim persons")
rel <- as.data.table(suppressMessages(read_excel(rel_file, col_names = FALSE)))
rel <- rel[...4 == "00000" & ...5 == "000000" & ...7 == "Total" & grepl("^District - ", ...6),
           .(district = census_name(paste0("x|", ...6)), pop = as.numeric(...8), muslim = as.numeric(...14))]
rel[district == "arwal", district := "jehanabad"]
dex <- merge(dex, rel[, .(muslim_share = sum(muslim) / sum(pop)), by = district], by = "district")
dex <- merge(dex, c11[, .(district, youth_share_1019, fpop_11 = tot_f)], by = "district")
DIVISIONS <- list(
  patna = c("patna", "nalanda", "bhojpur", "buxar", "rohtas", "kaimur (bhabua)"), magadh = c("gaya", "jehanabad", "aurangabad", "nawada"),
  saran = SARAN_DIVISION, tirhut = c("muzaffarpur", "pashchim champaran", "purba champaran", "sitamarhi", "sheohar", "vaishali"),
  darbhanga = c("darbhanga", "madhubani", "samastipur"), kosi = c("saharsa", "supaul", "madhepura"),
  purnia = c("purnia", "araria", "kishanganj", "katihar"), bhagalpur = c("bhagalpur", "banka"),
  munger = c("munger", "jamui", "khagaria", "lakhisarai", "sheikhpura", "begusarai"))
dex <- merge(dex, data.table(division = rep(names(DIVISIONS), lengths(DIVISIONS)), district = unlist(DIVISIONS)), by = "district")
check(nrow(dex) == N_DIST, "district table is not 37 rows")
fwrite(dex, file.path(CLEAN, "district_exposure.csv"))

# AC -> 2001 district: the most common Trivedi Centre district name across elections
shrug <- function(f, ...) fread(file.path(SHRUG_DIR, f), ...)
triv <- shrug("shrug-triv-elect-csv/trivedi_elections_clean.csv", select = c("pc01_state_id", "ac08_id", "tr_district_name"))
triv <- triv[pc01_state_id == 10 & ac08_id != "" & !is.na(ac08_id)][, ac_no := as.integer(substr(ac08_id, 9, 11))]
harmonise <- c("west champaran" = "pashchim champaran", "east champaran" = "purba champaran", "arwal" = "jehanabad",
               "ar wal" = "jehanabad", "jahanabad" = "jehanabad", "kaimur" = "kaimur (bhabua)", "kaimur bhabhua" = "kaimur (bhabua)",
               "buxor" = "buxar", "khagari a" = "khagaria", "purnea" = "purnia")
triv[, district := tolower(trimws(tr_district_name))][district %in% names(harmonise), district := harmonise[district]]
ac_district <- triv[, .N, by = .(ac_no, district)][order(ac_no, -N)][, .SD[1], by = ac_no]
check(setequal(ac_district$ac_no, 1:N_AC) && setequal(ac_district$district, dex$district), "AC -> district map incomplete")

# Census 2011 AC aggregates (+ 2001 population and night lights for the pre-trend controls)
covars <- function(p, td, p01, light03, light13) data.table(
  urban_share = pmin(td / p$pc11_pca_tot_p, 1), sc_share = p$pc11_pca_p_sc / p$pc11_pca_tot_p,
  lit_rate = p$pc11_pca_p_lit / (p$pc11_pca_tot_p - p$pc11_pca_p_06), child_share_06 = p$pc11_pca_p_06 / p$pc11_pca_tot_p,
  sr_adult = 1000 * (p$pc11_pca_tot_f - p$pc11_pca_f_06) / (p$pc11_pca_tot_m - p$pc11_pca_m_06),
  pop_growth_0111 = 100 * log(p$pc11_pca_tot_p / p01), lights_growth_0313 = log1p(light13) - log1p(light03),
  pop11_7plus = p$pc11_pca_tot_p - p$pc11_pca_p_06)
lights <- function(d, by) dcast(d[year %in% c(2003, 2013), .(light = mean(dmsp_total_light_cal)), by = c(by, "year")],
                                as.formula(paste(by, "~ year")), value.var = "light")   # two satellites averaged
pca <- shrug("shrug-pca11-csv/pc11_pca_clean_con08.csv")[startsWith(ac08_id, "2008-10-")]
pca <- merge(pca, shrug("shrug-td11-csv/pc11_td_clean_con08.csv", select = c("ac08_id", "pc11_td_tot_p")), by = "ac08_id", all.x = TRUE)
pca <- merge(pca, shrug("shrug-pca01-csv/pc01_pca_clean_con08.csv", select = c("ac08_id", "pc01_pca_tot_p")), by = "ac08_id", all.x = TRUE)
pca <- merge(pca, lights(shrug("shrug-dmsp-csv/dmsp_con08.csv")[startsWith(ac08_id, "2008-10-")], "ac08_id"), by = "ac08_id", all.x = TRUE)
pca[is.na(pc11_td_tot_p), pc11_td_tot_p := 0]          # no town in the AC
ac_cov <- cbind(ac_no = as.integer(substr(pca$ac08_id, 9, 11)), covars(pca, pca$pc11_td_tot_p, pca$pc01_pca_tot_p, pca$`2003`, pca$`2013`))
check(setequal(setdiff(1:N_AC, ac_cov$ac_no), ACS_NO_SHRUG), "ACs missing from SHRUG changed")
sr_fit <- lm(sr_adult ~ urban_share + I(urban_share^2), data = ac_cov)
ac_cov[, sr_adult_resid := resid(sr_fit)]

# AC 22 (Sheohar) is the only AC in its district: its covariates are the Census district totals
sh <- shrug("shrug-pca11-csv/pc11_pca_clean_pc11dist.csv")[pc11_state_id == 10 & pc11_district_id == 205]
sh_td <- shrug("shrug-td11-csv/pc11_td_clean_pc11dist.csv")[pc11_state_id == 10 & pc11_district_id == 205]
sh01 <- shrug("shrug-pca01-csv/pc01_pca_clean_pc01dist.csv")[pc01_state_id == 10 & pc01_district_id == 3]
sh_l <- lights(shrug("shrug-dmsp-csv/dmsp_pc11dist.csv")[pc11_state_id == 10 & pc11_district_id == 205], "pc11_district_id")
check(sh$pc11_pca_tot_p == 656246 && sh01$pc01_pca_tot_p == 515961 && nrow(sh_td) == 1, "Sheohar district totals not found as expected")
sh_row <- cbind(ac_no = 22L, covars(sh, sh_td$pc11_td_tot_p, sh01$pc01_pca_tot_p, sh_l$`2003`, sh_l$`2013`))
sh_row[, sr_adult_resid := sr_adult - predict(sr_fit, newdata = sh_row)]

ac_names <- shrug("shrug-con-keys-csv/ac08_name_key.csv", select = c("ac08_id", "ac08_name"))[startsWith(ac08_id, "2008-10-")]
ac_names <- unique(ac_names[, .(ac_no = as.integer(substr(ac08_id, 9, 11)), ac_name = ac08_name)], by = "ac_no")
ac <- merge(merge(ac_district[, .(ac_no, district)], ac_names, by = "ac_no", all.x = TRUE),
            dex[, .(district, division, cmm_male, outmig, muslim_share, youth_share_1019)], by = "district")
ac <- merge(ac, rbind(ac_cov, sh_row), by = "ac_no", all.x = TRUE)
ac[, shrug_missing := as.integer(ac_no %in% ACS_NO_SHRUG)]
ac[, covariate_source := fifelse(shrug_missing == 0, "shrug_ac", fifelse(ac_no == 22L, "district_census", "none"))]
setorder(ac, ac_no)
check(ac[covariate_source == "none", .N] == 8 && all(ac[, round(range(outmig), 1)] == c(13.1, 33.7)), "AC table changed")
fwrite(ac, file.path(CLEAN, "ac_covariates.csv"))

# ---- 3. Panel -----------------------------------------------------------------------------------
# The 8 ACs without covariates enter only the all-243 robustness sample: urban share hand-coded
# (city seats 1, rural seats 0), SC share and literacy = mean of the other ACs in the district.
URBAN_HANDCODE <- c(`182` = 1, `183` = 1, `184` = 1, `83` = 1, `94` = 1, `156` = 1, `91` = 0, `143` = 0)
ac[, urban_share_imp := fifelse(covariate_source == "none", URBAN_HANDCODE[as.character(ac_no)], urban_share)]
for (v in c("sc_share", "lit_rate")) ac[, (paste0(v, "_imp")) := fifelse(covariate_source == "none",
  mean(get(v)[covariate_source != "none"]), get(v)), by = district]
ac[, muslim_share_imp := muslim_share]
ac[, urban_share_fp := fifelse(ac_no == 22L, 0, urban_share_imp)]   # the first-pass pipeline coded AC 22 as rural
panel <- merge(eci, ac, by = "ac_no")
for (g in c("tot", "m", "f")) {
  el <- panel[[paste0("el_", g)]]; vo <- panel[[paste0("vo_", g)]]
  panel[, (paste0(c("lel_", "lvo_", "to_", "lto_"), g)) := list(100 * log(el), 100 * log(vo), 100 * vo / el, 100 * log(vo / el))]
}
panel[, in_main := as.integer(covariate_source != "none")]
setorder(panel, ac_no, year)
check(panel[in_main == 1, uniqueN(ac_no) == N_MAIN && uniqueN(district) == N_DIST], "main sample is not 235 ACs in 37 districts")
fwrite(panel, file.path(CLEAN, "panel.csv"))

# ---- 4. ASD deletion lists: booth x sex x age band x reason counts --------------------------------
# 10 sampled booths per AC; weight = booths in the AC per sampled booth (max_part / 10).
rows  <- fread(file.path(RAW, "parsed", "asd_rows.csv"))
pages <- fread(file.path(RAW, "parsed", "asd_pages.csv"))
mp    <- fread(file.path(RAW, "asd", "max_parts.csv"))
rows[, age_band := as.character(cut(age, c(17, 25, 35, 45, 60, 80, Inf), labels = c("18-25", "26-35", "36-45", "46-60", "61-80", "81+")))]
for (v in c("age_band", "sex", "reason")) rows[is.na(get(v)) | get(v) == "", (v) := "NA"]
counts <- merge(rows[, .(n = .N), by = .(ac, part, sex, age_band, reason)], mp, by = "ac")[, weight := max_part / 10][, max_part := NULL]
booths <- merge(pages[, .(pages = .N, n_deleted = sum(grid_rows), n_fragments = sum(n_fragments)), by = .(ac, part)], mp, by = "ac")
booths[, weight := max_part / 10][, max_part := NULL]
setorder(counts, ac, part, sex, age_band, reason); setorder(booths, ac, part)
check(sum(counts$n) == nrow(rows) && sum(booths$n_deleted) == nrow(rows), "ASD counts do not add up to the parsed rows")
fwrite(counts, file.path(CLEAN, "asd_counts.csv"))
fwrite(booths, file.path(CLEAN, "asd_booths.csv"))
cat("01_build_data: done\n")
