# 02_tables.R
# Author: Abishek Nippani | Created: 10 Dec 2026 | Last updated: 11 Dec 2026
# Turns the estimates in output/estimates/ into the LaTeX tables the paper inputs (output/tables/*.tex).
# Each table is a booktabs tabular; captions and notes are written in the paper.

source("code/00_setup.R")
est <- function(f) fread(file.path(EST, f))
f2 <- function(x) formatC(x, format = "f", digits = 2)
f3 <- function(x) formatC(x, format = "f", digits = 3)
star <- function(p) fifelse(p < .01, "***", fifelse(p < .05, "**", fifelse(p < .10, "*", "")))
write_tab <- function(rows, header, align, file) {
  writeLines(c(paste0("\\begin{tabular}{", align, "}"), "\\toprule", header, "\\midrule",
               rows, "\\bottomrule", "\\end{tabular}"), file.path(TAB, file))
}
LAB <- c(lel_tot = "Log electors, all", lel_m = "Log electors, men", lel_f = "Log electors, women",
         lvo_tot = "Log votes, all", lvo_m = "Log votes, men", lvo_f = "Log votes, women", to_tot = "Turnout (pp)")

# Table 1 and 2: event studies (beta_2025 with three p-values; beta_2015 as the pre-period check)
es_rows <- function(d) {
  w <- dcast(d, outcome ~ term, value.var = c("coef", "se_cr3", "p_cr3", "p_wcb"))[match(intersect(names(LAB), d$outcome), outcome)]
  w[, sprintf("%s & %s%s & (%s) & %s & %s & %s (%s) \\\\", LAB[outcome], f2(coef_M_2025), star(p_cr3_M_2025),
              f2(se_cr3_M_2025), f3(p_cr3_M_2025), f3(p_wcb_M_2025), f2(coef_M_2015), f2(se_cr3_M_2015))]
}
H_ES <- "Outcome ($\\times 100$) & $\\hat\\beta_{2025}$ & CR3 SE & CR3 $p$ & Bootstrap $p$ & $\\hat\\beta_{2015}$ (SE) \\\\"
write_tab(es_rows(est("es_cmm.csv")), H_ES, "lrrrrr", "tab_es_cmm.tex")
write_tab(es_rows(est("es_gap_within.csv")), H_ES, "lrrrrr", "tab_es_gap.tex")

# Table 3: stage split
st <- est("stage_split.csv")
st[, stage := rep(c("Total, 2020--25", "Stage 1: 2020 roll $\\to$ June 2025", "Stage 2: SIR deletions",
                    "Stage 3: draft $\\to$ 2025 roll"), 2)]
st_rows <- st[, sprintf("%s & %s%s & (%s) & %s & %s \\\\", stage, f2(coef), star(p_cr3), f2(se_cr3), f3(p_cr3), f2(mean_y))]
write_tab(c("\\multicolumn{5}{l}{\\textit{A. Between districts: CMM, all electors (233 ACs)}} \\\\", st_rows[1:4],
            "\\addlinespace", "\\multicolumn{5}{l}{\\textit{B. Within districts: SECC--Census gap, men (231 ACs)}} \\\\", st_rows[5:8]),
          "Change ($100\\times$ log) & Coef. & CR3 SE & $p$ & Mean \\\\", "lrrrr", "tab_stages.tex")

# Table 4: decomposition
dc <- est("decomposition.csv")[model != "deletion rate on exposure"]
dc[, lab := paste0(fifelse(outcome == "d_el", "Log electors", "Log votes"), ", ", model)]
write_tab(dc[, sprintf("%s & %s%s & (%s) & %s \\\\", lab, f2(coef), star(p_cr3), f2(se_cr3), f3(p_cr3))],
          "2020--25 change ($100\\times$ log) & CMM coef. & CR3 SE & $p$ \\\\", "lrrr", "tab_decomp.tex")

# Table 5: sensitivity and diagnostics
hd <- est("honestdid.csv")
hd_rows <- hd[, sprintf("HonestDiD, %s, $\\bar M = %s$ & [%s, %s] & %s \\\\", fifelse(outcome == "lel_tot", "electors", "votes"),
                        formatC(Mbar, format = "f", digits = 2), f2(lb), f2(ub), fifelse(ub < 0 | lb > 0, "yes", "no"))]
yt <- est("did_had_yatchew.csv")
yt_rows <- yt[, c(sprintf("Yatchew linearity, %s, %s & $T = %s$ & $p = %s$ \\\\", fifelse(outcome == "lel_tot", "electors", "votes"),
                          period, f2(statistic), f3(p)),
                  sprintf("Stute linearity, %s, %s & $S = %s$ & $p = %s$ \\\\", fifelse(outcome == "lel_tot", "electors", "votes"),
                          period, f2(stute_stat), f3(stute_p)))]
write_tab(c(hd_rows, "\\addlinespace", yt_rows), "Test & Result & Excludes 0 \\\\", "lrr", "tab_sensitivity.tex")

# Table A1: villages
vl <- est("village.csv")
vl[, lab := c("Men 18--45 absent or shifted, gap", "All deletions, gap", "Men 18--45 absent or shifted, IV",
              "Men 46+ absent or shifted, SECC share 61+")]
write_tab(vl[, sprintf("%s & %s%s & (%s) & %s & %s & %s \\\\", lab, f3(coef), star(p), f3(se), f3(p), f2(mean_y),
                       format(n, big.mark = ","))],
          "Outcome (\\% of pre-SIR electors), exposure & Coef. & SE & $p$ & Mean & Villages \\\\", "lrrrrr", "tab_village.tex")

# Table D: descriptive statistics by election
pn <- fread(file.path(DATA, "ac_panel.csv"))
ds <- pn[, .(el = mean(el_tot) / 1e3, vo = mean(vo_tot) / 1e3, to = mean(to_tot), tom = mean(to_m), tof = mean(to_f)), by = year][order(year)]
write_tab(c(sprintf("Electors ('000) & %s \\\\", paste(f2(ds$el), collapse = " & ")),
            sprintf("Votes ('000) & %s \\\\", paste(f2(ds$vo), collapse = " & ")),
            sprintf("Turnout, all (\\%%) & %s \\\\", paste(f2(ds$to), collapse = " & ")),
            sprintf("Turnout, men (\\%%) & %s \\\\", paste(f2(ds$tom), collapse = " & ")),
            sprintf("Turnout, women (\\%%) & %s \\\\", paste(f2(ds$tof), collapse = " & "))),
          "Constituency mean & 2015 & 2020 & 2025 \\\\", "lrrr", "tab_desc.tex")
cat("02_tables: done\n")
