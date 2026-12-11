# 01c_booth_counts.R  (copy of code/current/01c_booth_counts.R, for reference; internal use only)
# Author: Abishek Nippani | Created: Nov 2026 | Last updated: 13 Nov 2026 | Copied: 10 Dec 2026
# Booth-level electors before the SIR: pre-SIR electors = draft roll (Aug 1 2025) + ASD deletions. The draft roll is the
#
# 01c_booth_counts.R
# Booth-level electors before the SIR: pre-SIR electors = draft roll (Aug 1 2025) + ASD deletions. The draft roll is the
# pre-SIR roll less the electors on the ASD list (absent, shifted, dead, duplicate), so the two add up to the roll the SIR
# started from (assuming no additions between June 24 and Aug 1, when the SIR froze the roll).
#   Draft counts: cover page of every draft-roll PDF (scrapers/draft/, -> data/raw/parsed/draft_booths.csv).
#   Deletions:    full ASD census (scrapers/asd_full/, -> data/raw/parsed/asd_full_counts.csv).
# Checks: draft counts against the "mother roll" counts printed on the SIR final rolls of the October sample; state totals.
#
# Output: data/clean/booth_counts.csv, one row per booth (part):
#   ac, part, district_cd, rural (pre-draft part category R), eci_village (ECI village code, not Census), draft_*, del_*,
#   del_{dead, shifted, absent, duplicate}, pre_* (* = m, f, tg, tot), del_share = del_tot / pre_tot
source("code/current/00_setup.R")

draft  <- fread(file.path(RAW, "parsed", "draft_booths.csv"))
counts <- fread(file.path(RAW, "parsed", "asd_full_counts.csv"))
parts  <- fread(file.path(RAW, "asd_full", "parts_predraft.csv"))
final  <- fread(file.path(RAW, "parsed", "final_roll_booths.csv"))
check(nrow(parts) == 90712 && nrow(draft) == 90704, "unexpected number of booths")
check(counts[, sum(n)] == 6564075, "full ASD census does not total 6,564,075 deletions")

# ---- Deletions by booth: sex and reason ------------------------------------------------------------------------
del_sex <- dcast(counts[, .(n = sum(n)), by = .(ac, part, sex)], ac + part ~ sex, value.var = "n", fill = 0)
setnames(del_sex, c("M", "F", "T"), c("del_m", "del_f", "del_tg"))
del_rsn <- dcast(counts[, .(n = sum(n)), by = .(ac, part, reason)], ac + part ~ paste0("del_", reason), value.var = "n", fill = 0)

b <- parts[, .(ac = ac_no, part = part_no, district_cd, rural = part_category == "R", eci_village = main_village)]
b <- merge(b, draft[, .(ac, part, draft_m = m, draft_f = f, draft_tg = tg, draft_tot = total, draft_source = source)],
           by = c("ac", "part"), all.x = TRUE)
b <- merge(b, del_sex, by = c("ac", "part"), all.x = TRUE)
b <- merge(b, del_rsn, by = c("ac", "part"), all.x = TRUE)
del_cols <- c("del_m", "del_f", "del_tg", "del_dead", "del_shifted", "del_absent", "del_duplicate")
for (v in del_cols) set(b, which(is.na(b[[v]])), v, 0L)          # 111 booths have no deletions
b[, del_tot := del_m + del_f + del_tg]
check(b[, sum(del_tot)] == 6564075 && b[, all(del_tot == del_dead + del_shifted + del_absent + del_duplicate)],
      "deletions by sex and by reason do not add up")

b[, `:=`(pre_m = draft_m + del_m, pre_f = draft_f + del_f, pre_tg = draft_tg + del_tg, pre_tot = draft_tot + del_tot)]
b[, del_share := del_tot / pre_tot]

# ---- Check 1: draft counts against the mother roll on the October sample's final rolls -----------------------------
# The SIR final roll prints the counts of the roll it revised (the "mother roll", i.e. the draft) on its summary page.
v <- merge(b[, .(ac, part, draft_m, draft_f, draft_tot)], final[all_ok == TRUE, .(ac, part, mother_m, mother_f, mother_tot)],
           by = c("ac", "part"))
v[, same := draft_m == mother_m & draft_f == mother_f & draft_tot == mother_tot]
check(v[, .N] == 2430, "October-sample booths missing from the comparison")
cat(sprintf("Draft cover vs mother roll on the final rolls: %d of %d booths identical (%.2f%%)\n",
            v[same == TRUE, .N], v[!is.na(same), .N], 100 * v[, mean(same, na.rm = TRUE)]))
if (v[same == FALSE, .N] > 0) print(v[same == FALSE])

# ---- Check 2: state totals ----------------------------------------------------------------------------------------
cat(sprintf("State: draft %s, deletions %s, pre-SIR %s; rural booths %d of %d\n", format(b[, sum(draft_tot, na.rm = TRUE)], big.mark = ","),
            format(b[, sum(del_tot)], big.mark = ","), format(b[, sum(pre_tot, na.rm = TRUE)], big.mark = ","), b[rural == TRUE, .N], nrow(b)))
cat("Booths without a draft count:", b[is.na(draft_tot), .N], "(AC 208 parts 126-133 not in the ECI zip; AC 181 part 173 unread)\n")
print(b[!is.na(del_share), .(mean = mean(del_share), p01 = quantile(del_share, .01), p50 = median(del_share),
                             p99 = quantile(del_share, .99), max = max(del_share)), by = rural])

setorder(b, ac, part)
fwrite(b, file.path(CLEAN, "booth_counts.csv"))
