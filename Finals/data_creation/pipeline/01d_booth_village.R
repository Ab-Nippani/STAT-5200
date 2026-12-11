# 01d_booth_village.R  (copy of code/current/01d_booth_village.R, for reference; internal use only)
# Author: Abishek Nippani | Created: Nov 2026 | Last updated: 23 Nov 2026 | Copied: 10 Dec 2026
# Links rural booths to Census 2011 villages. The draft-roll cover names the booth's main village (मुख्य शहर/गाँव) and its
#
# 01d_booth_village.R
# Links rural booths to Census 2011 villages. The draft-roll cover names the booth's main village (मुख्य शहर/गाँव) and its
# tehsil, in Hindi. The main village is transliterated (ICU Devanagari-Latin), Hindi schwa deletion is applied
# ("salemapura" -> "salempur"), and both it and the Census village names are reduced by the same romanisation squash.
# Each booth is matched to the most similar Census village (Jaro-Winkler) among the villages of its AC; when the cover's
# tehsil matches one of the AC's subdistricts, villages outside that subdistrict are scored 0.05 lower, which settles most
# duplicate village names within an AC.
# Each booth's name (ECI part list) is also matched to the AC's villages (name_shrid2, name_score). A booth is linked
# (column link) in one of three ways: cover >= 0.95; cover 0.90-0.95 confirmed by the booth-name match; or, with no
# cover match, through its ECI village group when the group's linked booths all point to one village.
# Check: in a correctly matched village, the pre-SIR electors of its booths should be about 0.6-0.8 of its 2011 population.
#
# Output: data/clean/booth_village.csv (ac, part, main_hi, main_lat, shrid2, village_name, subdistrict_name, pc11_pop,
#         score, second, n_tied, tehsil_matched, name_shrid2, name_score, link); rural booths with a parsed main village
#         or an ECI village-group link; link is empty for booths that are not linked
source("code/current/00_setup.R")
suppressPackageStartupMessages({library(stringi); library(stringdist)})
shrug <- function(f, ...) fread(file.path(SHRUG_DIR, f), ...)

# ---- Cover fields ------------------------------------------------------------------------------------------------
# a field's value follows its label and an OCR rendering of the colon (: * + ४ ...) to the end of the line
field <- function(x, label) {
  m <- stri_match_first_regex(x, paste0(label, "[^\\n]{0,4}?\\s*[:;*+४।|>]\\s*([^\\n]+)"))[, 2]
  trimws(stri_replace_all_regex(m, "[|\\[\\]\"'(){}]", " "))
}
clean_field <- function(x) {                                 # drop text that ran in from the next label, and digits
  x <- stri_replace_first_regex(x, "(डाकघर|पुलिस|तहसील|जिला|पिन|वार्ड).*$", "")
  trimws(stri_replace_all_regex(x, "[0-9०-९]", ""))
}
cover <- fread(file.path(RAW, "parsed", "draft_cover_text.csv"))
cover[, `:=`(main_hi = clean_field(field(text, "शहर/गा\\S*")), tehsil_hi = clean_field(field(text, "तहसील")))]

# ---- Name normalisation ------------------------------------------------------------------------------------------
translit <- function(x) tolower(stri_trans_general(stri_replace_all_fixed(x, "ँ", ""), "Devanagari-Latin; Latin-ASCII"))
V <- "aeiou"
schwa_word <- function(w) {
  w <- gsub("'", "", w)
  if (nchar(w) > 2) w <- sub(sprintf("([^%s])a$", V), "\\1", w)                     # final inherent a
  r <- stri_reverse(w)                                                               # medial a in VC_CV, right to left
  r <- gsub(sprintf("([%1$s][^%1$s])a([^%1$s][%1$s])", V), "\\1\\2", r)
  stri_reverse(r)
}
schwa <- function(x) vapply(strsplit(ifelse(is.na(x), "", x), " +"), function(ws) paste(vapply(ws, schwa_word, ""), collapse = " "), "")
squash <- function(x) {
  x <- tolower(x)
  x <- gsub("[^a-z ]", " ", x)
  x <- gsub("w", "v", x); x <- gsub("z", "j", x); x <- gsub("q", "k", x); x <- gsub("ph", "f", x)
  x <- gsub("ee", "i", x); x <- gsub("oo", "u", x); x <- gsub("aa", "a", x)
  x <- gsub("sh", "s", x); x <- gsub("([bcdgjkpt])h", "\\1", x)
  x <- gsub("y", "i", x)
  x <- gsub("(.)\\1+", "\\1", x)
  gsub(" +", "", trimws(x))
}

parts <- fread(file.path(RAW, "asd_full", "parts_predraft.csv"))[part_category == "R", .(ac = ac_no, part = part_no)]
b <- merge(parts, cover[, .(ac, part, main_hi, tehsil_hi)], by = c("ac", "part"), all.x = TRUE)
b[, `:=`(main_lat = translit(main_hi), tehsil_sq = squash(schwa(translit(tehsil_hi))))]
b[, main_sq := squash(schwa(main_lat))]
b <- b[!is.na(main_hi) & nchar(main_sq) >= 3]

# ---- Census villages by AC (any fragment of the village in the AC) ------------------------------------------------
key <- shrug("shrug-con-keys-csv/shrid_frag_con08_key.csv", select = c("shrid2", "ac08_id"))[startsWith(ac08_id, "2008-10-")]
key[, ac := as.integer(substr(ac08_id, 9, 11))]
nm  <- shrug("shrug-shrid-keys-csv/shrid_loc_names.csv")[startsWith(shrid2, "11-10-") & village_name != ""]
pop <- shrug("shrug-pc-keys-csv/pc11r_shrid_key.csv", select = c("shrid2", "pc11_pca_tot_p"))
cv <- merge(unique(key[, .(shrid2, ac)]), nm[, .(shrid2, village_name, subdistrict_name)], by = "shrid2")
cv <- rbind(cv, nm[substr(shrid2, 7, 9) == "205", .(shrid2, ac = 22L, village_name, subdistrict_name)])   # Sheohar: no con08 link
cv <- merge(cv, pop, by = "shrid2", all.x = TRUE)
cv[, `:=`(v_sq = squash(village_name), sd_sq = squash(subdistrict_name))]

# ---- Match within AC ---------------------------------------------------------------------------------------------
res <- rbindlist(lapply(sort(unique(b$ac)), function(a) {
  bb <- b[ac == a]; cs <- cv[ac == a]
  if (nrow(bb) == 0 || nrow(cs) == 0) return(NULL)
  sds <- unique(cs$sd_sq)
  ts <- 1 - stringdistmatrix(bb$tehsil_sq, sds, method = "jw", p = 0.1)
  ts[is.na(ts)] <- 0
  sd_match <- ifelse(apply(ts, 1, max) >= 0.9, sds[apply(ts, 1, which.max)], NA_character_)
  sim <- 1 - stringdistmatrix(bb$main_sq, cs$v_sq, method = "jw", p = 0.1)
  sim <- sim - 0.05 * outer(sd_match, cs$sd_sq, function(x, y) !is.na(x) & x != y)
  best <- apply(sim, 1, max)
  wb <- apply(sim, 1, which.max)
  second <- vapply(seq_len(nrow(bb)), function(k) { s <- sim[k, ]; s[cs$v_sq == cs$v_sq[wb[k]]] <- -Inf; max(s) }, 0)
  bb[, .(ac, part, main_hi, main_lat, shrid2 = cs$shrid2[wb], village_name = cs$village_name[wb],
         subdistrict_name = cs$subdistrict_name[wb], pc11_pop = cs$pc11_pca_tot_p[wb], score = best, second,
         n_tied = rowSums(sim >= best - 1e-9), tehsil_matched = !is.na(sd_match))]
}))
cat(sprintf("Rural booths %d; main village parsed %d; matched %d; score >= 0.95: %d (%.1f%% of rural booths)\n",
            nrow(parts), nrow(b), nrow(res), res[score >= 0.95, .N], 100 * res[score >= 0.95, .N] / nrow(parts)))

# ---- Second match: the village named in the booth's own name (polling-station building, romanised) ---------------
# For each booth, the Census village most similar to any word or adjacent pair of words of the booth name, after
# dropping words that name buildings, directions and parts ("prathmik vidyalay ... purvi bhag").
STOP <- squash(c("prathmik","prathamik","pratmik","primary","madhya","madhy","middle","vidyalay","vidyalaya","vidhyalay","vidhalay",
  "vidyalya","vidalay","vidylay","vidhyalaya","vidhalaya","vidhyalya","utkramit","utkarmit","ukramit","rajkiya","rajakiya","rajkiye",
  "rajkiyakrit","sarkari","navsrijit","nawsrijit","navsrajit","nav","srijit","sarjit","surjit","uchch","uchcha","uchchtar","uchya","high",
  "school","schol","kanya","balak","balika","urdu","hindi","anganbari","anganwadi","aanganbari","kendra","bhawan","bhavan","panchayat",
  "panchayt","samudayik","samudaik","samudayk","community","hall","sabha","kamra","room","no","num","number","bhag","bhaag","purvi","purbi",
  "paschimi","pashchimi","paschmi","uttari","dakshini","dakhini","bayan","dayan","baya","daya","left","right","east","west","north","south",
  "part","madhyavarti","tola","tolla","mohalla","ward","sanskrit","makatab","maktab","madarsa","madrasa","building","new","old","purana",
  "naya","middil","mid","sec","secondary","vikas","sahayak","shiksha","sikchha","kendr","krishi","sadan","manch","library","pustakalay",
  "station","gram","village","basic","adarsh","jan","janta","sri","shri","of","the","and","ke","ka","ki","a","b","c","d","ii","i","iii",
  "iv","plus","inter","college","mahavidyalay","pathsala","pathshala","upkendra","swasthya","bhawn","kaksh","katha","kachhari","kachahri",
  "vyapar","mandal","pacs","bal","harijan","mahadalit","dalit","vidhyala","vidyala","nirmit","pustkalay","adhunik"))
words <- function(x) { w <- strsplit(gsub("[^a-z ]", " ", tolower(x)), " +")[[1]]; w <- squash(w); w[nchar(w) >= 2 & !w %in% STOP] }
pn <- fread(file.path(RAW, "asd_full", "parts_predraft.csv"))[part_category == "R", .(ac = ac_no, part = part_no, part_name)]
tok <- pn[, .(tok = {w <- words(part_name); c(w, if (length(w) > 1) paste0(head(w, -1), tail(w, -1)))}), by = .(ac, part)]
tok <- unique(tok[nchar(tok) >= 3])
nm2 <- rbindlist(lapply(sort(unique(tok$ac)), function(a) {
  tk <- tok[ac == a]; cs <- cv[ac == a]
  if (nrow(cs) == 0) return(NULL)
  sim <- 1 - stringdistmatrix(tk$tok, cs$v_sq, method = "jw", p = 0.1)
  tk[, `:=`(s = apply(sim, 1, max), shrid2 = cs$shrid2[apply(sim, 1, which.max)])]
  tk[order(-s), .(name_shrid2 = shrid2[1], name_score = s[1]), by = .(ac, part)]
}))
res <- merge(res, nm2, by = c("ac", "part"), all.x = TRUE)

# ---- Which booths are linked -------------------------------------------------------------------------------------
#   cover >= 0.95                         the cover's main village matches a Census village closely
#   cover 0.90-0.95, name agrees          a weaker cover match confirmed by the booth-name match (>= 0.90) to the same village
#   ECI village group                     no cover match, but the booths sharing its ECI village code are linked, all to one village
res[, link := fcase(score >= 0.95, "cover >= 0.95",
                    score >= 0.90 & !is.na(name_shrid2) & name_shrid2 == shrid2 & name_score >= 0.90, "cover 0.90-0.95, name agrees",
                    default = NA_character_)]
eci <- fread(file.path(RAW, "asd_full", "parts_predraft.csv"))[part_category == "R", .(ac = ac_no, part = part_no, eci_village = main_village)]
all_b <- merge(eci, res, by = c("ac", "part"), all.x = TRUE)
grp <- all_b[!is.na(link), .(n_villages = uniqueN(shrid2), g_shrid2 = shrid2[1]), by = .(ac, eci_village)]
cat("ECI village groups with linked booths:", nrow(grp), "; pointing to more than one Census village:", grp[n_villages > 1, .N], "\n")
add <- merge(all_b[is.na(link), .(ac, part, eci_village)], grp[n_villages == 1], by = c("ac", "eci_village"))
add <- merge(add[, .(ac, part, shrid2 = g_shrid2, link = "ECI village group")],
             cv[, .(shrid2, ac, village_name, subdistrict_name, pc11_pop = pc11_pca_tot_p)], by = c("shrid2", "ac"))
res <- rbind(res[!add, on = .(ac, part)], add, fill = TRUE)
print(res[, .N, by = link][, share_of_rural := round(N / nrow(parts), 3)][])
cat(sprintf("Linked: %d of %d rural booths (%.1f%%)\n", res[!is.na(link), .N], nrow(parts), 100 * res[!is.na(link), .N] / nrow(parts)))

# ---- Check: pre-SIR electors / 2011 population by matched village ------------------------------------------------
bc <- fread(file.path(CLEAN, "booth_counts.csv"))[, .(ac, part, pre_tot)]
check(!anyDuplicated(res[, .(ac, part)]), "a booth is linked twice")
g <- merge(res, bc, by = c("ac", "part"))[pc11_pop > 0]
g[, band := fcase(!is.na(link), paste("linked:", link), score >= 0.90, "not linked, cover 0.90-0.95", default = "not linked, cover < 0.90")]
print(g[, .(el = sum(pre_tot, na.rm = TRUE), pop = pc11_pop[1]), by = .(band, shrid2)][
  , .(villages = .N, median_ratio = round(median(el / pop), 2), share_04_10 = round(mean(el / pop >= 0.4 & el / pop <= 1), 3),
      cor_log = round(cor(log(el), log(pop)), 3)), by = band][order(band)])

setorder(res, ac, part)
fwrite(res, file.path(CLEAN, "booth_village.csv"))
