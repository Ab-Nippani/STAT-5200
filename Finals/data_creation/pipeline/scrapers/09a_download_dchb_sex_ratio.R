# 09a_download_dchb_sex_ratio.R  (copy of code/current/scrapers/09a_download_dchb_sex_ratio.R; internal use only: OCR and downloads of ECI roll PDFs)
# Author: Abishek Nippani | Last updated: 06 Nov 2026 | Copied: 10 Dec 2026
#
# 09a_download_dchb_sex_ratio.R
# Sex ratio of every Bihar district, census years 1901-2011, from the Census 2011 District Census
# Handbooks (DCHB), Part XII-A, "Table 4: Sex ratio of the state and district, 1901-2011"
# (total, rural, urban; state and district; present district boundaries).
#
# Source: Census of India NADA catalogue, censusindia.gov.in/nada, one Part XII-A entry per district
#   (catalog ids below, found with the catalogue search "Bihar Series 11 Part XII A District Census
#   Handbook" on 14 Oct 2026). Each PDF is ~10 MB; it is downloaded to a temporary folder, the
#   table is read with pdftotext, and the PDF is deleted. Only the table is kept.
#
# Run by hand (not from run_all.R): Rscript code/09a_download_dchb_sex_ratio.R
# Output: data/raw/census/dchb2011_sex_ratio_1901_2011.csv
#   one row per district x census year: state_total, state_rural, state_urban,
#   dist_total, dist_rural, dist_urban, plus the PDF's file name and SHA-256.

source("code/00_config.R")
library(httr2)

OUT <- file.path(DIR_RAW_CENSUS, "dchb2011_sex_ratio_1901_2011.csv")
UNPARSED <- file.path(DIR_RAW_CENSUS, "dchb2011_table4_unparsed")   # Table 4 text the parser could not read
NADA <- "https://censusindia.gov.in/nada/index.php/catalog/"
CATALOG <- c(
  "Araria" = 248, "Arwal" = 250, "Aurangabad" = 252, "Banka" = 254, "Begusarai" = 256,
  "Bhagalpur" = 258, "Bhojpur" = 260, "Buxar" = 262, "Darbhanga" = 264, "Gaya" = 266,
  "Gopalganj" = 268, "Jamui" = 270, "Jehanabad" = 272, "Kaimur (Bhabua)" = 274, "Katihar" = 276,
  "Khagaria" = 278, "Kishanganj" = 280, "Lakhisarai" = 282, "Madhepura" = 284, "Madhubani" = 286,
  "Munger" = 288, "Muzaffarpur" = 290, "Nalanda" = 292, "Nawada" = 294, "Pashchim Champaran" = 296,
  "Patna" = 298, "Purba Champaran" = 300, "Purnia" = 302, "Rohtas" = 304, "Saharsa" = 306,
  "Samastipur" = 308, "Saran" = 310, "Sheikhpura" = 312, "Sheohar" = 314, "Sitamarhi" = 316,
  "Siwan" = 318, "Supaul" = 320, "Vaishali" = 322)
check(length(CATALOG) == 38, "Bihar had 38 districts in 2011")
YEARS <- seq(1901, 2011, by = 10)

get_page <- function(url) {
  resp <- request(url) |>
    req_user_agent("Mozilla/5.0 (academic research; Penn)") |>
    req_retry(max_tries = 4, backoff = function(i) 10 * i) |>
    req_options(timeout = 600) |>
    req_perform()
  resp
}

# The Part XII-A PDF's download link on the catalogue entry's related-materials page
part_a_link <- function(cat_id) {
  html <- resp_body_string(get_page(paste0(NADA, cat_id, "/related-materials")))
  m <- regmatches(html, gregexpr('title="DH_2011_[0-9]+_PART_A_DCHB_[^"]+\\.pdf" href="[^"]+"', html))[[1]]
  check(length(unique(m)) == 1, paste("catalog", cat_id, ": expected one Part A PDF link, found", length(unique(m))))
  list(file = sub('^title="([^"]+)".*$', "\\1", m[1]), url = sub('^.*href="([^"]+)"$', "\\1", m[1]))
}

# Table 4: census year followed by six sex ratios, for 1901-2011. The handbooks lay the table out
# in several ways (a row on one line; the year on its own line above its numbers; numbers with or
# without thousands commas; "-" or 0 for a district with no towns; the table split across a page
# break, with a page number and a repeated header in between). So the parser reads the numbers
# after the heading in order and, for each census year in turn, finds that year and takes the six
# numbers that follow it. Anything between rows (page numbers, column numbers) is skipped.
parse_table4 <- function(txt_lines) {
  start <- grep("Sex ratio of the state and district, 1901", txt_lines, ignore.case = TRUE)
  check(length(start) >= 1, "Table 4 heading not found")
  block <- txt_lines[(start[1] + 1):min(length(txt_lines), start[1] + 80)]
  tokens <- unlist(strsplit(trimws(block), "\\s+"))
  tokens <- tokens[grepl("^([0-9,]+|-)$", tokens)]
  rows <- list(); i <- 1
  for (yr in YEARS) {
    while (i <= length(tokens) && tokens[i] != as.character(yr)) i <- i + 1
    check(i + 6 <= length(tokens), paste("Table 4 row for", yr, "not found"))
    v <- tokens[(i + 1):(i + 6)]
    rows[[length(rows) + 1]] <- c(yr, suppressWarnings(as.integer(ifelse(v == "-", NA, gsub(",", "", v)))))
    i <- i + 7
  }
  tab <- as.data.table(do.call(rbind, rows))
  setnames(tab, c("year", "state_total", "state_rural", "state_urban", "dist_total", "dist_rural", "dist_urban"))
  # A district with no towns in a census year prints 0 (or "-") for its urban sex ratio
  for (v in c("state_urban", "dist_urban")) tab[get(v) == 0L, (v) := NA_integer_]
  check(!anyNA(tab[, .(state_total, state_rural, dist_total, dist_rural)]), "missing total or rural sex ratio in Table 4")
  check(all(tab$dist_total >= 700 & tab$dist_total <= 1400), "a district sex ratio is outside 700-1400")
  check(all(tab$state_total >= 900 & tab$state_total <= 1100), "a state sex ratio is outside 900-1100")
  tab
}

tmp <- tempfile("dchb_"); dir.create(tmp)
done <- if (file.exists(OUT)) fread(OUT) else NULL
out <- list()
for (d in names(CATALOG)) {
  if (!is.null(done) && d %in% done$district) { out[[d]] <- done[district == d]; next }
  link <- part_a_link(CATALOG[[d]])
  pdf <- file.path(tmp, link$file)
  resp <- request(link$url) |> req_user_agent("Mozilla/5.0 (academic research; Penn)") |>
    req_retry(max_tries = 4, backoff = function(i) 10 * i) |> req_options(timeout = 900) |>
    req_perform(path = pdf)
  txt <- system2("pdftotext", c("-layout", shQuote(pdf), "-"), stdout = TRUE)
  tab <- tryCatch(parse_table4(txt), error = function(e) NULL)
  if (is.null(tab)) {
    # Keep the text around the table so the layout can be checked by hand; move on
    dir.create(UNPARSED, showWarnings = FALSE)
    h <- grep("Sex ratio of the state and district", txt, ignore.case = TRUE)
    writeLines(if (length(h)) txt[h[1]:min(length(txt), h[1] + 30)] else "Table 4 heading not found",
               file.path(UNPARSED, paste0(d, ".txt")))
    cat(sprintf("%-20s NOT PARSED (text saved)\n", d))
    unlink(pdf); Sys.sleep(3); next
  }
  tab[, `:=`(district = d, pdf_file = link$file, pdf_sha256 = paste(as.character(unclass(openssl::sha256(file(pdf)))), collapse = ""))]
  out[[d]] <- tab
  unlink(pdf)
  cat(sprintf("%-20s 1901 %5d  1961 %5d  2011 %5d\n", d, tab$dist_total[1], tab$dist_total[7], tab$dist_total[12]))
  fwrite(rbindlist(out, use.names = TRUE), OUT)   # save after every district so a rerun resumes
  Sys.sleep(3)
}
res <- rbindlist(out, use.names = TRUE)
setcolorder(res, c("district", "year"))
fwrite(res, OUT)   # write everything parsed so far before the checks, so a rerun resumes from it

# Every handbook prints the same state series; check that they agree
st <- unique(res[, .(year, state_total, state_rural, state_urban)])
check(nrow(st) == length(YEARS), "the state sex-ratio series differs across handbooks")
check(st[year == 2011, state_total] == 918, "Bihar 2011 sex ratio is not 918")
check(uniqueN(res$district) == 38 && nrow(res) == 38 * length(YEARS), "not 38 districts x 12 census years")
fwrite(res, OUT)
cat("09a_download_dchb_sex_ratio: wrote", OUT, "\n")
