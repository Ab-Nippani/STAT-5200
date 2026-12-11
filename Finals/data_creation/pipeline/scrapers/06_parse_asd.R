# 06_parse_asd.R  (copy of code/current/scrapers/06_parse_asd.R; internal use only: OCR and downloads of ECI roll PDFs)
# Author: Abishek Nippani | Last updated: 06 Nov 2026 | Copied: 10 Dec 2026
#
# 06_parse_asd.R
# Read the Bihar SIR deletion (ASD) lists into one row per deleted elector.
# Method and privacy rules: see code/asd_functions.R. Run 06a_asd_digit_templates.R first.
#
# Input : data/raw/asd/pdf/AC###P###.pdf (images, no text layer; see data/raw/asd/README.md)
#         data/clean/asd_digit_templates.rds
# Output: data/clean/asd_rows[_pilot].csv     ac, part, page, row, age, sex, reason
#         data/clean/asd_rows_qa[_pilot].csv  same keys + serial, match distances, raw text, flags
#         data/clean/asd_pages[_pilot].csv    one row per page: grid bands, fragments, status
#
# `row` = position of the elector row on its page (1, 2, ...), counted from the grid.
# Values that fail a check are stored as NA, and the row is kept.

source("code/asd_functions.R")

# ---- Run mode ------------------------------------------------------------
# Pilot: the 10 files in data/clean/asd_pilot_files.txt (spread across ACs and page counts).
# Set ASD_PILOT <- FALSE to run all 2,430 files (only after the pilot is approved).
ASD_PILOT <- FALSE
N_CORES   <- 8L

banks <- readRDS(TEMPLATE_FILE)

# ---- One file ------------------------------------------------------------------
parse_file <- function(path, engines) {
  keys <- file_keys(path)
  pg <- extract_pages(path)
  on.exit(unlink(pg$dir, recursive = TRUE), add = TRUE)

  rows  <- vector("list", length(pg$pngs))
  pages <- vector("list", length(pg$pngs))
  for (p in seq_along(pg$pngs)) {
    page <- read_page(pg$pngs[p])
    pages[[p]] <- cbind(data.table(ac = keys$ac, part = keys$part, page = p), page$info)
    if (page$info$status != "ok" || length(page$bands) == 0) next

    v <- page$v
    out <- vector("list", length(page$bands))
    for (r in seq_along(page$bands)) {
      y0 <- page$bands[[r]][1]; y1 <- page$bands[[r]][2]
      sg <- extract_glyphs(page$gray, v[COL_SERIAL], v[COL_SERIAL + 1L], y0, y1)
      ag <- extract_glyphs(page$gray, v[COL_AGE],    v[COL_AGE + 1L],    y0, y1)
      s  <- match_glyphs(sg$glyphs, banks$serial)
      a  <- match_glyphs(ag$glyphs, banks$age)
      x  <- ocr_cell(page$img, v[COL_SEX],    v[COL_SEX + 1L],    y0, y1, engines$sex)
      rs <- ocr_cell(page$img, v[COL_REASON], v[COL_REASON + 1L], y0, y1, engines$hindi)
      m  <- match_reason(rs$text)
      out[[r]] <- data.table(ac = keys$ac, part = keys$part, page = p, row = r,
                             serial_raw = s$text, serial_dist = s$max_dist, serial_too_big = sg$too_big,
                             age_raw = a$text,    age_dist = a$max_dist,    age_too_big = ag$too_big,
                             sex_raw = x$text,    sex_conf = x$conf,
                             reason_raw = rs$text, reason_conf = rs$conf,
                             reason = m$code,      reason_dist = m$dist)
    }
    rows[[p]] <- rbindlist(out)
  }
  list(rows = rbindlist(rows), pages = rbindlist(pages))
}

# ---- Validation flags ------------------------------------------------------------
add_flags <- function(qa) {
  # A digit cell is unreadable if a glyph is far from every template or did not fit the canvas.
  qa[, serial_unmatched := is.na(serial_dist) | serial_dist > banks$serial$flag_dist | serial_too_big]
  qa[, age_unmatched    := is.na(age_dist)    | age_dist    > banks$age$flag_dist    | age_too_big]

  # The serial is used only to check the grid, so it keeps the template reading even when a glyph
  # is far from the templates: in the full run, 14 files drew serial digits slightly differently
  # (distance 1-2 vs a cutoff of 0.82) yet every reading still equalled the expected serial.
  # serial_unmatched is kept as a diagnostic.
  qa[, serial := suppressWarnings(as.integer(serial_raw))]
  qa[, age    := fifelse(age_unmatched,    NA_integer_, suppressWarnings(as.integer(age_raw)))]
  qa[!is.na(age) & (age < 18L | age > 120L), age := NA_integer_]
  qa[, sex    := fifelse(sex_raw %in% c("M", "F"), sex_raw, NA_character_)]

  qa[, flag_age    := is.na(age)]
  qa[, flag_sex    := is.na(sex)]
  qa[, flag_reason := is.na(reason)]
  # Serial should equal 1..N in reading order within each file. A mismatch means a row was
  # dropped, split or merged by the grid step.
  setorder(qa, ac, part, page, row)
  qa[, expected_serial := seq_len(.N), by = .(ac, part)]
  qa[, flag_serial := is.na(serial) | serial != expected_serial]
  qa[]
}

# ---- Run -------------------------------------------------------------------------
if (ASD_PILOT) {
  files <- file.path(DIR_ASD_PDF, readLines(PILOT_LIST))
} else {
  files <- sort(list.files(DIR_ASD_PDF, pattern = "^AC\\d{3}P\\d{3}\\.pdf$", full.names = TRUE))
}
suffix <- if (ASD_PILOT) "_pilot" else ""
cat("Parsing", length(files), "files on", N_CORES, "cores\n")

t0 <- Sys.time()
res <- mclapply(files, function(f) {
  engines <- make_engines()
  tryCatch(parse_file(f, engines),
           error = function(e) list(rows = NULL,
                                    pages = data.table(ac = file_keys(f)$ac, part = file_keys(f)$part,
                                                       page = NA_integer_,
                                                       status = paste("error:", conditionMessage(e)))))
}, mc.cores = N_CORES, mc.preschedule = FALSE)
cat("Elapsed:", format(Sys.time() - t0), "\n")

qa    <- add_flags(rbindlist(lapply(res, `[[`, "rows")))
pages <- rbindlist(lapply(res, `[[`, "pages"), fill = TRUE)

rows_out <- qa[, .(ac, part, page, row, age, sex, reason)]
fwrite(rows_out, file.path(DIR_CLEAN, paste0("asd_rows", suffix, ".csv")))
fwrite(qa,       file.path(DIR_CLEAN, paste0("asd_rows_qa", suffix, ".csv")))
fwrite(pages,    file.path(DIR_CLEAN, paste0("asd_pages", suffix, ".csv")))
cat("Rows parsed:", nrow(qa), "| grid rows:", sum(pages$grid_rows, na.rm = TRUE),
    "| continuation fragments:", sum(pages$n_fragments, na.rm = TRUE),
    "| pages not ok:", sum(pages$status != "ok"), "\n")
