# 06a_asd_digit_templates.R  (copy of code/current/scrapers/06a_asd_digit_templates.R; internal use only: OCR and downloads of ECI roll PDFs)
# Author: Abishek Nippani | Last updated: 06 Nov 2026 | Copied: 10 Dec 2026
#
# 06a_asd_digit_templates.R
# Build the digit templates that 06_parse_asd.R uses to read the serial and age columns.
#
# Why: the pages are digitally rendered, so a given digit always looks the same. Tesseract's line
# mode drops thin or repeated digits in the narrow age font (41 -> "4", 55 -> "5"). Matching each
# glyph to the nearest labelled example avoids that.
#
# Labels come from the 10 pilot files only (data/clean/asd_pilot_files.txt):
#   serial font: the serial must equal the row's position in the file (1..N), so labels are exact.
#                A cell is used only if its glyph count equals the number of digits.
#   age font   : a cell is used only if whole-cell Tesseract (line mode) and per-glyph Tesseract
#                (character mode) give the same number, the digit count equals the glyph count, and
#                the age is 18-120.
#
# Check: leave-one-file-out. Templates from 9 files classify the 10th file's labelled glyphs.
# The distance threshold used by 06_parse_asd.R to flag unmatched glyphs is set from this check.
#
# Output: data/clean/asd_digit_templates.rds (digit bitmaps and labels only)

source("code/asd_functions.R")

pilot <- file.path(DIR_ASD_PDF, readLines(PILOT_LIST))
engines <- make_engines()

# OCR one glyph alone with Tesseract character mode.
tess_glyph <- function(canvas) {
  im <- image_read(as.raster(1 - canvas))
  im <- image_border(image_convert(im, colorspace = "gray"), "white", "20x20")
  gsub("\\D", "", ocr(im, engine = engines$digit_char))
}

serial_set <- list()
age_set    <- list()
n_age_cells <- 0L
n_age_used  <- 0L

for (f in pilot) {
  keys <- file_keys(f)
  pg <- extract_pages(f)
  k <- 0L
  for (png in pg$pngs) {
    page <- read_page(png)
    if (page$info$status != "ok") next
    v <- page$v
    for (b in page$bands) {
      k <- k + 1L
      y0 <- b[1]; y1 <- b[2]

      s <- extract_glyphs(page$gray, v[COL_SERIAL], v[COL_SERIAL + 1L], y0, y1)
      truth <- strsplit(as.character(k), "")[[1]]
      if (!s$too_big && length(s$glyphs) == length(truth)) {
        for (i in seq_along(truth))
          serial_set[[length(serial_set) + 1L]] <- list(file = keys$part, label = truth[i], x = as.vector(s$glyphs[[i]]))
      }

      n_age_cells <- n_age_cells + 1L
      a <- extract_glyphs(page$gray, v[COL_AGE], v[COL_AGE + 1L], y0, y1)
      line_txt  <- gsub("\\D", "", ocr_cell(page$img, v[COL_AGE], v[COL_AGE + 1L], y0, y1, engines$digits_line)$text)
      glyph_txt <- paste(vapply(a$glyphs, tess_glyph, character(1)), collapse = "")
      age <- suppressWarnings(as.integer(line_txt))
      if (!a$too_big && nzchar(line_txt) && line_txt == glyph_txt && nchar(line_txt) == length(a$glyphs) &&
          !is.na(age) && age >= 18L && age <= 120L) {
        n_age_used <- n_age_used + 1L
        digits <- strsplit(line_txt, "")[[1]]
        for (i in seq_along(digits))
          age_set[[length(age_set) + 1L]] <- list(file = keys$part, label = digits[i], x = as.vector(a$glyphs[[i]]))
      }
    }
  }
  unlink(pg$dir, recursive = TRUE)
}

make_bank <- function(set) {
  X <- do.call(rbind, lapply(set, `[[`, "x"))
  list(X = X, sq = rowSums(X^2),
       label = vapply(set, `[[`, character(1), "label"),
       file  = vapply(set, `[[`, integer(1), "file"))
}
banks <- list(serial = make_bank(serial_set), age = make_bank(age_set))

cat("Age cells:", n_age_cells, "| used as labels:", n_age_used, "\n")
for (nm in names(banks)) {
  cat("\n", nm, "glyphs per digit:\n"); print(table(banks[[nm]]$label))
}

# ---- Leave-one-file-out check -----------------------------------------------------
lofo <- function(bank) {
  out <- list()
  for (f in unique(bank$file)) {
    tr <- bank$file != f
    train <- list(X = bank$X[tr, , drop = FALSE], sq = bank$sq[tr], label = bank$label[tr])
    for (i in which(!tr)) {
      m <- match_glyphs(list(matrix(bank$X[i, ], CANVAS_H, CANVAS_W)), train)
      out[[length(out) + 1L]] <- data.table(file = f, truth = bank$label[i], pred = m$text,
                                            dist = m$max_dist, margin = m$margin)
    }
  }
  rbindlist(out)
}
checks <- lapply(banks, lofo)
for (nm in names(checks)) {
  ck <- checks[[nm]]
  cat(sprintf("\n%s: leave-one-file-out accuracy %.4f (%d of %d glyphs wrong)\n",
              nm, mean(ck$truth == ck$pred), sum(ck$truth != ck$pred), nrow(ck)))
  cat("  distance to nearest template, correct matches: max", round(max(ck[truth == pred]$dist), 2),
      "| 99th pct", round(quantile(ck[truth == pred]$dist, 0.99), 2), "\n")
  cat("  margin to nearest other digit, correct matches: min", round(min(ck[truth == pred]$margin), 2), "\n")
  if (any(ck$truth != ck$pred)) print(ck[truth != pred])
}

# Flag a glyph as unmatched if it is farther from every template than 1.5x the largest distance
# seen for a correct match in the leave-one-file-out check.
max_dist <- vapply(checks, function(ck) 1.5 * max(ck[truth == pred]$dist), numeric(1))
banks$serial$flag_dist <- max_dist[["serial"]]
banks$age$flag_dist    <- max_dist[["age"]]
saveRDS(banks, TEMPLATE_FILE)
cat("\nSaved", TEMPLATE_FILE, "| flag distances:", paste(names(max_dist), round(max_dist, 2), collapse = ", "), "\n")
