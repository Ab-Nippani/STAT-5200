# asd_functions.R  (copy of code/current/scrapers/asd_functions.R; internal use only: OCR and downloads of ECI roll PDFs)
# Author: Abishek Nippani | Last updated: 06 Nov 2026 | Copied: 10 Dec 2026
#
# asd_functions.R
# Shared constants and functions for reading the Bihar SIR deletion (ASD) lists.
# Sourced by 06a_asd_digit_templates.R and 06_parse_asd.R.
#
# Privacy: only columns 1 (serial), 8 (age), 9 (sex) and 10 (reason) are ever cropped or read.
# EPIC, name, relation and relative-name cells are never read. Page images are written to a
# temporary folder and deleted as soon as each file is done.
#
# Method, per page:
#   1. Extract the embedded page image with `pdfimages` (native 200 dpi, no resampling).
#   2. Gridlines: a pixel row is a horizontal line if its longest dark run covers > 60% of the
#      page width (Devanagari headlines are shorter). A pixel column is a vertical line if it is
#      dark for > 80% of the table height. Adjacent line pixels are merged into one line.
#   3. Bands between consecutive horizontal lines: the header band has a grey fill (median gray
#      < 230); every white band after it is one elector, except continuation fragments.
#      A continuation fragment is a band at the top of a page holding only the wrapped-over text of
#      the previous page's last row: its serial, age, sex and reason cells contain no ink at all.
#      Fragments are counted but are not electors.
#   4. Serial and age: the cell is split into glyphs at ink-free pixel columns, and each glyph is
#      matched to the nearest labelled digit template (06a_asd_digit_templates.R).
#      Sex: Tesseract, letters M/F only. Reason: Tesseract Hindi, then the nearest of the four labels.

suppressPackageStartupMessages({
  library(data.table)
  library(magick)
  library(tesseract)
  library(parallel)
})

source("code/00_config.R")                      # PDF_DIR: the PDFs are on the external SSD
DIR_ASD_PDF   <- file.path(PDF_DIR, "asd/pdf")
DIR_CLEAN     <- "data/clean"
PILOT_LIST    <- file.path(DIR_CLEAN, "asd_pilot_files.txt")
TEMPLATE_FILE <- file.path(DIR_CLEAN, "asd_digit_templates.rds")

# ---- Constants -----------------------------------------------------------
N_COLS        <- 10L      # table columns, so 11 vertical lines
COL_SERIAL    <- 1L
COL_AGE       <- 8L
COL_SEX       <- 9L
COL_REASON    <- 10L
DARK          <- 128L     # gray value below which a pixel counts as ink/line
HEADER_MEDIAN <- 230L     # header band is grey-filled; body bands are white (median 255)
INSET         <- 5L       # pixels trimmed inside each cell border
GLYPH_INK     <- 200L     # a pixel column belongs to a glyph if any pixel is darker than this
CANVAS_W      <- 28L      # each glyph is centred on a white canvas of this size
CANVAS_H      <- 36L

# The four reasons as printed, and the English codes we store.
REASONS <- c(shifted          = "स्थानांतरित",
             dead             = "मृत",
             absent           = "अनुपस्थित",
             already_enrolled = "पहले से पंजीकृत")
REASON_MAX_DIST <- 0.5    # match fails if edit distance / label length exceeds this

# ---- Tesseract engines -----------------------------------------------------
# Page segmentation mode 7 = single text line; 10 = single character.
make_engines <- function() {
  list(
    digits_line = tesseract("eng", options = list(tessedit_char_whitelist = "0123456789",
                                                  tessedit_pageseg_mode = "7")),
    digit_char  = tesseract("eng", options = list(tessedit_char_whitelist = "0123456789",
                                                  tessedit_pageseg_mode = "10")),
    sex         = tesseract("eng", options = list(tessedit_char_whitelist = "MF",
                                                  tessedit_pageseg_mode = "7")),
    hindi       = tesseract("hin", options = list(tessedit_pageseg_mode = "7"))
  )
}

# ---- Gridlines -------------------------------------------------------------
longest_run <- function(v) {
  r <- rle(v)
  if (!any(r$values)) return(0L)
  max(r$lengths[r$values])
}

# Merge runs of adjacent indices (a 2-px line becomes one position, its first pixel).
merge_adjacent <- function(idx) {
  if (length(idx) == 0) return(integer(0))
  idx[c(TRUE, diff(idx) > 2)]
}

# Returns list(h = horizontal line y positions, v = vertical line x positions).
find_grid <- function(gray) {
  dark <- gray < DARK
  w <- ncol(dark)
  cand <- which(rowSums(dark) > 0.4 * w)
  runs <- vapply(cand, function(y) longest_run(dark[y, ]), integer(1))
  h <- merge_adjacent(cand[runs > 0.6 * w])
  if (length(h) < 2) return(list(h = h, v = integer(0)))
  table_rows <- h[1]:h[length(h)]
  v <- merge_adjacent(which(colSums(dark[table_rows, , drop = FALSE]) > 0.8 * length(table_rows)))
  list(h = h, v = v)
}

# Number of ink pixels inside a cell (no OCR).
cell_ink <- function(gray, x0, x1, y0, y1) {
  sum(gray[(y0 + INSET):(y1 - INSET), (x0 + INSET):(x1 - INSET)] < DARK)
}

# Read one page: grid, page status, and the elector bands (fragments removed).
# Returns list(img, gray, v, bands = list of c(y0, y1), info = one-row data.table).
read_page <- function(png) {
  img  <- image_convert(image_read(png), colorspace = "gray")
  gray <- as.integer(image_data(img, "gray"))[, , 1]
  grid <- find_grid(gray)
  v    <- grid$v

  status <- "ok"
  if (length(v) != N_COLS + 1L) status <- sprintf("bad_vlines_%d", length(v))

  n_header <- 0L
  bands <- list()
  if (length(grid$h) >= 2 && length(v) >= 2) {
    xs <- (v[1] + INSET):(v[length(v)] - INSET)
    for (i in seq_len(length(grid$h) - 1L)) {
      y0 <- grid$h[i]; y1 <- grid$h[i + 1L]
      if (y1 - y0 < 2L * INSET + 5L) next
      if (median(gray[(y0 + INSET):(y1 - INSET), xs]) < HEADER_MEDIAN) n_header <- n_header + 1L
      else bands[[length(bands) + 1L]] <- c(y0, y1)
    }
  }
  if (n_header != 1L && status == "ok") status <- sprintf("headers_%d", n_header)

  is_fragment <- logical(length(bands))
  if (status == "ok") {
    for (r in seq_along(bands)) {
      y0 <- bands[[r]][1]; y1 <- bands[[r]][2]
      ink <- sum(vapply(c(COL_SERIAL, COL_AGE, COL_SEX, COL_REASON),
                        function(k) cell_ink(gray, v[k], v[k + 1L], y0, y1), numeric(1)))
      is_fragment[r] <- ink == 0
    }
  }

  info <- data.table(grid_bands   = length(bands),
                     n_fragments  = sum(is_fragment),
                     fragment_pos = paste(which(is_fragment), collapse = ";"),
                     grid_rows    = sum(!is_fragment),
                     n_hlines     = length(grid$h),
                     n_vlines     = length(v),
                     status       = status)
  list(img = img, gray = gray, v = v, bands = bands[!is_fragment], info = info)
}

# Extract a PDF's page images to a temp folder; returns the folder and the sorted PNG paths.
extract_pages <- function(path) {
  tmp <- tempfile(paste0("asd_", sub("\\.pdf$", "", basename(path)), "_"))
  dir.create(tmp)
  status <- system2("pdfimages", c("-png", shQuote(path), shQuote(file.path(tmp, "pg"))))
  if (status != 0) stop("pdfimages failed on ", path)
  list(dir = tmp, pngs = sort(list.files(tmp, pattern = "\\.png$", full.names = TRUE)))
}

# ---- Glyphs ------------------------------------------------------------------
# Split a cell into glyphs at pixel columns with no ink. Each glyph is cropped to its ink box and
# centred on a CANVAS_H x CANVAS_W canvas of ink values (0 = white, 1 = black).
# Returns list(glyphs = list of matrices, too_big = TRUE if a glyph did not fit the canvas).
extract_glyphs <- function(gray, x0, x1, y0, y1) {
  cell <- gray[(y0 + INSET):(y1 - INSET), (x0 + INSET):(x1 - INSET)]
  ink_cols <- which(colSums(cell < GLYPH_INK) > 0)
  if (length(ink_cols) == 0) return(list(glyphs = list(), too_big = FALSE))
  starts <- ink_cols[c(TRUE, diff(ink_cols) > 1)]
  ends   <- ink_cols[c(diff(ink_cols) > 1, TRUE)]

  glyphs <- vector("list", length(starts))
  too_big <- FALSE
  for (i in seq_along(starts)) {
    g <- cell[, starts[i]:ends[i], drop = FALSE]
    ink_rows <- which(rowSums(g < GLYPH_INK) > 0)
    g <- g[min(ink_rows):max(ink_rows), , drop = FALSE]
    if (nrow(g) > CANVAS_H || ncol(g) > CANVAS_W) {
      too_big <- TRUE
      g <- g[seq_len(min(nrow(g), CANVAS_H)), seq_len(min(ncol(g), CANVAS_W)), drop = FALSE]
    }
    canvas <- matrix(0, CANVAS_H, CANVAS_W)
    top  <- (CANVAS_H - nrow(g)) %/% 2L
    left <- (CANVAS_W - ncol(g)) %/% 2L
    canvas[top + seq_len(nrow(g)), left + seq_len(ncol(g))] <- (255 - g) / 255
    glyphs[[i]] <- canvas
  }
  list(glyphs = glyphs, too_big = too_big)
}

# Nearest-template match for each glyph. `bank` is list(X = matrix, one template per row; label).
# Returns list(text, max_dist = worst glyph's distance to its nearest template, margin = smallest gap
# between the nearest template and the nearest template of a different digit).
match_glyphs <- function(glyphs, bank) {
  if (length(glyphs) == 0) return(list(text = "", max_dist = NA_real_, margin = NA_real_))
  digits <- character(length(glyphs))
  dists  <- numeric(length(glyphs))
  margins <- numeric(length(glyphs))
  for (i in seq_along(glyphs)) {
    x <- as.vector(glyphs[[i]])
    d <- sqrt(pmax(bank$sq - 2 * as.vector(bank$X %*% x) + sum(x^2), 0))
    best <- which.min(d)
    digits[i] <- bank$label[best]
    dists[i]  <- d[best]
    margins[i] <- min(d[bank$label != bank$label[best]]) - d[best]
  }
  list(text = paste(digits, collapse = ""), max_dist = max(dists), margin = min(margins))
}

# ---- Tesseract cell OCR ---------------------------------------------------------
ocr_cell <- function(img, x0, x1, y0, y1, engine) {
  geom <- sprintf("%dx%d+%d+%d", (x1 - x0) - 2L * INSET, (y1 - y0) - 2L * INSET, x0 + INSET, y0 + INSET)
  d <- ocr_data(image_crop(img, geom), engine = engine)
  if (nrow(d) == 0) return(list(text = "", conf = NA_real_))
  list(text = paste(d$word, collapse = " "), conf = min(d$confidence))
}

match_reason <- function(raw) {
  # Strip spaces and ASCII punctuation only: [:punct:] would also strip Devanagari vowel signs.
  s <- gsub("[[:space:]!-/:-@\\[-`{-~]", "", raw)
  if (!nzchar(s)) return(list(code = NA_character_, dist = NA_real_))
  labels <- gsub("[[:space:]]", "", REASONS)
  d <- as.vector(adist(s, labels)) / nchar(labels)
  best <- which.min(d)
  code <- if (d[best] <= REASON_MAX_DIST) names(REASONS)[best] else NA_character_
  list(code = code, dist = d[best])
}

# ---- File keys -------------------------------------------------------------------
file_keys <- function(path) {
  stem <- sub("\\.pdf$", "", basename(path))
  list(ac   = as.integer(sub("^AC(\\d+)P\\d+$", "\\1", stem)),
       part = as.integer(sub("^AC\\d+P(\\d+)$", "\\1", stem)))
}
