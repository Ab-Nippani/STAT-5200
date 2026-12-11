# 08_parse_final_roll.R  (copy of code/current/scrapers/08_parse_final_roll.R; internal use only: OCR and downloads of ECI roll PDFs)
# Author: Abishek Nippani | Last updated: 06 Nov 2026 | Copied: 10 Dec 2026
#
# 08_parse_final_roll.R
# Parse the summary page (normally the last page) of each SIR final roll PDF in
# PDF_DIR/eroll (external SSD; see 00_config.R) into booth-level counts by sex.
#
# The summary table ("matdataon ki sankshipt vivarni") has rows
#   I   mother roll (= the 1 Aug 2025 draft roll)
#   II  additions, supplement 1 (Form 6)
#   III deletions, supplement 1 (Form 7)
#   IV  change from corrections to the sex column
#   final = I + II - III + IV
# and columns men / women / third gender / total, plus box B
# (number of modifications). The identity is checked per booth and sex.
#
# Only the summary page is read (see extract_summary_page). Its image is extracted with the poppler tool
# `pdfimages`: pdftools::pdf_render_page() renders these pages blank (and
# can crash), so it is not used. No names or EPIC numbers are read or stored.
#
# Output: data/clean/final_roll_booths.csv (counts only)

library(pdftools)
library(magick)
library(tesseract)

source("code/00_config.R")                      # PDF_DIR: the PDFs are on the external SSD
EROLL_DIR <- file.path(PDF_DIR, "eroll")
OUT_FILE <- "data/clean/final_roll_booths.csv"

# Cell boxes in the 1239 x 1754 page image: x0, x1, y0, y1 (inside the borders)
COLS <- list(m = c(808, 903), f = c(910, 1005), tg = c(1013, 1108), tot = c(1115, 1210))
ROWS <- list(mother = c(297, 350), add = c(358, 414), del = c(422, 478),
             sexfix = c(487, 540), final = c(549, 603))
BOX_B <- c(558, 758, 737, 793)
PART_BOX <- c(1080, 1230, 8, 38)    # "bhag sankhya : : 121", top right
PAGE_W <- 1239
PAGE_H <- 1754

digits_line <- tesseract("eng", options = list(tessedit_char_whitelist = "0123456789",
                                               tessedit_pageseg_mode = "7"))
digits_char <- tesseract("eng", options = list(tessedit_char_whitelist = "0123456789",
                                               tessedit_pageseg_mode = "8"))
part_line <- tesseract("eng", options = list(tessedit_char_whitelist = ":0123456789",
                                             tessedit_pageseg_mode = "7"))

page_image <- function(pdf_file, page_number) {
  prefix <- tempfile("summary")
  status <- system2("pdfimages", c("-j", "-f", page_number, "-l", page_number,
                                   shQuote(pdf_file), shQuote(prefix)))
  if (status != 0) stop("pdfimages failed on ", pdf_file)
  images <- list.files(dirname(prefix), paste0("^", basename(prefix), "-"), full.names = TRUE)
  if (length(images) != 1) {
    unlink(images)
    return(NULL)
  }
  page <- image_read(images)
  unlink(images)
  info <- image_info(page)
  if (info$width != PAGE_W || info$height != PAGE_H) {
    page <- image_resize(page, paste0(PAGE_W, "x", PAGE_H, "!"))
  }
  list(image = page, original_size = paste0(info$width, "x", info$height))
}

is_summary_page <- function(page) {
  # The summary table has full-width horizontal borders above row I (y ~ 292)
  # and below the final row (y ~ 607); other pages score <= 0.2 on both.
  pixels <- as.integer(image_data(image_convert(page, colorspace = "gray"), channels = "gray"))[, , 1]
  line_ink <- function(y) max(sapply((y - 6):(y + 6), function(r) mean(pixels[r, 30:1200] < 128)))
  line_ink(292) > 0.9 && line_ink(607) > 0.9
}

# The summary is normally the last page, but when a booth's list of sections
# overflows, the overflow follows it. Search the last five pages, from the end,
# testing only the table-border signature (no other page content is read).
extract_summary_page <- function(pdf_file) {
  # OneDrive may have evicted the file to the cloud (a "dataless" placeholder),
  # which pdf_info() and pdfimages cannot read. Reading it in full brings it back.
  invisible(readBin(pdf_file, "raw", file.size(pdf_file)))
  n_pages <- pdf_info(pdf_file)$pages
  for (page_number in n_pages:max(1, n_pages - 4)) {
    candidate <- page_image(pdf_file, page_number)
    if (!is.null(candidate) && is_summary_page(candidate$image)) {
      return(list(image = candidate$image, n_pages = n_pages, summary_page = page_number,
                  original_size = candidate$original_size))
    }
  }
  stop("No summary page found in the last five pages of ", pdf_file)
}

crop_cell <- function(page, x0, x1, y0, y1) {
  cell <- image_crop(page, sprintf("%dx%d+%d+%d", x1 - x0, y1 - y0, x0, y0))
  cell <- image_convert(cell, colorspace = "gray")
  if (all(as.integer(image_data(cell, channels = "gray")) >= 128)) return(NULL)   # blank cell
  cell <- image_trim(cell, fuzz = 30)
  cell <- image_resize(cell, "x80")
  image_border(cell, "white", "30x30")
}

# ---------------------------------------------------------------------------
# Digit reading by template matching
# ---------------------------------------------------------------------------
# The table is computer-typeset in one font, so each cell is split into
# glyphs (runs of ink columns) and each glyph is matched to the nearest digit
# template. Templates are learned from the five pilot booths, whose counts
# were transcribed by hand (data/raw/eroll_pilot/pilot_summary_transcribed.csv).
# A minus sign is a glyph much flatter than the digits.

GLYPH_W <- 12
GLYPH_H <- 18

cell_ink <- function(page, x0, x1, y0, y1) {
  cell <- image_crop(page, sprintf("%dx%d+%d+%d", x1 - x0, y1 - y0, x0, y0))
  cell <- image_convert(cell, colorspace = "gray")
  pixels <- as.integer(image_data(cell, channels = "gray"))[, , 1]   # rows x columns
  pixels < 128
}

split_glyphs <- function(ink) {
  ink_cols <- which(colSums(ink) > 0)
  if (length(ink_cols) == 0) return(list())
  all_rows <- which(rowSums(ink) > 0)
  full_height <- max(all_rows) - min(all_rows) + 1
  run_starts <- c(ink_cols[1], ink_cols[which(diff(ink_cols) > 1) + 1])
  run_ends <- c(ink_cols[which(diff(ink_cols) > 1)], ink_cols[length(ink_cols)])
  # Touching digits (e.g. "45") form one wide run. Digits are ~8-11 px wide
  # ("1" ~5), so a run wider than 15 px is cut into round(width / 10) pieces
  # at the lowest-ink column near each equal-spacing point.
  col_ink <- colSums(ink)
  starts <- integer(0)
  ends <- integer(0)
  for (k in seq_along(run_starts)) {
    width <- run_ends[k] - run_starts[k] + 1
    if (width <= 15) {
      starts <- c(starts, run_starts[k])
      ends <- c(ends, run_ends[k])
      next
    }
    n_pieces <- max(2, round(width / 10))
    cuts <- integer(0)
    for (j in 1:(n_pieces - 1)) {
      target <- run_starts[k] + round(j * width / n_pieces)
      window <- max(run_starts[k] + 1, target - 3):min(run_ends[k] - 1, target + 3)
      cuts <- c(cuts, window[which.min(col_ink[window])])
    }
    starts <- c(starts, run_starts[k], cuts + 1)
    ends <- c(ends, cuts, run_ends[k])
  }
  run_starts <- starts
  run_ends <- ends
  glyphs <- list()
  for (k in seq_along(run_starts)) {
    cols <- run_starts[k]:run_ends[k]
    rows <- which(rowSums(ink[, cols, drop = FALSE]) > 0)
    rows <- min(rows):max(rows)
    glyphs[[k]] <- list(bitmap = ink[rows, cols, drop = FALSE],
                        is_minus = length(rows) < 0.3 * full_height,
                        width = length(cols), height = length(rows))
  }
  glyphs
}

normalise_glyph <- function(bitmap) {
  # nearest-neighbour resample to GLYPH_H x GLYPH_W, plus the aspect ratio
  r <- pmax(1, ceiling(seq_len(GLYPH_H) * nrow(bitmap) / GLYPH_H))
  c <- pmax(1, ceiling(seq_len(GLYPH_W) * ncol(bitmap) / GLYPH_W))
  c(as.numeric(bitmap[r, c]), 4 * ncol(bitmap) / nrow(bitmap))
}

CELL_NAMES <- c(paste0("mother_", c("m", "f", "tg", "tot")), paste0("add_", c("m", "f", "tg", "tot")),
                paste0("del_", c("m", "f", "tg", "tot")), paste0("sexfix_", c("m", "f", "tg", "tot")),
                paste0("final_", c("m", "f", "tg", "tot")))

cell_box <- function(cell_name) {
  r <- sub("_.*", "", cell_name)
  c <- sub(".*_", "", cell_name)
  c(COLS[[c]], ROWS[[r]])
}

pilot_truth <- function() {
  truth <- read.csv("data/raw/eroll_pilot/pilot_summary_transcribed.csv")
  # third-gender cells are not in the transcription; the pilot booths have 0 there
  truth$mother_tg <- 0; truth$add_tg <- 0; truth$del_tg <- 0; truth$sexfix_tg <- 0
  truth$final_tg <- 0
  truth$sexfix_tot <- truth$sexfix_m + truth$sexfix_f
  # the scraped copies of the pilot booths; their summary pages are identical to the
  # hand-downloaded pilot files (data/raw/eroll_pilot/README.md)
  truth$pdf_file <- file.path(EROLL_DIR, sprintf("AC%03dP%03d_final.pdf", truth$ac, truth$part))
  truth
}

# Learn one mean template per digit from booths with known cell values
# (truth: a data frame with pdf_file and the CELL_NAMES columns). Cells whose
# glyph count does not match the known number of digits are skipped.
build_templates <- function(truth) {
  examples <- list()
  labels <- character(0)
  skipped <- 0
  for (i in seq_len(nrow(truth))) {
    page <- extract_summary_page(truth$pdf_file[i])$image
    for (cell_name in CELL_NAMES) {
      box <- cell_box(cell_name)
      glyphs <- split_glyphs(cell_ink(page, box[1], box[2], box[3], box[4]))
      digits <- strsplit(as.character(abs(truth[[cell_name]][i])), "")[[1]]
      digit_glyphs <- Filter(function(g) !g$is_minus, glyphs)
      if (length(digit_glyphs) != length(digits)) {
        skipped <- skipped + 1
        next
      }
      for (k in seq_along(digits)) {
        examples[[length(examples) + 1]] <- normalise_glyph(digit_glyphs[[k]]$bitmap)
        labels <- c(labels, digits[k])
      }
    }
  }
  features <- do.call(rbind, examples)
  missing_digits <- setdiff(as.character(0:9), labels)
  if (length(missing_digits) > 0) stop("No example of digit(s) ", paste(missing_digits, collapse = ", "))
  cat("Templates from", nrow(truth), "booths:", length(labels), "glyphs; cells skipped:", skipped,
      "; examples per digit:", paste(table(labels), collapse = " "), "\n")
  t(sapply(as.character(0:9), function(d) colMeans(features[labels == d, , drop = FALSE])))
}

read_number <- function(page, x0, x1, y0, y1, templates) {
  # returns the value and the distance of the worst-matched glyph
  glyphs <- split_glyphs(cell_ink(page, x0, x1, y0, y1))
  if (length(glyphs) == 0) return(c(value = NA, worst_distance = NA))
  sign <- 1
  if (glyphs[[1]]$is_minus) {
    sign <- -1
    glyphs <- glyphs[-1]
  }
  if (length(glyphs) == 0 || any(sapply(glyphs, function(g) g$is_minus))) {
    return(c(value = NA, worst_distance = NA))
  }
  digits <- character(0)
  worst <- 0
  for (g in glyphs) {
    f <- normalise_glyph(g$bitmap)
    distances <- rowSums((templates - matrix(f, nrow(templates), length(f), byrow = TRUE))^2)
    digits <- c(digits, rownames(templates)[which.min(distances)])
    worst <- max(worst, min(distances))
  }
  c(value = sign * as.integer(paste(digits, collapse = "")), worst_distance = worst)
}

ocr_number <- function(page, x0, x1, y0, y1) {
  # Tesseract reading, used only as a cross-check of the templates
  cell <- crop_cell(page, x0, x1, y0, y1)
  if (is.null(cell)) return(NA_integer_)
  for (engine in list(digits_line, digits_char)) {
    text <- gsub("[^0-9]", "", ocr(cell, engine = engine))
    if (grepl("^[0-9]+$", text)) return(as.integer(text))
  }
  NA_integer_
}

ocr_part <- function(page) {
  # digits after the last colon; returned as text because Tesseract sometimes
  # reads the colon before the number as a digit (checked with endsWith below)
  cell <- crop_cell(page, PART_BOX[1], PART_BOX[2], PART_BOX[3], PART_BOX[4])
  if (is.null(cell)) return(NA_character_)
  text <- gsub("[^:0-9]", "", ocr(cell, engine = part_line))
  sub(".*:", "", text)
}

parse_summary <- function(pdf_file, templates, cross_check = TRUE) {
  page_data <- extract_summary_page(pdf_file)
  page <- page_data$image
  out <- list(n_pages = page_data$n_pages, summary_page = page_data$summary_page,
              image_size = page_data$original_size)
  worst <- 0
  tesseract_disagree <- 0
  for (cell_name in CELL_NAMES) {
    box <- cell_box(cell_name)
    reading <- read_number(page, box[1], box[2], box[3], box[4], templates)
    out[[cell_name]] <- as.integer(reading["value"])
    worst <- max(worst, reading["worst_distance"], na.rm = TRUE)
    if (cross_check) {
      tess <- ocr_number(page, box[1], box[2], box[3], box[4])
      if (is.na(tess) || is.na(reading["value"]) || tess != abs(reading["value"])) {
        tesseract_disagree <- tesseract_disagree + 1
      }
    }
  }
  reading <- read_number(page, BOX_B[1], BOX_B[2], BOX_B[3], BOX_B[4], templates)
  out$n_modifications <- as.integer(reading["value"])
  out$part_on_page <- ocr_part(page)
  out$worst_glyph_distance <- round(as.numeric(worst), 2)
  out$tesseract_disagreements <- if (cross_check) tesseract_disagree else NA
  as.data.frame(out)
}

files <- list.files(EROLL_DIR, "^AC[0-9]{3}P[0-9]{3}_final\\.pdf$", full.names = TRUE)
cat("Final-roll PDFs:", length(files), "\n")
if (length(files) != 2430) stop("Expected 2,430 final-roll PDFs in ", EROLL_DIR, "; is the external SSD connected?")

parse_all <- function(templates, cross_check) {
  results <- list()
  for (f in files) {
    row <- parse_summary(f, templates, cross_check)
    row$ac <- as.integer(substr(basename(f), 3, 5))
    row$part <- as.integer(substr(basename(f), 7, 9))
    row$pdf_file <- f
    results[[length(results) + 1]] <- row
  }
  booths <- do.call(rbind, results)

  # Checks: the accounting identity per sex column, the row sums, and the part number
  id_ok <- rep(TRUE, nrow(booths))
  for (c in names(COLS)) {
    identity <- booths[[paste0("mother_", c)]] + booths[[paste0("add_", c)]] -
      booths[[paste0("del_", c)]] + booths[[paste0("sexfix_", c)]] == booths[[paste0("final_", c)]]
    id_ok <- id_ok & !is.na(identity) & identity
  }
  sum_ok <- rep(TRUE, nrow(booths))
  for (r in names(ROWS)) {
    row_sum <- booths[[paste0(r, "_m")]] + booths[[paste0(r, "_f")]] + booths[[paste0(r, "_tg")]] ==
      booths[[paste0(r, "_tot")]]
    sum_ok <- sum_ok & !is.na(row_sum) & row_sum
  }
  booths$identity_ok <- id_ok
  booths$rowsum_ok <- sum_ok
  booths$part_ok <- !is.na(booths$part_on_page) & endsWith(booths$part_on_page, as.character(booths$part))
  booths$all_ok <- booths$identity_ok & booths$rowsum_ok & booths$part_ok
  booths
}

# Pass 1: templates from the five hand-transcribed pilot booths.
# Pass 2: templates from the pilot plus every booth that passes all checks in
# pass 1. The checks (five sex-column identities and five row sums) make a
# misread digit in a passing booth very unlikely, so these are verified labels.
pilot <- pilot_truth()
templates <- build_templates(pilot)
pass1 <- parse_all(templates, cross_check = FALSE)
cat("Pass 1: all checks hold for", sum(pass1$all_ok), "of", nrow(pass1), "booths\n")
verified <- rbind(pilot[, c("pdf_file", CELL_NAMES)],
                  pass1[pass1$all_ok, c("pdf_file", CELL_NAMES)])
templates <- build_templates(verified)
booths <- parse_all(templates, cross_check = TRUE)
booths$pdf_file <- NULL

first_cols <- c("ac", "part")
booths <- booths[, c(first_cols, setdiff(names(booths), first_cols))]
booths <- booths[order(booths$ac, booths$part), ]

cat("Booths parsed:", nrow(booths), "\n")
cat("Identity holds:", sum(booths$identity_ok), " row sums hold:", sum(booths$rowsum_ok),
    " part number matches:", sum(booths$part_ok), " all checks:", sum(booths$all_ok), "\n")
if (any(!booths$all_ok)) {
  cat("Booths failing a check (fix by hand in a separate corrections file):\n")
  print(booths[!booths$all_ok, c("ac", "part", "identity_ok", "rowsum_ok", "part_ok")])
}

write.csv(booths, OUT_FILE, row.names = FALSE)
cat("Wrote", OUT_FILE, "\n")
