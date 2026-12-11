# 08a_download_final_roll.R  (copy of code/current/scrapers/08a_download_final_roll.R; internal use only: OCR and downloads of ECI roll PDFs)
# Author: Abishek Nippani | Last updated: 06 Nov 2026 | Copied: 10 Dec 2026
#
# 08a_download_final_roll.R
# Download the "SIR Final Roll - 2025" PDFs for the ASD-sampled booths
# (10 parts per AC, from data/raw/asd/manifest.csv) from voters.eci.gov.in.
#
# One request per AC needs a captcha, so the script runs in two steps:
#   Rscript code/08a_download_final_roll.R captcha <ac>
#       fetches a captcha, saves the image to data/raw/eroll/_captcha/,
#       and stores its id there.
#   Rscript code/08a_download_final_roll.R download <ac> <captcha text>
#       submits the request for the AC's 10 parts and saves each PDF as
#       PDF_DIR/eroll/AC###P###_final.pdf (external SSD; see 00_config.R), appending to
#       data/raw/eroll/manifest.csv (ac, part, status, bytes, sha256,
#       file_name, downloaded_utc).
#   Rerunning both steps for an AC requests only the parts still missing.
#   (File ids in the response expire, so missing files cannot be re-fetched
#   from a saved response; they need a new captcha.)
#
# The PDFs contain electors' names and EPIC numbers. They are never opened
# or printed here; 08_parse_final_roll.R reads only the summary page.
# Existing PDFs are never overwritten.
# Penn IRB approval for this scraping: Oct 11 2026.

source("code/00_config.R")                      # PDF_DIR: the PDFs are on the external SSD
source("code/eroll_functions.R")

EROLL_DIR <- "data/raw/eroll"                   # manifest and captcha files (on disk)
EROLL_PDF_DIR <- file.path(PDF_DIR, "eroll")    # the PDFs (external SSD)
CAPTCHA_DIR <- file.path(EROLL_DIR, "_captcha")
EROLL_MANIFEST <- file.path(EROLL_DIR, "manifest.csv")
ROLL_ID <- "S04-2025-SIR-FIR"       # "SIR Final Roll - 2025" (publish date 2025-09-30)
LANG <- "HIN"
PAUSE_SECONDS <- 3

dir.create(CAPTCHA_DIR, recursive = TRUE, showWarnings = FALSE)

asd_manifest <- read.csv("data/raw/asd/manifest.csv")

ac_parts <- function(ac) {
  parts <- asd_manifest$part[asd_manifest$ac == ac]
  if (length(parts) != 10) stop("AC ", ac, " has ", length(parts), " sampled parts, not 10")
  parts
}

ac_district <- function(ac) {
  resp <- req_perform(eci_request("api/v1/common/constituencies?stateCode=S04"))
  acs <- resp_body_json(resp, simplifyVector = TRUE)
  district <- acs$districtCd[acs$asmblyNo == ac]
  if (length(district) != 1) stop("No unique district code for AC ", ac)
  district
}

step_captcha <- function(ac) {
  cap <- eci_get_captcha()
  if (cap$statusCode != 200) stop("Captcha request failed: ", cap$message)
  image_file <- file.path(CAPTCHA_DIR, sprintf("AC%03d.jpg", ac))
  writeBin(base64_decode(cap$captcha), image_file)
  writeLines(cap$id, file.path(CAPTCHA_DIR, sprintf("AC%03d_id.txt", ac)))
  cat("Captcha image:", image_file, "\n")
}

append_manifest <- function(rows) {
  write_header <- !file.exists(EROLL_MANIFEST)
  write.table(rows, EROLL_MANIFEST, sep = ",", row.names = FALSE,
              col.names = write_header, append = !write_header, quote = FALSE)
}

step_download <- function(ac, captcha_text) {
  # request only the sampled parts not yet on disk, so a rerun completes an AC
  parts <- ac_parts(ac)
  out_files <- file.path(EROLL_PDF_DIR, sprintf("AC%03dP%03d_final.pdf", ac, parts))
  parts <- parts[!file.exists(out_files)]
  if (length(parts) == 0) {
    cat("AC", ac, "complete; nothing to download\n")
    return(invisible(NULL))
  }
  captcha_id <- readLines(file.path(CAPTCHA_DIR, sprintf("AC%03d_id.txt", ac)))
  district <- ac_district(ac)
  Sys.sleep(PAUSE_SECONDS)

  body <- list(stateCd = ECI_STATE,
               acNumber = ac,
               partNumberList = as.list(parts),
               districtCd = district,
               captcha = captcha_text,
               captchaId = captcha_id,
               langCd = LANG,
               publishedRollId = ROLL_ID,
               misKey = ECI_MISKEY)
  resp <- eci_post_encrypted("api/v1/printing-publish/generate-published-pdfs", body)
  if (resp_status(resp) != 200 || length(resp$body) == 0) {
    stop("generate-published-pdfs: HTTP ", resp_status(resp))
  }
  result <- resp_body_json(resp)
  if (is.null(result$statusCode) || result$statusCode != 200) {
    stop("generate-published-pdfs: ", result$message)
  }
  file_ids <- result$payload
  # keep the response (file ids only) for the record
  writeLines(as.character(toJSON(result, auto_unbox = TRUE, null = "null")),
             file.path(CAPTCHA_DIR, sprintf("AC%03d_response.json", ac)))
  cat("Response refId:", result$refId, " files:", length(file_ids), "\n")
  if (length(file_ids) != length(parts)) {
    stop("Expected ", length(parts), " files, got ", length(file_ids))
  }
  fetch_files(ac, result, parts)
}

fetch_one_file <- function(file_id, ref_id) {
  # one attempt; returns list(pdf, file_name) or stops
  if (identical(ref_id, "CDN")) {
    file_req <- request(paste0("https://voters.eci.gov.in/eroll/", file_id))
    file_req <- req_headers(file_req, `User-Agent` = ECI_HEADERS$`User-Agent`)
  } else {
    file_req <- request(paste0("https://gateway-vpd.eci.gov.in/",
                               "api/v1/ext-printing-publish/get-published-file?fileId=",
                               file_id))
    file_req <- req_headers(file_req, !!!ECI_HEADERS, CurrentRole = "citizen",
                            Accept = "application/json")
  }
  # hard limits set on curl directly (req_timeout alone let one request hang 18 min)
  file_req <- req_options(file_req, timeout = 240, connecttimeout = 30)
  file_resp <- req_perform(req_error(file_req, is_error = function(r) FALSE))
  if (resp_status(file_resp) != 200) stop("HTTP ", resp_status(file_resp))
  if (identical(ref_id, "CDN")) {
    return(list(pdf = resp_body_raw(file_resp), file_name = basename(file_id)))
  }
  file_json <- resp_body_json(file_resp)
  list(pdf = base64_decode(file_json$payload), file_name = file_json$refId)
}

# Fetch every file in a generate-published-pdfs response.
fetch_files <- function(ac, result, parts) {
  file_ids <- result$payload
  for (i in seq_along(file_ids)) {
    file_id <- file_ids[[i]]
    if (is.null(file_id)) {
      cat("Item", i, "missing in the response\n")
      next
    }
    Sys.sleep(PAUSE_SECONDS)
    fetched <- NULL
    last_error <- ""
    for (attempt in 1:3) {
      fetched <- tryCatch(fetch_one_file(file_id, result$refId),
                          error = function(e) {
                            cat("File", i, "attempt", attempt, "failed:", conditionMessage(e), "\n")
                            last_error <<- conditionMessage(e)
                            NULL
                          })
      if (!is.null(fetched)) break
      # file ids expire a few minutes after they are issued; a 404 will not recover
      if (identical(last_error, "HTTP 404")) break
      Sys.sleep(10 * attempt)
    }
    if (is.null(fetched)) next
    pdf <- fetched$pdf
    file_name <- fetched$file_name
    utc_now <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S", tz = "UTC")
    # part number from the file name, e.g.
    # 2025-EROLLGEN-S04-1-SIR-FinalRoll-Revision1-HIN-423-WI.pdf
    part <- as.integer(sub(".*-HIN-([0-9]+)-WI\\.pdf$", "\\1", file_name))
    is_pdf <- length(pdf) > 4 && identical(rawToChar(pdf[1:4]), "%PDF")
    if (is.na(part) || !(part %in% parts) || !is_pdf) {
      cat("File", i, ": unexpected name or content (", file_name, ")\n")
      next
    }
    out_file <- file.path(EROLL_PDF_DIR, sprintf("AC%03dP%03d_final.pdf", ac, part))
    if (file.exists(out_file)) stop("Not overwriting ", out_file)
    writeBin(pdf, out_file)
    append_manifest(data.frame(ac = ac, part = part, status = 200, bytes = length(pdf),
                               sha256 = as.character(sha256(pdf)),
                               file_name = file_name, downloaded_utc = utc_now))
    cat("Saved", basename(out_file), length(pdf), "bytes\n")
  }
  missing <- setdiff(ac_parts(ac), as.integer(sub("AC[0-9]{3}P([0-9]{3})_final.pdf", "\\1",
                                                  list.files(EROLL_PDF_DIR, sprintf("^AC%03dP", ac)))))
  if (length(missing) > 0) cat("AC", ac, "missing parts:", missing, "\n")
}

args <- commandArgs(trailingOnly = TRUE)
if (length(args) >= 2 && args[1] == "captcha") {
  step_captcha(as.integer(args[2]))
} else if (length(args) >= 3 && args[1] == "download") {
  step_download(as.integer(args[2]), args[3])
}
