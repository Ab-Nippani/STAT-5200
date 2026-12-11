# eroll_functions.R  (copy of code/current/scrapers/eroll_functions.R; internal use only: OCR and downloads of ECI roll PDFs)
# Author: Abishek Nippani | Last updated: 06 Nov 2026 | Copied: 10 Dec 2026
#
# eroll_functions.R
# Helpers for downloading SIR final rolls from voters.eci.gov.in (Bihar, S04).
#
# The site encrypts some request parameters in the browser. This file
# re-implements that layer in R:
#   - a random 32-byte AES key and 12-byte IV;
#   - each parameter is JSON.stringify()-ed, then AES-256-GCM encrypted
#     (ciphertext followed by the 16-byte tag, as WebCrypto returns it);
#   - the AES key is RSA-OAEP (SHA-256) encrypted with the public key in
#     the site's JavaScript bundle;
#   - everything is base64url-encoded without padding.
# Captcha responses come back AES-GCM encrypted with a fixed key from the
# bundle (first 12 bytes = IV).
#
# Constants below were read from static/js/main.8dead94d.js on 2026-10-11.
# If the site changes its bundle, these may need to be re-read.

library(openssl)
library(httr2)
library(jsonlite)

ECI_GATEWAY <- "https://gateway-voters.eci.gov.in/"
ECI_MISKEY <- "EROLLA32DVI09AJH"
ECI_STATE <- "S04"

ECI_HEADERS <- list(
  applicationName = "VSP",
  `PLATFORM-TYPE` = "ECIWEB",
  channelidobo = "VSP",
  Origin = "https://voters.eci.gov.in",
  Referer = "https://voters.eci.gov.in/",
  `User-Agent` = "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/129.0 Safari/537.36"
)

# RSA public key (module 48454, constant W/NS in the bundle)
ECI_RSA_PUBKEY_B64 <- paste0(
  "MIIBIjANBgkqhkiG9w0BAQEFAAOCAQ8AMIIBCgKCAQEArb7++BxL/YN8OIln+6FL9Gnw5DNmQ/VFZXss+J+TuQyJc891JbqbijxYQNEin2c2u+CnpXpoGQ/1gUSzDMJeNS3sNSlIUykp2dt7xIm/cmV4sZ/c769vCxVRosMfRaZJnBAah+m1X26lEhnOo0wpAB9Txr8RIyBe6h7PiQWykeJeh6UacOBBX28kgkq7+vJhW8HgB38lt32XRocznRYwS9LqR7ZweFmQhTr1+EGrqiEKCOCxMYgHR2SQckb96hZ9kWzfzeun4bUO5oXKJciLkiS1IgKieADEvYLgu129ZIpn1H+8H+8ikNNVETqEDDMtqcQcQmWppJvcWHaXAs+f8QIDAQAB"
)

# Captcha decryption key (module 84771: U2.slice(15, 59), base64)
ECI_CAPTCHA_KEY_SOURCE <- "SFfIO0YsOlOKawZe855n97lc4tcPkj7WWsi38yNWpalLBLZzQdkqHWYbZ0=GhSJk2raUo"
ECI_CAPTCHA_KEY <- base64_decode(substr(ECI_CAPTCHA_KEY_SOURCE, 16, 59))


# ---------------------------------------------------------------------------
# AES-GCM with the authentication tag
# ---------------------------------------------------------------------------
# openssl::aes_gcm_encrypt() returns the ciphertext without the tag, so the
# tag is computed here (NIST SP 800-38D, no additional authenticated data).

raw_to_bits <- function(x) {
  # most significant bit first, as GCM defines
  bits <- logical(0)
  for (byte in as.integer(x)) {
    bits <- c(bits, rev(as.logical(intToBits(byte)[1:8])))
  }
  bits
}

bits_to_raw <- function(bits) {
  out <- raw(length(bits) / 8)
  for (i in seq_along(out)) {
    b <- bits[((i - 1) * 8 + 1):(i * 8)]
    out[i] <- as.raw(sum(2^(7:0) * b))
  }
  out
}

gf128_multiply <- function(x_bits, y_bits) {
  # multiplication in GF(2^128) as in SP 800-38D, Algorithm 1
  r_bits <- c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, TRUE, rep(FALSE, 120))
  z <- rep(FALSE, 128)
  v <- y_bits
  for (i in 1:128) {
    if (x_bits[i]) z <- xor(z, v)
    lsb <- v[128]
    v <- c(FALSE, v[1:127])
    if (lsb) v <- xor(v, r_bits)
  }
  z
}

aes_block <- function(block16, key) {
  # E_K(block): CTR mode on 16 zero bytes with the block as the counter
  aes_ctr_encrypt(raw(16), key, iv = block16)
}

ghash <- function(h_bits, data) {
  y <- rep(FALSE, 128)
  n_blocks <- length(data) / 16
  for (i in seq_len(n_blocks)) {
    block <- data[((i - 1) * 16 + 1):(i * 16)]
    y <- gf128_multiply(xor(y, raw_to_bits(block)), h_bits)
  }
  y
}

uint64_be <- function(n) {
  out <- raw(8)
  for (i in 8:1) {
    out[i] <- as.raw(n %% 256)
    n <- n %/% 256
  }
  out
}

aes_gcm_encrypt_with_tag <- function(plaintext, key, iv) {
  stopifnot(length(iv) == 12, length(key) == 32)
  ciphertext <- as.raw(aes_gcm_encrypt(plaintext, key, iv))
  attributes(ciphertext) <- NULL
  h_bits <- raw_to_bits(aes_block(raw(16), key))
  pad_len <- (16 - length(ciphertext) %% 16) %% 16
  ghash_input <- c(ciphertext, raw(pad_len),
                   uint64_be(0), uint64_be(length(ciphertext) * 8))
  s <- ghash(h_bits, ghash_input)
  j0 <- c(iv, as.raw(c(0, 0, 0, 1)))
  tag <- xor(aes_block(j0, key), bits_to_raw(s))
  c(ciphertext, tag)
}

check_gcm_implementation <- function() {
  # NIST GCM test case 14: K = 0^256, IV = 0^96, P = 0^128
  out <- aes_gcm_encrypt_with_tag(raw(16), raw(32), raw(12))
  expected <- "cea7403d4d606b6e074ec5d3baf39d18d0d1c8a799996bf0265b98b5d48ab919"
  if (paste(as.character(out), collapse = "") != expected) {
    stop("AES-GCM tag implementation fails the NIST test vector")
  }
  invisible(TRUE)
}


# ---------------------------------------------------------------------------
# RSA-OAEP (SHA-256) via the openssl command-line tool
# ---------------------------------------------------------------------------
# openssl::rsa_encrypt() uses SHA-1 OAEP; the site uses SHA-256.

rsa_oaep_sha256_encrypt <- function(data_raw) {
  key_file <- tempfile(fileext = ".pem")
  in_file <- tempfile()
  out_file <- tempfile()
  on.exit(unlink(c(key_file, in_file, out_file)))
  pem_body <- substring(ECI_RSA_PUBKEY_B64,
                        seq(1, nchar(ECI_RSA_PUBKEY_B64), 64),
                        pmin(seq(64, nchar(ECI_RSA_PUBKEY_B64) + 63, 64),
                             nchar(ECI_RSA_PUBKEY_B64)))
  writeLines(c("-----BEGIN PUBLIC KEY-----", pem_body, "-----END PUBLIC KEY-----"),
             key_file)
  writeBin(data_raw, in_file)
  status <- system2("openssl",
                    c("pkeyutl", "-encrypt", "-pubin", "-inkey", key_file,
                      "-pkeyopt", "rsa_padding_mode:oaep",
                      "-pkeyopt", "rsa_oaep_md:sha256",
                      "-pkeyopt", "rsa_mgf1_md:sha256",
                      "-in", in_file, "-out", out_file))
  if (status != 0) stop("openssl pkeyutl failed")
  readBin(out_file, "raw", file.info(out_file)$size)
}

base64url <- function(x) {
  s <- base64_encode(x)
  s <- gsub("+", "-", s, fixed = TRUE)
  s <- gsub("/", "_", s, fixed = TRUE)
  sub("=+$", "", s)
}

# Equivalent of the bundle's function D(...): returns
# c(encrypted key, iv, encrypted value 1, encrypted value 2, ...)
eci_encrypt_params <- function(values) {
  key <- rand_bytes(32)
  iv <- rand_bytes(12)
  encrypted <- character(0)
  for (v in values) {
    json <- as.character(toJSON(v, auto_unbox = TRUE))
    encrypted <- c(encrypted,
                   base64url(aes_gcm_encrypt_with_tag(charToRaw(enc2utf8(json)), key, iv)))
  }
  c(base64url(rsa_oaep_sha256_encrypt(key)), base64url(iv), encrypted)
}

eci_decrypt_captcha <- function(b64) {
  bytes <- base64_decode(b64)
  iv <- bytes[1:12]
  body <- bytes[13:length(bytes)]
  ciphertext <- body[1:(length(body) - 16)]   # drop the tag
  plain <- aes_gcm_decrypt(ciphertext, ECI_CAPTCHA_KEY, iv)
  fromJSON(rawToChar(plain))
}


# ---------------------------------------------------------------------------
# API calls
# ---------------------------------------------------------------------------

eci_request <- function(path) {
  req <- request(paste0(ECI_GATEWAY, path))
  req <- req_headers(req, !!!ECI_HEADERS)
  req <- req_timeout(req, 180)
  req <- req_error(req, is_error = function(resp) FALSE)
  # retry brief network failures (TLS/DNS drops over the VPN), with backoff
  req <- req_retry(req, max_tries = 4, retry_on_failure = TRUE,
                   backoff = function(attempt) 10 * attempt)
  req
}

eci_get_roll_types <- function(year) {
  p <- eci_encrypt_params(list(ECI_STATE, year, ECI_MISKEY))
  req <- eci_request(paste0("api/v1/printing-publish/get-publish-eroll-type?stateCd=", p[3],
                            "&year=", p[4], "&misKey=", p[5]))
  req <- req_headers(req, accept_rotcev = p[2], accept_yek = p[1])
  req_perform(req)
}

eci_post <- function(path, body) {
  req <- eci_request(path)
  req <- req_body_json(req, body, auto_unbox = TRUE)
  req_perform(req)
}

# POSTs on the "printing-publish" content-loader API (part list, PDF
# generation) send the JSON body encrypted, as module 95701 does:
# {encryptedPayload, encryptedKey, iv}, standard base64 with padding.
eci_post_encrypted <- function(path, body) {
  key <- rand_bytes(32)
  iv <- rand_bytes(12)
  json <- as.character(toJSON(body, auto_unbox = TRUE, null = "null", na = "null"))
  wrapped <- list(
    encryptedPayload = base64_encode(aes_gcm_encrypt_with_tag(charToRaw(enc2utf8(json)), key, iv)),
    encryptedKey = base64_encode(rsa_oaep_sha256_encrypt(key)),
    iv = base64_encode(iv)
  )
  eci_post(path, wrapped)
}

eci_get_captcha <- function() {
  req <- eci_request("api/v1/captcha-service/getCaptcha/EROLL")
  req <- req_headers(req, appName = "VSP")
  resp <- req_perform(req)
  eci_decrypt_captcha(resp_body_json(resp)$data)
}
