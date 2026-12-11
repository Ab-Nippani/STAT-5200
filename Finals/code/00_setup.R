# 00_setup.R
# Author: Abishek Nippani | Created: 10 Dec 2026 | Last updated: 11 Dec 2026
# Loads packages, sets paths and constants, and defines the one estimation function used throughout:
# OLS with fixed effects, CR3 standard errors clustered by district (t with G-1 df) and a wild cluster bootstrap.

suppressPackageStartupMessages({
  library(data.table); library(fixest); library(sandwich)
  library(fwildclusterboot); library(HonestDiD); library(DIDHAD); library(YatchewTest); library(StuteTest); library(ggplot2)
})

DATA <- "data"; EST <- "output/estimates"; TAB <- "output/tables"; FIG <- "output/figures"
for (d in c(EST, TAB, FIG)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

CONTROLS  <- c("urban_share", "sc_share", "lit_rate", "muslim_share")   # 2011 shares, interacted with election
CONTROLS_W <- setdiff(CONTROLS, "muslim_share")   # within-district specs: Muslim share is absorbed
BOOT_REPS <- 9999L
SEED      <- 20251106L                            # bootstrap seed + j for the j-th event year (as in the main pipeline)

# fit(): regress y on regressors x (only the first `n_report` are reported), with fixed effects `fe` (nested in
# districts) and a non-nested time effect `time`. Returns coefficients with CR1, CR3 and wild-bootstrap p-values.
fit <- function(d, y, x, fe = NULL, time = NULL, report = x[1], boot = report, weights = NULL, seed = SEED) {
  fml <- as.formula(paste(y, "~", paste(x, collapse = " + "), if (length(c(fe, time))) paste("|", paste(c(fe, time), collapse = " + "))))
  m <- feols(fml, data = d, cluster = ~district)
  d <- d[obs(m)]; G <- uniqueN(d$district)   # estimation sample: drops singletons absorbed by the FE (e.g. Sheohar)
  # CR3: partial out the fixed effects (time enters as dummies), then HC3 clustered by district
  tdum <- if (is.null(time)) NULL else model.matrix(~ factor(d[[time]]))[, -1, drop = FALSE]
  X <- cbind(tdum, as.matrix(d[, ..x])); yv <- d[[y]]
  if (length(fe)) { dm <- demean(cbind(yv, X), f = d[, ..fe]); yv <- dm[, 1]; X <- dm[, -1, drop = FALSE] }
  ols <- if (length(fe)) lm(yv ~ 0 + X) else lm(yv ~ X)
  names(ols$coefficients) <- sub("^X", "", names(ols$coefficients))
  V3 <- vcovCL(ols, cluster = d$district, type = "HC3")
  rownames(V3) <- colnames(V3) <- names(coef(ols))
  b <- coef(m)[report]; se3 <- sqrt(diag(V3)[report]); pt2 <- function(z) 2 * pt(-abs(z), G - 1)
  # Wild cluster restricted bootstrap (Webb weights); fwildclusterboot takes one FE, the rest enter as dummies
  p_wcb <- setNames(rep(NA_real_, length(report)), report)
  if (length(boot)) {
    dum <- c(if (!is.null(time)) paste0("factor(", time, ")"), if (length(fe) > 1) paste0("factor(", fe[-1], ")"))
    mb <- feols(as.formula(paste(y, "~", paste(c(x, dum), collapse = " + "), if (length(fe)) paste("|", fe[1]))),
                data = d, cluster = ~district)
    for (j in seq_along(boot)) {
      s <- if (length(seed) > 1) seed[j] else seed + j
      set.seed(s); dqrng::dqset.seed(s)
      p_wcb[boot[j]] <- pval(boottest(mb, param = boot[j], clustid = "district", B = BOOT_REPS, type = "webb"))
    }
  }
  list(table = data.table(outcome = y, term = report, coef = b, se_cr3 = se3, p_cr3 = pt2(b / se3),
                          se_cr1 = se(m)[report], p_cr1 = pt2(b / se(m)[report]), p_wcb = p_wcb,
                          n = nobs(m), clusters = G, mean_y = mean(d[[y]])),
       V = V3[report, report, drop = FALSE])
}

# Event-study regressors: exposure x 1[year = k] and each control x 1[year = k], for k in 2015 and 2025 (2020 = 0)
event_vars <- function(d, expo, controls) {
  x <- character(0)
  for (v in c(expo, controls)) for (k in c(2015, 2025)) {
    nm <- paste0(if (v == expo) "M" else v, "_", k); d[, (nm) := get(v) * (year == k)]; x <- c(x, nm)
  }
  x
}
