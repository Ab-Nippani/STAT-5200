# 00_setup.R  (copy of code/current/00_setup.R, for reference; internal use only)
# Author: Abishek Nippani | Created: Nov 2026 | Last updated: 06 Nov 2026 | Copied: 10 Dec 2026
# Packages, paths, constants and the shared estimation functions. Sourced by every script.
#
# 00_setup.R
# Packages, paths, constants and the shared estimation functions. Sourced by every script.
# Run all scripts from the project root (the folder containing run_all.R).

suppressPackageStartupMessages({
  library(data.table); library(readxl); library(jsonlite)
  library(fixest); library(sandwich); library(fwildclusterboot); library(HonestDiD)
  library(ggplot2)
})

# ---- Paths ------------------------------------------------------------------------------------
RAW   <- "data/raw"
CLEAN <- "data/clean"
TAB   <- "analysis/tables"
FIG   <- "analysis/figures"
for (d in c(CLEAN, TAB, FIG)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

# External data (not redistributed). Override with environment variables.
SHRUG_DIR    <- Sys.getenv("SHRUG_DIR",    unset = "../../data/SHRUG")
NSS78_DIR    <- Sys.getenv("NSS78_DIR",    unset = "../../data/nss78")
PLFS2021_DIR <- Sys.getenv("PLFS2021_DIR", unset = "../../data/plfs202021")
DHS_DIR      <- Sys.getenv("DHS_DIR",      unset = "../../data/DHS_India")   # NFHS-4 and NFHS-5 women's recodes

# ---- Constants --------------------------------------------------------------------------------
YEARS      <- c(2010L, 2015L, 2020L, 2025L)
YEARS_MAIN <- c(2015L, 2020L, 2025L)        # primary specification: one pre-period
REF_YEAR   <- 2020L
EVENT_YEARS     <- setdiff(YEARS_MAIN, REF_YEAR)
EVENT_YEARS_ALL <- setdiff(YEARS, REF_YEAR)
N_AC <- 243L; N_DIST <- 37L; N_MAIN <- 235L
ACS_NO_SHRUG <- c(22L, 83L, 91L, 94L, 143L, 156L, 182L, 183L, 184L)   # AC 22 (Sheohar) is rebuilt from district totals
STATE_ELECTORS_CRORE <- c(`2010` = 5.51, `2015` = 6.71, `2020` = 7.36, `2025` = 7.47)
CMM_SURVIVAL <- 0.975
SARAN_DIVISION <- c("saran", "siwan", "gopalganj")

CONTROLS <- c("urban_share", "sc_share", "lit_rate", "muslim_share")
OUT9  <- c("lel_tot", "lel_m", "lel_f", "lvo_tot", "lvo_m", "lvo_f", "to_tot", "to_m", "to_f")
OUT12 <- c(OUT9, "lto_tot", "lto_m", "lto_f")

# Bootstrap and permutation settings. Each analysis keeps the seed it was first run with, so that
# every p-value reproduces exactly.
BOOT_REPS <- 9999L
SEED_MAIN  <- 20251106L   # main event study: seed + j for the j-th event year
SEED_OCT20 <- 20261020L   # threats to identification: same seed for every coefficient
SEED_OCT21 <- 20261021L   # long pre-trends: same seed for every coefficient
SEED_RI    <- 20251107L

check <- function(condition, message) {
  if (!isTRUE(condition)) stop("CHECK FAILED: ", message, call. = FALSE)
  invisible(TRUE)
}
save_tab <- function(x, file) fwrite(x, file.path(TAB, file))
read_tab <- function(file) fread(file.path(TAB, file))
save_fig <- function(p, file, width, height, png = TRUE) {
  ggsave(file.path(FIG, paste0(file, ".pdf")), p, width = width, height = height)
  if (png) ggsave(file.path(FIG, paste0(file, ".png")), p, width = width, height = height, dpi = 200)
}
load_panel <- function() fread(file.path(CLEAN, "panel.csv"))
# Census district names: '01|District - Pashchim Champaran  01' -> 'pashchim champaran'
census_name <- function(key) {
  x <- tolower(trimws(sub("[\\s\\*\\(\\)0-9]+$", "", sub("District - ", "", sub("^[^|]*\\|", "", key), fixed = TRUE), perl = TRUE)))
  replace(x, x == "kaimur (bhabua", "kaimur (bhabua)")
}

# ---- Design matrix ----------------------------------------------------------------------------
# M_k = exposure x 1[year = k], X_v_k = control v x 1[year = k], for every event year k.
add_interactions <- function(d, expo, controls = CONTROLS, event_years = EVENT_YEARS) {
  d <- copy(d)
  rhs <- character(0)
  for (k in event_years) { nm <- paste0("M_", k); d[, (nm) := get(expo) * (year == k)]; rhs <- c(rhs, nm) }
  for (v in controls) for (k in event_years) {
    nm <- paste0("X_", v, "_", k); d[, (nm) := get(v) * (year == k)]; rhs <- c(rhs, nm)
  }
  list(data = d, rhs = rhs)
}

# ---- One regression, three kinds of inference --------------------------------------------------
# Clusters are always the Census 2001 districts (column `district`); p-values use t(G - 1).
#   CR1 : fixest cluster-robust SE
#   CR3 : sandwich::vcovCL(type = "HC3") after partialling out the fixed effects in `fe`, which are
#         nested in the clusters (MacKinnon, Nielsen and Webb 2023); `time` enters as dummies
#   WCB : wild cluster restricted bootstrap (Webb weights), for the terms in boot_params.
#         seed(j) gives the seed for the j-th bootstrapped term.
# d: data; rhs: regressors; fe: nested fixed effects (e.g. "ac_no", or c("ac_no", "dist_year"));
# time: the election fixed effect (not nested), or NULL.
fit <- function(d, y, rhs, fe = NULL, time = NULL, params = rhs, boot_params = params,
                seed = function(j) SEED_OCT20) {
  d <- copy(d)
  if (length(fe) == 1) setorderv(d, fe)    # keeps d$district aligned with the demeaned rows
  G <- uniqueN(d$district)
  fe_all <- c(fe, time)
  rhs_txt <- paste(rhs, collapse = " + ")
  fml <- as.formula(paste(y, "~", rhs_txt, if (length(fe_all)) paste("|", paste(fe_all, collapse = " + "))))
  m <- feols(fml, data = d, cluster = ~district)
  b <- coef(m)[params]

  # CR3
  tdum <- character(0)
  if (!is.null(time)) for (k in sort(unique(d[[time]]))[-1]) {
    nm <- paste0("tdum_", k); d[, (nm) := as.numeric(get(time) == k)]; tdum <- c(tdum, nm)
  }
  cols <- c(y, tdum, rhs)
  if (length(fe) == 1) {
    dm <- d[, lapply(.SD, function(z) z - mean(z)), by = fe, .SDcols = cols]
    check(identical(dm[[fe]], d[[fe]]), "demeaned rows are out of order: clusters would be misaligned")
  } else if (length(fe) > 1) {
    dm <- as.data.table(demean(X = as.matrix(d[, cols, with = FALSE]), f = d[, fe, with = FALSE]))
  }
  f3 <- if (length(fe)) lm(reformulate(c("0", tdum, rhs), response = y), data = dm) else
    lm(reformulate(c(tdum, rhs), response = y), data = d)
  aliased <- intersect(names(coef(f3))[is.na(coef(f3))], tdum)   # a time dummy collinear with the FE
  if (length(aliased)) f3 <- update(f3, as.formula(paste(". ~ . -", paste(aliased, collapse = " - "))))
  check(!anyNA(coef(f3)) && max(abs(coef(f3)[params] - b)) < 1e-8, paste(y, ": CR3 and fixest coefficients differ"))
  V3 <- vcovCL(f3, cluster = d$district, type = "HC3")[params, params, drop = FALSE]

  # Wild bootstrap: fwildclusterboot takes one fixed effect, so `time` and any second FE enter as dummies
  p_wcb <- setNames(rep(NA_real_, length(params)), params)
  if (length(boot_params)) {
    dum <- c(if (!is.null(time)) paste0("factor(", time, ")"), if (length(fe) > 1) paste0("factor(", fe[-1], ")"))
    fml_b <- as.formula(paste(y, "~", paste(c(rhs, dum), collapse = " + "), if (length(fe)) paste("|", fe[1])))
    m_b <- feols(fml_b, data = d, cluster = ~district)
    check(max(abs(coef(m_b)[params] - b)) < 1e-8, paste(y, ": bootstrap model coefficients differ"))
    for (j in seq_along(boot_params)) {
      set.seed(seed(j)); dqrng::dqset.seed(seed(j))
      bt <- boottest(m_b, param = boot_params[j], clustid = "district", B = BOOT_REPS, type = "webb", impose_null = TRUE)
      p_wcb[[boot_params[j]]] <- pval(bt)
    }
  }
  se3 <- sqrt(diag(V3)); se1 <- se(m)[params]; tc <- qt(0.975, G - 1)
  pt2 <- function(z) 2 * pt(-abs(z), df = G - 1)
  list(table = data.table(outcome = y, term = params, coef = as.numeric(b),
                          se_cr3 = as.numeric(se3), p_cr3 = pt2(b / se3),
                          ci_lo_cr3 = as.numeric(b - tc * se3), ci_hi_cr3 = as.numeric(b + tc * se3),
                          se_cr1 = as.numeric(se1), p_cr1 = pt2(b / se1), p_wcb = as.numeric(p_wcb),
                          n_obs = nobs(m), n_units = if (length(fe)) uniqueN(d[[fe[1]]]) else nobs(m), n_clusters = G),
       V = V3, model = m)
}

# Event study: AC FE, election FE, exposure x election, controls x election.
# boot: which event years get the bootstrap; seed as in fit().
event_study <- function(d, y, expo = "outmig", controls = CONTROLS, event_years = EVENT_YEARS,
                        boot = event_years, seed = function(j) SEED_MAIN + j, fe = "ac_no", ref = REF_YEAR) {
  check(setequal(unique(d$year), c(event_years, ref)), "data years do not match the event years")
  b <- add_interactions(d, expo, controls, event_years)
  if (length(fe) > 1) b$data[, dist_year := paste(district, year)]
  fit(b$data, y, b$rhs, fe = fe, time = if (length(fe) == 1) "year", params = paste0("M_", event_years),
      boot_params = if (length(boot)) paste0("M_", boot) else character(0), seed = seed)
}

# The old pipeline's table layout for event studies: one row per event year.
es_table <- function(f) f$table[, .(outcome, year = as.integer(sub("M_", "", term)), coef, se_cr3, p_cr3,
                                    se_cr1, p_cr1, p_wcb, n_obs, n_ac = n_units, n_clusters)]

# Linear combination w'b of event-study coefficients, CR3 SE, p from t(G - 1)
lincomb <- function(f, w) {
  G <- f$table$n_clusters[1]
  b <- setNames(f$table$coef, f$table$term)[names(w)]
  se <- sqrt(as.numeric(t(w) %*% f$V[names(w), names(w)] %*% w))
  est <- sum(w * b)
  c(est = est, se = se, p = 2 * pt(-abs(est / se), df = G - 1))
}

# Cross-sectional regression with CR3 by district (exposure on one row per AC); district FE optional
cr3_cross <- function(data, y, x, ctrl, within = FALSE) {
  f <- fit(data, y, c(x, ctrl), fe = if (within) "district", params = x, boot_params = character(0))
  data.table(y = y, mean_y = mean(data[[y]]), b = f$table$coef, se = f$table$se_cr3, p = f$table$p_cr3, n = nrow(data))
}

# ---- HonestDiD ---------------------------------------------------------------------------------
# Largest grid value at which the robust CI excludes zero, provided it also excludes zero at every
# smaller value. NA: the CI includes zero already at 0. Inf: never breaks on the grid.
breakdown <- function(grid, lb, ub) {
  o <- order(grid); ex <- (ub[o] < 0 | lb[o] > 0); grid <- grid[o]
  if (!ex[1]) return(NA_real_)
  ff <- which(!ex)[1]
  if (is.na(ff)) Inf else grid[ff - 1]
}
honest_rm <- function(b, V, n_pre, grid) {
  r <- createSensitivityResults_relativeMagnitudes(betahat = b, sigma = (V + t(V)) / 2, numPrePeriods = n_pre,
                                                   numPostPeriods = 1, Mbarvec = grid)
  data.table(M = r$Mbar, lb = r$lb, ub = r$ub)
}
honest_sd <- function(b, V, n_pre, grid) {
  r <- createSensitivityResults(betahat = b, sigma = (V + t(V)) / 2, numPrePeriods = n_pre,
                                numPostPeriods = 1, Mvec = grid)
  data.table(M = r$M, lb = r$lb, ub = r$ub)
}

# One-row summary of an event-study specification: coefficients, pre-trend F test, trend
# adjustments, pooled baseline and HonestDiD relative-magnitudes breakdown (CR3 throughout).
spec_summary <- function(f, spec_name, mbar_grid = seq(0, 10, by = 0.25)) {
  b <- setNames(f$table$coef, f$table$term)
  pre <- grep("^M_(19|200|201)", names(b), value = TRUE)
  V <- f$V; G <- f$table$n_clusters[1]
  Fstat <- as.numeric(t(b[pre]) %*% solve(V[pre, pre, drop = FALSE]) %*% b[pre]) / length(pre)
  na3 <- c(est = NA_real_, se = NA_real_, p = NA_real_)
  a_adj  <- if ("M_2010" %in% pre) lincomb(f, c(M_2010 = 2 / 3, M_2015 = -1 / 3, M_2025 = 1)) else na3
  b_adj  <- lincomb(f, c(M_2015 = 1, M_2025 = 1))
  pooled <- lincomb(f, c(setNames(rep(-1 / (length(pre) + 1), length(pre)), pre), M_2025 = 1))
  rm <- honest_rm(b[c(pre, "M_2025")], V[c(pre, "M_2025"), c(pre, "M_2025")], length(pre), mbar_grid)
  t25 <- f$table[term == "M_2025"]
  data.table(spec = spec_name, outcome = t25$outcome,
             b2010 = if ("M_2010" %in% pre) b[["M_2010"]] else NA_real_, b2015 = b[["M_2015"]],
             b2025 = t25$coef, se2025 = t25$se_cr3, p2025 = t25$p_cr3, p2025_wcb = t25$p_wcb,
             p_pretrend = pf(Fstat, length(pre), G - 1, lower.tail = FALSE),
             adj_a = a_adj[["est"]], p_adj_a = a_adj[["p"]], adj_b = b_adj[["est"]], p_adj_b = b_adj[["p"]],
             pooled = pooled[["est"]], se_pooled = pooled[["se"]], p_pooled = pooled[["p"]],
             breakdown_Mbar = breakdown(rm$M, rm$lb, rm$ub))
}
