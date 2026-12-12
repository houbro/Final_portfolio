# =============================================================================
# analysis.R — Shared models, labels and plot theme
#
# Sourced by the paper (.Rmd), the slides (.qmd) and the Shiny app so that all
# three products report identical numbers. No data are modified here.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(broom)
})

# ---- Labels -----------------------------------------------------------------
outcome_labels <- c(
  DIABETES   = "Diabetes",
  OBESITY    = "Obesity",
  CHD        = "Coronary heart disease",
  BPHIGH     = "High blood pressure",
  STROKE     = "Stroke",
  COPD       = "COPD",
  DEPRESSION = "Depression",
  CDBI       = "Chronic Disease Burden Index"
)

ses_labels <- c(
  PovertyRate   = "Poverty rate",
  logIncome     = "Median income (log)",
  BachelorRate  = "Bachelor's degree",
  UninsuredRate = "Uninsured rate",
  BroadbandRate = "Broadband access",
  Age65Plus     = "Age 65+",
  SDI           = "Socioeconomic Disadvantage Index"
)

ses_controls <- c("PovertyRate", "logIncome", "BachelorRate",
                  "UninsuredRate", "BroadbandRate", "Age65Plus")

# ---- Theme & palettes (Okabe-Ito, colour-blind safe) -------------------------
metro_colors <- c(Metropolitan    = "#0072B2",
                  Micropolitan    = "#E69F00",
                  Nonmetropolitan = "#009E73")
region_colors <- c(Northeast = "#0072B2", Midwest = "#E69F00",
                   South = "#D55E00", West = "#009E73")

theme_portfolio <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold"),
      plot.title.position = "plot",
      panel.grid.minor = element_blank(),
      legend.position  = "bottom",
      strip.text       = element_text(face = "bold")
    )
}

# ---- Samples ----------------------------------------------------------------
# ModelWeight = 1 gives every county equal weight (the main analysis); the
# robustness check sets it to county population.
model_sample <- function(a) {
  a <- dplyr::filter(a, InModel)
  if (!"ModelWeight" %in% names(a)) a$ModelWeight <- 1
  a
}

# ---- Inference --------------------------------------------------------------
# Neighbouring counties share unmeasured conditions, so their errors are not
# independent (the residuals show clear spatial clustering, see moran_knn()).
# All model tables therefore use cluster-robust standard errors by state
# (CR1, t reference with G - 1 df). With fewer than 20 states the cluster
# estimator is unreliable, so heteroskedasticity-robust HC1 is used instead.
tidy_cl <- function(m, cluster, min_clusters = 20) {
  G <- length(unique(cluster))
  if (G >= min_clusters) {
    V  <- sandwich::vcovCL(m, cluster = cluster, type = "HC1")
    df <- G - 1
    se_type <- sprintf("clustered by state (%d states)", G)
  } else {
    V  <- sandwich::vcovHC(m, type = "HC1")
    df <- m$df.residual
    se_type <- "heteroskedasticity-robust (HC1)"
  }
  ct <- lmtest::coeftest(m, vcov. = V, df = df)
  ci <- lmtest::coefci(m, vcov. = V, df = df)
  out <- tibble::tibble(term = rownames(ct), estimate = ct[, 1],
                        std.error = ct[, 2], statistic = ct[, 3],
                        p.value = ct[, 4], conf.low = ci[, 1],
                        conf.high = ci[, 2])
  attr(out, "se_type") <- se_type
  out
}

# Moran's I of a variable over a k-nearest-neighbour graph (row-standardised),
# with a permutation p-value. Used to document spatial clustering of residuals.
# Neighbours are stored as an n x k index matrix, so each permutation costs
# O(n k) instead of building an n x n matrix (n is ~2,900 counties).
moran_knn <- function(x, lon, lat, k = 8, nperm = 999, seed = 440) {
  D  <- as.matrix(dist(cbind(lon, lat)))
  nb <- t(apply(D, 1, function(z) order(z)[2:(k + 1)]))
  rm(D)
  z <- x - mean(x)
  stat <- function(v) sum(v * rowMeans(matrix(v[nb], nrow(nb)))) / sum(v^2)
  I <- stat(z)
  set.seed(seed)
  perm <- replicate(nperm, stat(sample(z)))
  list(I = I, p = (1 + sum(perm >= I)) / (nperm + 1), k = k)
}

# ---- Q2: does the rural penalty survive socioeconomic controls? -------------
# M0: outcome ~ MetroStatus
# M1: + socioeconomic controls + age structure
# M2: + Census division fixed effects
fit_metro_models <- function(a, outcomes = c("DIABETES", "OBESITY", "CHD",
                                             "DEPRESSION")) {
  a <- model_sample(a)
  purrr::map_dfr(outcomes, function(y) {
    f0 <- reformulate("MetroStatus", y)
    f1 <- reformulate(c("MetroStatus", ses_controls), y)
    f2 <- reformulate(c("MetroStatus", ses_controls, "CensusDivision"), y)
    fits <- list(`Unadjusted` = lm(f0, a, weights = ModelWeight),
                 `+ SES & age` = lm(f1, a, weights = ModelWeight),
                 `+ SES, age & division` = lm(f2, a, weights = ModelWeight))
    purrr::imap_dfr(fits, function(m, nm) {
      stopifnot(nobs(m) == nrow(a))      # cluster vector must align with rows
      tidy_cl(m, a$StateAbbr) |>
        filter(term %in% c("MetroStatusMicropolitan",
                           "MetroStatusNonmetropolitan")) |>
        mutate(model = nm, outcome = y, r2 = glance(m)$r.squared,
               term = sub("MetroStatus", "", term))
    })
  }) |>
    mutate(model = factor(model, levels = c("Unadjusted", "+ SES & age",
                                            "+ SES, age & division")),
           outcome_label = outcome_labels[outcome])
}

# ---- Q1: which factors matter most? Standardised coefficients ---------------
std_coefs <- function(a, outcome = "CDBI") {
  a <- model_sample(a)
  vars <- ses_controls
  d <- a |>
    select(all_of(c(outcome, vars)), MetroStatus, CensusDivision, StateAbbr,
           ModelWeight) |>
    mutate(across(all_of(c(outcome, vars)), ~ as.numeric(scale(.x))))
  m <- lm(reformulate(c(vars, "MetroStatus", "CensusDivision"), outcome), d,
          weights = ModelWeight)
  stopifnot(nobs(m) == nrow(d))
  tidy_cl(m, d$StateAbbr) |>
    filter(term %in% vars) |>
    mutate(label = ses_labels[term], outcome = outcome,
           r2 = glance(m)$r.squared) |>
    arrange(desc(abs(estimate)))
}

# Random-forest variable importance (non-linear check on the linear ranking)
rf_importance <- function(a, outcome = "CDBI", seed = 440) {
  a <- model_sample(a)
  set.seed(seed)
  d  <- a |> select(all_of(c(outcome, ses_controls)), MetroStatus) |> na.omit()
  rf <- randomForest::randomForest(reformulate(c(ses_controls, "MetroStatus"),
                                               outcome),
                                   data = d, ntree = 500, importance = TRUE)
  imp <- randomForest::importance(rf, type = 1)
  tibble(term = rownames(imp), inc_mse = imp[, 1]) |>
    mutate(label = dplyr::coalesce(ses_labels[term], "Metro status"),
           oob_r2 = tail(rf$rsq, 1)) |>
    arrange(desc(inc_mse))
}

# ---- Q3: does food insecurity account for the poverty–diabetes link? --------
# division = TRUE adds Census-division fixed effects (M2 instead of M1); the
# paper uses it as a check on the main M1 specification.
food_models <- function(a, outcome = "DIABETES", division = FALSE) {
  s  <- model_sample(a) |> filter(HasSocialNeeds)
  geo <- "MetroStatus"
  if (division) {
    s$CensusDivision <- droplevels(s$CensusDivision)
    geo <- c(geo, "CensusDivision")
  }
  f1 <- reformulate(c(ses_controls, geo), outcome)
  f2 <- reformulate(c(ses_controls, geo, "FOODINSECU", "LACKTRPT"), outcome)
  m1 <- lm(f1, s, weights = ModelWeight); m2 <- lm(f2, s, weights = ModelWeight)
  stopifnot(nobs(m1) == nrow(s), nobs(m2) == nrow(s))
  list(
    n = nrow(s),
    m1 = m1, m2 = m2,
    coefs = bind_rows(
      tidy_cl(m1, s$StateAbbr) |> mutate(model = "Without social needs"),
      tidy_cl(m2, s$StateAbbr) |> mutate(model = "With social needs")
    ) |>
      filter(term %in% c("PovertyRate", "logIncome", "BachelorRate",
                         "FOODINSECU", "LACKTRPT")),
    r2 = c(without = glance(m1)$r.squared, with = glance(m2)$r.squared)
  )
}

# ---- Q4: positive / negative deviance ---------------------------------------
# Residual from CDBI ~ SDI + age + metro + division. Negative residual = county
# is healthier than its socioeconomic profile predicts.
deviance_model <- function(a) {
  s <- model_sample(a)
  m <- lm(CDBI ~ SDI + Age65Plus + MetroStatus + CensusDivision, s)
  stopifnot(nobs(m) == nrow(s))
  s$expected <- unname(fitted(m))
  s$residual <- unname(resid(m))
  list(model = m, data = s, r2 = glance(m)$r.squared)
}

# ---- Robustness --------------------------------------------------------------
# Re-estimate the headline numbers under alternative sample rules:
#   * counties under 1,000 residents put back (unstable PLACES estimates)
#   * contiguous U.S. only (Alaska and Hawaii differ in climate, geography and
#     health-care delivery, e.g. tribal health systems)
#   * counties weighted by population (the main models weight every county
#     equally, so small counties count as much as large ones)
#   * each Census region left out in turn, so no single region drives a result
# extended = TRUE (used by the paper) adds two rows:
#   * counties with at least 20,000 residents only: PLACES pulls estimates for
#     counties with few survey responses toward its model prediction, so this
#     checks whether the results come from the smallest, most-smoothed counties
#   * broadband access dropped from the controls, because broadband is partly a
#     marker of rurality and could absorb the rural gap
sensitivity_checks <- function(a, extended = FALSE) {
  samples <- list(
    `Main sample` = a,
    `+ counties < 1,000 pop.` = dplyr::mutate(a, InModel = HasHealthData & CompleteSES),
    `Contiguous U.S. only` = dplyr::mutate(a, InModel = InModel & !StateAbbr %in% c("AK", "HI")),
    `Population-weighted` = dplyr::mutate(a, ModelWeight = TotalPopulation)
  )
  if (extended)
    samples[["Counties >= 20,000 pop."]] <-
      dplyr::mutate(a, InModel = InModel & TotalPopulation >= 20000)
  for (r in levels(a$CensusRegion))
    samples[[paste("Without the", r)]] <-
      dplyr::mutate(a, InModel = InModel & CensusRegion != r)
  out <- purrr::imap_dfr(samples, sensitivity_row)
  if (extended) {
    # The model functions read the global ses_controls; swap it for this row
    env <- environment(fit_metro_models)
    full <- get("ses_controls", envir = env)
    assign("ses_controls", setdiff(full, "BroadbandRate"), envir = env)
    on.exit(assign("ses_controls", full, envir = env), add = TRUE)
    out <- dplyr::bind_rows(out, sensitivity_row(a, "Without broadband"))
  }
  out
}

# Headline estimates for one sample (one row of the robustness table)
sensitivity_row <- function(s, nm) {
  # one region left out can leave a division with no counties
  s <- dplyr::mutate(s, CensusDivision = droplevels(CensusDivision))
  s$CensusDivision[!s$InModel] <- NA
  s$CensusDivision <- droplevels(s$CensusDivision)
  mf <- fit_metro_models(s, "DIABETES") |>
    filter(term == "Nonmetropolitan", model == "+ SES, age & division")
  sc <- std_coefs(s, "CDBI")
  fd <- food_models(s, "DIABETES")$coefs
  pick <- function(t, m) fd |> filter(term == t, model == m)
  tibble(
    Sample = nm,
    n = nrow(model_sample(s)),
    `Non-metro diabetes gap` = mf$estimate,
    `Non-metro gap p` = mf$p.value,
    `Poverty std. coef. (CDBI)` = sc$estimate[sc$term == "PovertyRate"],
    `Income std. coef. (CDBI)` = sc$estimate[sc$term == "logIncome"],
    `Poverty -> diabetes` = pick("PovertyRate", "Without social needs")$estimate,
    `... with food insecurity` = pick("PovertyRate", "With social needs")$estimate,
    `Food insecurity coef.` = pick("FOODINSECU", "With social needs")$estimate
  )
}
