# =============================================================================
# etl.R — Shared Extract-Transform-Load pipeline for the Final Portfolio
#
# Project : Where You Live, How You Fare
#           Socioeconomic Gradients in Chronic Disease across U.S. Counties
# Author  : Sz-Tsun Hou
#
# Inputs  : data/raw/PLACES_County_GIS_2025_release.csv   (CDC PLACES, 2025 release)
#           data/raw/county_ses.csv                      (county socioeconomic data,
#                                                         downloaded from the official
#                                                         releases by R/collect_ses.R)
# Outputs : data/clean_data.rds    — list(analysis, quality_checks, missing_log,
#                                     dictionary, SDI/PCA details, sources)
#           app/clean_data.rds     — same object, copied so the Shiny app is self-contained
#           app/county_shapes.rds  — county polygons for the map
#
# Run from the project root:  Rscript R/etl.R
# All three products (Shiny app, Quarto slides, R Markdown paper) read the
# same .rds file, so every number in the portfolio comes from one pipeline.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(tidyr)
})



# -----------------------------------------------------------------------------
# 1. EXTRACT
# -----------------------------------------------------------------------------
places_raw <- read_csv("data/raw/PLACES_County_GIS_2025_release.csv",
                       show_col_types = FALSE)
county_raw <- read_csv("data/raw/county_ses.csv",
                       col_types = cols(FIPS = col_character(), .default = col_guess()))
sources    <- read_csv("data/raw/county_ses_sources.csv", show_col_types = FALSE)

stopifnot(nrow(places_raw) == 3143)

# -----------------------------------------------------------------------------
# 2. TRANSFORM — PLACES
# -----------------------------------------------------------------------------

# Health measures used in the portfolio (age-adjusted prevalence, %).
# Age-adjusted estimates are used throughout because counties differ a lot in
# age structure; crude rates would mostly re-discover "older counties are sicker".
health_measures <- c(
  # chronic disease outcomes
  "DIABETES", "OBESITY", "CHD", "BPHIGH", "STROKE", "COPD", "DEPRESSION",
  # health status
  "GHLTH", "MHLTH",
  # behaviours
  "LPA", "CSMOKING",
  # access / prevention
  "ACCESS2", "CHECKUP",
  # health-related social needs (missing for 11 states)
  "FOODINSECU", "LACKTRPT", "HOUSINSECU", "LONELINESS"
)

places <- places_raw |>
  # One column in the source has an inconsistent suffix ("95ci" vs "95CI")
  rename_with(~ str_replace(.x, "95ci$", "95CI")) |>
  mutate(
    # Population columns are stored as text with thousands separators
    # ("14,369"); as.character() keeps this safe whichever type readr guessed
    TotalPopulation = parse_number(as.character(TotalPopulation)),
    TotalPop18plus  = parse_number(as.character(TotalPop18plus)),
    # Geolocation is WKT: "POINT (lon lat)"
    lon = as.numeric(str_match(Geolocation, "POINT \\(([-0-9.]+) ")[, 2]),
    lat = as.numeric(str_match(Geolocation, " ([-0-9.]+)\\)$")[, 2])
  )

# Split the "(lo, hi)" confidence-interval strings into two numeric columns
split_ci <- function(x, part = c("lo", "hi")) {
  part <- match.arg(part)
  # PLACES pads one-digit bounds with a space, e.g. "( 8.2, 11.5)"
  m <- str_match(x, "\\(\\s*([0-9.]+),\\s*([0-9.]+)\\s*\\)")
  as.numeric(m[, if (part == "lo") 2 else 3])
}

places_all <- places |>
  transmute(
    FIPS = str_pad(as.character(CountyFIPS), 5, pad = "0"), StateAbbr, StateDesc, CountyName,
    TotalPopulation, TotalPop18plus, lon, lat,
    across(all_of(paste0(health_measures, "_AdjPrev")),
           ~ .x, .names = "{str_remove(.col, '_AdjPrev')}"),
    across(all_of(paste0(health_measures, "_Adj95CI")),
           ~ split_ci(.x, "lo"), .names = "{str_remove(.col, '_Adj95CI')}_lo"),
    across(all_of(paste0(health_measures, "_Adj95CI")),
           ~ split_ci(.x, "hi"), .names = "{str_remove(.col, '_Adj95CI')}_hi")
  )

# -----------------------------------------------------------------------------
# 3. TRANSFORM — County socioeconomic data (official releases)
#    county_ses.csv is built by R/collect_ses.R straight from the agencies'
#    bulk files, so there are no transcription errors to repair. The ETL
#    therefore only *verifies* the table: every rule below is checked and its
#    result stored in `quality_checks`, which the paper, slides and app report.
# -----------------------------------------------------------------------------
county <- county_raw |>
  mutate(FIPS = str_pad(as.character(FIPS), 5, pad = "0"))

ses_pct <- c("PovertyRate", "BachelorRate", "HighSchoolRate", "UninsuredRate",
             "BroadbandRate", "Age65Plus", "Under18", "HomeownershipRate",
             "UnempRate2025", "UnempRate2026")
quality_checks <- tibble(
  Check = c("Unique county FIPS codes",
            "Every PLACES county has a socioeconomic record",
            "State in county name matches PLACES state",
            "Percentages lie between 0 and 100",
            "Bachelor's rate <= high-school rate",
            "Age 65+ plus under 18 <= 100%",
            "Mean commute <= 120 minutes",
            "Median income > 0"),
  Failures = c(
    sum(duplicated(county$FIPS)),
    sum(!places_all$FIPS %in% county$FIPS),
    NA_integer_,                                    # filled after the join
    sum(sapply(county[ses_pct], function(x) sum(x < 0 | x > 100, na.rm = TRUE))),
    sum(county$BachelorRate > county$HighSchoolRate, na.rm = TRUE),
    sum(county$Age65Plus + county$Under18 > 100, na.rm = TRUE),
    sum(county$CommuteTime > 120, na.rm = TRUE),
    sum(county$MedianIncome <= 0, na.rm = TRUE))
)

# Values the agencies do not publish stay NA (never imputed); log how many
ses_vars <- c("MedianIncome", "PovertyRate", "BachelorRate", "UninsuredRate",
              "BroadbandRate", "Age65Plus", "UnempRate2025", "MetroStatus",
              "AvgTemp", "AnnualPrecip")
missing_log <- tibble(
  Variable = ses_vars,
  Missing  = sapply(county[ses_vars], function(x) sum(is.na(x))),
  Counties = sapply(county[ses_vars], function(x)
    paste(head(county$County[is.na(x)], 4), collapse = "; "))
) |> filter(Missing > 0)

# -----------------------------------------------------------------------------
# 4. TRANSFORM — merge + feature engineering
#    Unit of analysis: every county in PLACES (all 50 states + DC)
# -----------------------------------------------------------------------------
analysis <- places_all |>
  inner_join(select(county, -State), by = "FIPS")

stopifnot(nrow(analysis) == nrow(places_all))                 # every county matched
quality_checks$Failures[3] <- sum(str_sub(analysis$County, -2) != analysis$StateAbbr)
stopifnot(all(quality_checks$Failures == 0))                  # all rules pass

sdi_vars <- c("PovertyRate", "logIncome", "BachelorRate",
              "UninsuredRate", "BroadbandRate")

analysis <- analysis |>
  mutate(
    MetroStatus    = factor(MetroStatus,
                            levels = c("Metropolitan", "Micropolitan",
                                       "Nonmetropolitan")),
    CensusRegion   = factor(CensusRegion,
                            levels = c("Northeast", "Midwest", "South", "West")),
    CensusDivision = factor(CensusDivision),
    Rural          = MetroStatus == "Nonmetropolitan",
    logIncome      = log(MedianIncome),
    IncomeK        = MedianIncome / 1000,
    IncomeQuintile = factor(ntile(MedianIncome, 5),
                            labels = c("Q1 (lowest)", "Q2", "Q3", "Q4",
                                       "Q5 (highest)")),
    HasHealthData  = !is.na(DIABETES),
    HasSocialNeeds = !is.na(FOODINSECU),
    CompleteSES    = complete.cases(across(all_of(c(sdi_vars, "Age65Plus",
                                                    "MetroStatus")))),
    # PLACES estimates for counties with very few residents (e.g. Kalawao, HI:
    # 81 people) are driven almost entirely by the model, not local data
    SmallPop       = TotalPopulation < 1000,
    # Main modelling sample: chronic-disease data available, complete
    # socioeconomic predictors, and at least 1,000 residents
    InModel        = HasHealthData & CompleteSES & !SmallPop
  )

# Socioeconomic Disadvantage Index (SDI): first principal component of five
# standardised indicators, oriented so that higher = more disadvantaged.
# PCA is fitted on the model sample, then applied to every county with
# complete indicators (so the map can show it nationally).
fit_rows <- analysis$InModel
pca <- prcomp(analysis[fit_rows, sdi_vars], center = TRUE, scale. = TRUE)
sgn <- sign(cor(pca$x[, 1], analysis$PovertyRate[fit_rows]))
pc1 <- sgn * predict(pca, analysis[, sdi_vars])[, 1]       # NA if any input NA
analysis$SDI <- (pc1 - mean(pc1[fit_rows])) / sd(pc1[fit_rows])
sdi_loadings <- pca$rotation[, 1] * sgn
sdi_varexp   <- summary(pca)$importance[2, 1]

# Chronic Disease Burden Index (CDBI): mean z-score of six chronic conditions,
# standardised against all U.S. counties in PLACES, so a CDBI of 1 means
# "one SD above the national county average".
cdbi_vars <- c("DIABETES", "OBESITY", "CHD", "BPHIGH", "STROKE", "COPD")
analysis$CDBI <- rowMeans(scale(analysis[, cdbi_vars]))   # NA for KY/PA

# -----------------------------------------------------------------------------
# 5. Data dictionary (used by the app's About tab and the paper)
# -----------------------------------------------------------------------------
dictionary <- tribble(
  ~Variable,          ~Label,                                     ~Source,
  "DIABETES",         "Diagnosed diabetes (%)",                    "CDC PLACES",
  "OBESITY",          "Obesity (%)",                               "CDC PLACES",
  "CHD",              "Coronary heart disease (%)",                "CDC PLACES",
  "BPHIGH",           "High blood pressure (%)",                   "CDC PLACES",
  "STROKE",           "Stroke (%)",                                "CDC PLACES",
  "COPD",             "COPD (%)",                                  "CDC PLACES",
  "DEPRESSION",       "Depression (%)",                            "CDC PLACES",
  "GHLTH",            "Fair or poor self-rated health (%)",        "CDC PLACES",
  "MHLTH",            "Frequent mental distress (%)",              "CDC PLACES",
  "LPA",              "No leisure-time physical activity (%)",     "CDC PLACES",
  "CSMOKING",         "Current smoking (%)",                       "CDC PLACES",
  "ACCESS2",          "No health insurance, age 18-64 (%)",        "CDC PLACES",
  "CHECKUP",          "Routine checkup in past year (%)",          "CDC PLACES",
  "FOODINSECU",       "Food insecurity (%)",                       "CDC PLACES",
  "LACKTRPT",         "Lack of reliable transportation (%)",       "CDC PLACES",
  "HOUSINSECU",       "Housing insecurity (%)",                    "CDC PLACES",
  "LONELINESS",       "Feelings of loneliness (%)",                "CDC PLACES",
  "CDBI",             "Chronic Disease Burden Index (z, vs. all U.S. counties)", "Derived",
  "MedianIncome",     "Median household income ($)",               "Census ACS 2020-24 5-yr",
  "PerCapitaIncome",  "Per-capita income ($)",                     "Census ACS 2020-24 5-yr",
  "PovertyRate",      "Poverty rate (%)",                          "Census SAIPE 2024",
  "BachelorRate",     "Bachelor's degree or higher, age 25+ (%)",  "Census ACS 2020-24 5-yr",
  "HighSchoolRate",   "High-school graduate or higher, age 25+ (%)", "Census ACS 2020-24 5-yr",
  "UninsuredRate",    "Uninsured rate, under 65 (%)",              "Census SAHIE 2024",
  "BroadbandRate",    "Households with broadband (%)",             "Census ACS 2020-24 5-yr",
  "UnempRate2025",    "Unemployment rate, 2025 (%)",               "BLS LAUS 2025",
  "Age65Plus",        "Population age 65+ (%)",                    "Census Pop. Estimates V2025",
  "HomeownershipRate","Homeownership rate (%)",                    "Census ACS 2020-24 5-yr",
  "MedianHomeValue",  "Median home value ($)",                     "Census ACS 2020-24 5-yr",
  "MedianRent",       "Median gross rent ($)",                     "Census ACS 2020-24 5-yr",
  "CommuteTime",      "Mean commute time (min)",                   "Census ACS 2020-24 5-yr",
  "AvgTemp",          "Average temperature, climate normal (°F)",  "NOAA nClimDiv 1991-2020",
  "AnnualPrecip",     "Annual precipitation, climate normal (in)", "NOAA nClimDiv 1991-2020",
  "MetroStatus",      "Metro / micro / non-metro",                 "OMB 2023 delineation",
  "SDI",              "Socioeconomic Disadvantage Index (z)",      "Derived"
)

# -----------------------------------------------------------------------------
# 6. County boundaries for the dashboard's choropleth map
#    Built offline from the `maps` package (contiguous U.S. only). Counties
#    without a polygon (Alaska, Hawaii, Connecticut's 2022 planning regions)
#    are drawn as points from the PLACES centroids instead.
# -----------------------------------------------------------------------------
county_shapes <- local({
  suppressPackageStartupMessages(library(sf))
  sf_use_s2(FALSE)
  # county.fips splits a few counties into parts ("florida,okaloosa:main");
  # map each part to its county
  fips_key <- maps::county.fips |>
    mutate(polyname = str_remove(polyname, ":.*$"),
           FIPS = sprintf("%05d", fips)) |>
    distinct(polyname, FIPS)
  shp <- st_as_sf(maps::map("county", fill = TRUE, plot = FALSE)) |>
    st_set_crs(NA) |> st_set_crs(4326) |>
    mutate(polyname = str_remove(ID, ":.*$")) |>
    inner_join(fips_key, by = "polyname") |>
    # Shannon County, SD was renamed Oglala Lakota (46113 -> 46102) in 2015
    mutate(FIPS = recode(FIPS, "46113" = "46102")) |>
    filter(FIPS %in% analysis$FIPS)
  # dTolerance is in degrees here (s2 off); 0.01 deg ~ 1 km keeps the file small
  shp <- shp |> group_by(FIPS) |> summarise(.groups = "drop") |>
    st_simplify(dTolerance = 0.01, preserveTopology = TRUE) |>
    suppressWarnings() |>
    st_make_valid()
  shp
})
message(sprintf("Map: %d county polygons; %d counties shown as points.",
                nrow(county_shapes),
                sum(!analysis$FIPS %in% county_shapes$FIPS)))

# -----------------------------------------------------------------------------
# 7. LOAD
# -----------------------------------------------------------------------------
out <- list(
  analysis       = analysis,
  quality_checks = quality_checks,
  missing_log    = missing_log,
  dictionary     = dictionary,
  sources        = sources,
  sdi_loadings   = sdi_loadings,
  sdi_varexp     = sdi_varexp,
  created        = Sys.time()
)
saveRDS(out, "data/clean_data.rds")
saveRDS(out, "app/clean_data.rds")
saveRDS(county_shapes, "app/county_shapes.rds")

message(sprintf(
  "ETL done: %d counties (%d with chronic-disease data, %d in model sample, %d with social-needs data); %d quality checks passed.",
  nrow(analysis), sum(analysis$HasHealthData), sum(analysis$InModel),
  sum(analysis$HasSocialNeeds), nrow(quality_checks)))

# Keep the Shiny app folder self-contained for deployment (shinyapps.io /
# Posit Connect Cloud upload only the app directory)
invisible(file.copy("R/analysis.R", "app/analysis.R", overwrite = TRUE))
