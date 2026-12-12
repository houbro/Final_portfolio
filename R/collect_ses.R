# =============================================================================
# collect_ses.R — Download the county socioeconomic table from official sources
#
# Every socioeconomic / demographic variable used in the portfolio is built
# here, programmatically, from the original public bulk-download files of the
# agencies that publish them. Nothing is typed in by hand, so every number can
# be traced to a named file (see data/raw/county_ses_sources.csv, which lists
# each file's URL, download date, size and MD5 checksum).
#
# Sources (all public bulk downloads, no API key needed):
#   ACS 2020-2024 5-year, table-based summary file  income, home value, rent,
#                                                   commute, education,
#                                                   homeownership, broadband
#   SAIPE 2024                                      poverty rate
#   SAHIE 2024                                      uninsured rate, under 65
#   Population Estimates, Vintage 2025 (July 2025)  age 65+, under 18
#   OMB 2023 CBSA delineation (list 1)              metro / micro / non-metro
#   NOAA nClimDiv county data, 1991-2020 mean       temperature, precipitation
#   BLS LAUS 2025 annual averages (laucnty25.xlsx)  UnempRate2025
#   BLS LAUS last 14 months (laucntycur14.zip)      May 2026 labour force,
#                                                   unemployed, rate
#     bls.gov blocks scripted downloads: save both BLS files by hand from
#     https://www.bls.gov/lau/laucnty25.xlsx and
#     https://www.bls.gov/web/metro/laucntycur14.zip into data/raw/
#
# Output : data/raw/county_ses.csv          one row per county (50 states + DC)
#          data/raw/county_ses_sources.csv  provenance of every source file
# Run from the project root:  Rscript R/collect_ses.R
# Downloads (~450 MB) are cached in data/raw/source_files/ (or $SES_CACHE).
# =============================================================================

if (!file.exists("R/etl.R"))
  stop("Run this script from the project root (the folder that contains R/ and data/).")

suppressPackageStartupMessages({
  library(data.table)
  library(readxl)
})

cache <- Sys.getenv("SES_CACHE", "data/raw/source_files")
dir.create(cache, showWarnings = FALSE, recursive = TRUE)
options(timeout = 1200)

# Every file read is recorded in `sources` (URL, local file, date, checksum)
sources <- data.table(file = character(), url = character())
get <- function(url, file = basename(url)) {
  path <- file.path(cache, file)
  if (!file.exists(path)) {
    message("downloading ", url)
    download.file(url, path, mode = "wb", quiet = TRUE)
  }
  sources <<- rbind(sources, data.table(file = path, url = url))
  path
}
r1 <- function(x) round(x, 1)

# ---- ACS 2020-2024 5-year detailed tables -----------------------------------
acs_base <- "https://www2.census.gov/programs-surveys/acs/summary_file/2024/table-based-SF/data/5YRData/"
acs <- function(table, cols) {
  f <- get(paste0(acs_base, "acsdt5y2024-", table, ".dat"), paste0("acs2024-", table, ".dat"))
  x <- fread(f, sep = "|", select = c("GEO_ID", cols),
             colClasses = list(character = "GEO_ID"))
  x <- x[startsWith(GEO_ID, "0500000US")]            # county summary level
  x[, FIPS := substr(GEO_ID, 10, 14)][, GEO_ID := NULL][]
}
tabs <- list(
  acs("b19013", "B19013_E001"),                       # median household income
  acs("b19301", "B19301_E001"),                       # per-capita income
  acs("b25077", "B25077_E001"),                       # median home value
  acs("b25064", "B25064_E001"),                       # median gross rent
  acs("b08013", "B08013_E001"),                       # aggregate travel time
  acs("b08303", "B08303_E001"),                       # workers not at home
  acs("b15003", sprintf("B15003_E%03d", c(1, 17:25))),# education, age 25+
  acs("b25003", c("B25003_E001", "B25003_E002")),     # tenure
  acs("b28002", c("B28002_E001", "B28002_E004"))      # broadband subscription
)
m <- Reduce(function(a, b) merge(a, b, by = "FIPS", all = TRUE), tabs)
# ACS annotation codes (-666666666 "estimate not available", -999999999, ...)
# are stored as large negative numbers; none of these variables can be negative
est <- setdiff(names(m), "FIPS")
m[, (est) := lapply(.SD, function(x) replace(x, x < 0, NA)), .SDcols = est]
ed <- function(i) rowSums(m[, sprintf("B15003_E%03d", i), with = FALSE])
acs_vars <- m[, .(FIPS,
  MedianIncome      = B19013_E001,
  PerCapitaIncome   = B19301_E001,
  MedianHomeValue   = B25077_E001,
  MedianRent        = B25064_E001,
  CommuteTime       = r1(B08013_E001 / B08303_E001),
  BachelorRate      = r1(100 * ed(22:25) / B15003_E001),
  HighSchoolRate    = r1(100 * ed(17:25) / B15003_E001),
  HomeownershipRate = r1(100 * B25003_E002 / B25003_E001),
  BroadbandRate     = r1(100 * B28002_E004 / B28002_E001))]

# ---- SAIPE 2024: poverty, all ages (fixed-width text) -----------------------
saipe <- data.table(V1 = readLines(get("https://www2.census.gov/programs-surveys/saipe/datasets/2024/2024-state-and-county/est24all.txt")))
saipe <- saipe[, .(st = trimws(substr(V1, 1, 2)), co = trimws(substr(V1, 4, 6)),
                   PovertyRate = as.numeric(substr(V1, 35, 38)))]
saipe <- saipe[co != "0", .(FIPS = sprintf("%02d%03d", as.integer(st), as.integer(co)),
                            PovertyRate)]

# ---- SAHIE 2024: uninsured, under 65, all incomes ---------------------------
zip <- get("https://www2.census.gov/programs-surveys/sahie/datasets/time-series/estimates-acs/sahie-2024-csv.zip")
sahie_csv <- unzip(zip, exdir = file.path(cache, "sahie"))
sahie <- fread(sahie_csv[1], skip = "year,version",
               colClasses = list(character = c("statefips", "countyfips")))
sahie <- sahie[geocat == 50 & agecat == 0 & racecat == 0 & sexcat == 0 & iprcat == 0,
               .(FIPS = paste0(statefips, countyfips),
                 UninsuredRate = suppressWarnings(as.numeric(PCTUI)))]

# ---- Population Estimates V2025: age shares, July 2025 (YEAR == 7) ----------
pep <- fread(get("https://www2.census.gov/programs-surveys/popest/datasets/2020-2025/counties/asrh/cc-est2025-agesex-all.csv"),
             colClasses = list(character = c("STATE", "COUNTY")), encoding = "Latin-1")
pep <- pep[YEAR == 7, .(FIPS = paste0(STATE, COUNTY), STNAME, CTYNAME,
                        Age65Plus = r1(100 * AGE65PLUS_TOT / POPESTIMATE),
                        Under18   = r1(100 * (POPESTIMATE - AGE18PLUS_TOT) / POPESTIMATE))]

# ---- OMB 2023 delineation: metro / micro / non-metro ------------------------
cbsa <- as.data.table(read_excel(get("https://www2.census.gov/programs-surveys/metro-micro/geographies/reference-files/2023/delineation-files/list1_2023.xlsx"),
                                 skip = 2))
cbsa <- cbsa[!is.na(`FIPS State Code`),
             .(FIPS = paste0(`FIPS State Code`, `FIPS County Code`),
               MetroStatus = sub(" Statistical Area", "",
                                 `Metropolitan/Micropolitan Statistical Area`))]
cbsa <- unique(cbsa)

# ---- BLS LAUS 2025 annual averages (optional, manual download) --------------
# BLS county files: one row per county with LAUS code, state FIPS, county FIPS,
# area title, period, then labour force, employed, unemployed, rate (last four
# numeric columns). Read every row whose 2nd/3rd fields are FIPS digits.
read_laus <- function(path) {
  x <- if (grepl("\\.xlsx?$", path)) {
    as.data.table(read_excel(path, col_names = FALSE, col_types = "text"))
  } else {
    fread(path, sep = "|", header = FALSE, colClasses = "character", fill = TRUE)
  }
  x <- x[, lapply(.SD, function(v) trimws(gsub(",", "", v)))]
  x <- x[grepl("^[0-9]{1,2}$", x[[2]]) & grepl("^[0-9]{1,3}$", x[[3]])]
  n <- ncol(x)
  data.table(FIPS = sprintf("%02d%03d", as.integer(x[[2]]), as.integer(x[[3]])),
             period = x[[5]],
             LaborForce = as.numeric(x[[n - 3]]),
             Unemployed = as.numeric(x[[n - 1]]),
             Rate = as.numeric(x[[n]]))
}
find_raw <- function(f) { p <- c(file.path(cache, f), file.path("data/raw", f)); if (any(file.exists(p))) p[file.exists(p)][1] else p[1] }
laus_annual <- find_raw("laucnty25.xlsx")       # 2025 annual averages
laus_month  <- find_raw("laucntycur14.zip")     # last 14 months
for (p in c(laus_annual, laus_month)) if (file.exists(p))
  sources <- rbind(sources, data.table(file = p, url = paste0(
    if (grepl("xlsx$", p)) "https://www.bls.gov/lau/" else "https://www.bls.gov/web/metro/",
    basename(p), " (saved by hand)")))
laus <- data.table(FIPS = character())
if (file.exists(laus_annual)) {
  laus <- read_laus(laus_annual)[, .(FIPS, UnempRate2025 = Rate)]
} else message("Not found: ", laus_annual, " (UnempRate2025 left NA)")
if (file.exists(laus_month)) {
  f <- unzip(laus_month, exdir = file.path(cache, "laus14"))
  may <- read_laus(f[1])[grepl("^May-26", period)]     # preliminary/final May 2026
  may <- may[, .(FIPS, LaborForce2026 = LaborForce, Unemployed2026 = Unemployed,
                 UnempRate2026 = Rate)]
  laus <- if (nrow(laus)) merge(laus, may, by = "FIPS", all = TRUE) else may
} else message("Not found: ", laus_month, " (2026 labour-force columns left NA)")

# ---- NOAA nClimDiv: county climate normals, 1991-2020 -----------------------
# Annual mean temperature (°F) and annual precipitation (in), averaged over
# 1991-2020.
# nClimDiv covers the contiguous U.S. only (Alaska/Hawaii are NA).
climdiv_base <- "https://www.ncei.noaa.gov/pub/data/cirs/climdiv/"
climdiv_file <- function(prefix) {
  listing <- readLines(climdiv_base, warn = FALSE)
  f <- regmatches(listing, regexpr(paste0(prefix, "-v[0-9.]+-[0-9]{8}"), listing))
  sort(unique(f), decreasing = TRUE)[1]             # newest release
}
conus <- sort(setdiff(state.name, c("Alaska", "Hawaii")))
ncdc_states <- c(conus, "Hawaii", "Alaska")         # NCDC codes 01-50
state_fips <- setNames(sprintf("%02d", maps::state.fips$fips[
  match(tolower(ncdc_states), sub(":.*", "", maps::state.fips$polyname))]), sprintf("%02d", 1:50))
state_fips[c("49", "50")] <- c("15", "02")          # not in maps::state.fips
climdiv <- function(prefix, fun) {
  f <- climdiv_file(prefix)
  x <- fread(get(paste0(climdiv_base, f), f), header = FALSE,
             colClasses = list(character = "V1"))
  x <- x[as.integer(substr(V1, 8, 11)) %between% c(1991, 2020)]
  mon <- as.matrix(x[, paste0("V", 2:13)])
  x[, .(FIPS = paste0(state_fips[substr(V1, 1, 2)], substr(V1, 3, 5)),
        value = apply(mon, 1, fun))][, .(value = round(mean(value), 2)), by = FIPS]
}
temp <- climdiv("climdiv-tmpccy", mean)[, .(FIPS, AvgTemp = value)]
prcp <- climdiv("climdiv-pcpncy", sum)[, .(FIPS, AnnualPrecip = value)]

# ---- Assemble ---------------------------------------------------------------
state_division <- c(setNames(as.character(state.division), state.abb),
                    DC = "South Atlantic")
division_region <- c("New England" = "Northeast", "Middle Atlantic" = "Northeast",
                     "East North Central" = "Midwest", "West North Central" = "Midwest",
                     "South Atlantic" = "South", "East South Central" = "South",
                     "West South Central" = "South",
                     "Mountain" = "West", "Pacific" = "West")
abb <- c(setNames(state.abb, state.name), "District of Columbia" = "DC")

nat <- Reduce(function(a, b) merge(a, b, by = "FIPS", all.x = TRUE),
              list(pep, acs_vars, saipe, sahie, cbsa, temp, prcp, laus))
nat <- nat[STNAME %in% names(abb)]                     # 50 states + DC
nat[is.na(MetroStatus), MetroStatus := "Nonmetropolitan"]
nat[, `:=`(County = paste0(CTYNAME, ", ", abb[STNAME]), State = STNAME)]
nat[, CensusDivision := unname(state_division[abb[STNAME]])]
nat[, CensusRegion   := unname(division_region[CensusDivision])]
cols <- c("County", "State", "FIPS", "MedianIncome", "PerCapitaIncome",
          "PovertyRate", "MedianHomeValue", "MedianRent", "CommuteTime",
          "UnempRate2025", "LaborForce2026", "Unemployed2026", "UnempRate2026",
          "BachelorRate", "HighSchoolRate", "Age65Plus", "Under18",
          "HomeownershipRate", "BroadbandRate", "UninsuredRate", "AvgTemp",
          "AnnualPrecip", "CensusRegion", "CensusDivision", "MetroStatus")
for (v in setdiff(cols, names(nat))) nat[, (v) := NA_real_]
nat <- nat[order(FIPS), ..cols]

fwrite(nat, "data/raw/county_ses.csv")

# ---- Provenance --------------------------------------------------------------
sources <- unique(sources, by = "file")
sources[, `:=`(downloaded = format(file.mtime(file), "%Y-%m-%d"),
               bytes = file.size(file),
               md5 = unname(tools::md5sum(file)))]
fwrite(sources, "data/raw/county_ses_sources.csv")
print(sources[, .(file = basename(file), downloaded, bytes)])
message(sprintf("Wrote %d counties to data/raw/county_ses.csv", nrow(nat)))
