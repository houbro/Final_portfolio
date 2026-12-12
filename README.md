# Socioeconomic Gradients in Chronic Disease across U.S. Counties
STAT 440 Final Portfolio  Sz-Tsun Hou

## Folder structure

```
county-health/
├── data/
│   ├── raw/
│   │   ├── PLACES_County_GIS_2025_release.csv   # CDC PLACES 2025
│   │   ├── county_ses.csv                       # built by R/collect_ses.R
│   │   ├── county_ses_sources.csv               # URL, date, MD5 of every source file
│   │   ├── laucnty25.xlsx, laucntycur14.zip     # BLS files (saved by hand)
│   │   └── source_files/                        # downloaded originals (~450 MB, git-ignored)
│   └── clean_data.rds            # produced by R/etl.R
├── R/
│   ├── collect_ses.R             # downloads official sources -> data/raw/county_ses.csv
│   ├── etl.R                     # Extract-Transform-Load
│   └── analysis.R                # shared models, labels, ggplot theme
├── app/                          # Product 1: Shiny dashboard (self-contained)
│   ├── app.R
│   ├── analysis.R                # copied here by etl.R
│   ├── county_shapes.rds         # county polygons for the map (etl.R)
│   └── clean_data.rds            # copied here by etl.R
├── slides/                       # Product 2: Quarto revealjs slides
│   ├── slides.qmd
│   └── custom.scss
└── paper/                        # Product 3: R Markdown EDA paper (PDF)
    └── eda_paper.Rmd
```

## Reproduce everything

Open the project root as the working directory in RStudio, then:

```r
# 0. Packages (one time)
install.packages(c("tidyverse", "broom", "shiny", "bslib", "plotly", "leaflet",
                   "DT", "randomForest", "kableExtra", "patchwork", "maps", "sf", "sandwich", "lmtest",
                   "rmarkdown", "knitr", "rsconnect", "data.table", "readxl"))
tinytex::install_tinytex()   # only if you have no LaTeX for the PDF

# 0b. (Already done) build data/raw/county_ses.csv for every U.S. county from
#     ACS / SAIPE / SAHIE / Census population estimates / OMB / NOAA / BLS.
#     Downloads ~450 MB into data/raw/source_files/; the two BLS files
#     (laucnty25.xlsx, laucntycur14.zip) must be saved by hand into data/raw/
#     because bls.gov blocks scripts.
# source("R/collect_ses.R")

# 1. ETL: writes data/clean_data.rds, app/clean_data.rds and app/county_shapes.rds
source("R/etl.R")

# 2. Paper (PDF)
rmarkdown::render("paper/eda_paper.Rmd")

# 3. Slides (HTML), from the terminal:  quarto render slides/slides.qmd

# 4. Dashboard
shiny::runApp("app")
```



