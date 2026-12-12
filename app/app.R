# =============================================================================
# app.R — Interactive Shiny dashboard
# Socioeconomic Gradients in Chronic Disease
# Author: Sz-Tsun Hou STAT 440
#
# This folder is self-contained for deployment (shinyapps.io / Posit Connect
# Cloud): clean_data.rds and analysis.R are written here by R/etl.R.
# =============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(plotly)
  library(leaflet)
  library(DT)
  library(broom)
  library(sf)
})

source("analysis.R")

d        <- readRDS("clean_data.rds")
a        <- d$analysis                     # all 3,143 U.S. counties
ms       <- model_sample(a)
shapes   <- readRDS("county_shapes.rds")   # county polygons, built by R/etl.R

# Display names: Census name ("Champaign County, IL"); AltName is the PLACES
# short name, so a search for "Champaign, IL" also works
county_names <- a |>
  transmute(FIPS, lon, lat, TotalPopulation, Name = County,
            AltName = paste0(CountyName, ", ", StateAbbr))

fmt_value <- function(x, var) {
  out <- if (var == "MedianIncome") paste0("$", format(round(x), big.mark = ",", trim = TRUE))
         else if (var %in% c("SDI", "CDBI", "residual")) sprintf("%.2f", x)
         else sprintf("%.1f", x)
  ifelse(is.na(x), "—", out)
}

# ---- Choices ----------------------------------------------------------------
outcome_choices <- c(
  "Chronic Disease Burden Index" = "CDBI",
  "Diabetes (%)"                 = "DIABETES",
  "Obesity (%)"                  = "OBESITY",
  "Coronary heart disease (%)"   = "CHD",
  "High blood pressure (%)"      = "BPHIGH",
  "Stroke (%)"                   = "STROKE",
  "COPD (%)"                     = "COPD",
  "Diagnosed depression (%)"     = "DEPRESSION",
  "Frequent mental distress (%)" = "MHLTH",
  "Food insecurity (%)"          = "FOODINSECU"
)
# Same choices, grouped for the menu. Depression in PLACES is *diagnosed*
# depression, so frequent mental distress (no diagnosis needed) is offered
# next to it; food insecurity is a health-related social need, not a disease
outcome_menu <- list(
  "Chronic disease" = outcome_choices[!outcome_choices %in% c("DEPRESSION", "MHLTH", "FOODINSECU")],
  "Mental health" = outcome_choices[outcome_choices %in% c("DEPRESSION", "MHLTH")],
  "Health-related social need" = outcome_choices["Food insecurity (%)"]
)
predictor_choices <- c(
  "Socioeconomic Disadvantage Index" = "SDI",
  "Poverty rate (%)"                 = "PovertyRate",
  "Median household income ($)"      = "MedianIncome",
  "Bachelor's degree (%)"            = "BachelorRate",
  "Uninsured rate (%)"               = "UninsuredRate",
  "Broadband access (%)"             = "BroadbandRate",
  "Age 65+ (%)"                      = "Age65Plus",
  "Unemployment rate 2025 (%)"       = "UnempRate2025"
)
# x-variables for the multivariable model (income enters on the log scale)
reg_choices <- c(
  "Poverty rate (%)"            = "PovertyRate",
  "Median income (log)"         = "logIncome",
  "Bachelor's degree (%)"       = "BachelorRate",
  "Uninsured rate (%)"          = "UninsuredRate",
  "Broadband access (%)"        = "BroadbandRate",
  "Age 65+ (%)"                 = "Age65Plus",
  "Unemployment rate 2025 (%)"  = "UnempRate2025",
  "Socioeconomic Disadvantage Index" = "SDI"
)
group_choices <- c("Metro status" = "MetroStatus",
                   "Census region" = "CensusRegion",
                   "Income quintile" = "IncomeQuintile")
lab <- function(v) {
  all <- c(outcome_choices, predictor_choices)
  names(all)[match(v, all)]
}

pop_range <- range(a$TotalPopulation, na.rm = TRUE)

# Pre-computed results shared with the paper and slides
metro_fit <- fit_metro_models(a)
food_fit  <- food_models(a, "DIABETES")
dev_fit   <- deviance_model(a)

# ---- UI ---------------------------------------------------------------------
filters_sidebar <- sidebar(
  width = 290,
  title = "Filters",
  selectInput("outcome", "Health outcome", outcome_menu, selected = "DIABETES"),
  selectInput("predictor", "Socioeconomic factor", predictor_choices,
              selected = "PovertyRate"),
  helpText("Health outcome = what is measured in each county (y).",
           "Socioeconomic factor = the county condition it is compared with (x).",
           "Every tab uses both."),
  checkboxGroupInput("metro", "Metro status",
                     choices = levels(a$MetroStatus),
                     selected = levels(a$MetroStatus)),
  radioButtons("region", "Census region",
               choices = c("All", levels(a$CensusRegion)), selected = "All",
               inline = TRUE),
  sliderInput("pop", "County population, log10 (4 = 10k, 6 = 1M)",
              min = floor(log10(pop_range[1])), max = ceiling(log10(pop_range[2])),
              value = c(floor(log10(pop_range[1])), ceiling(log10(pop_range[2]))),
              step = 0.1),
  helpText(textOutput("n_selected", inline = TRUE))
)

ui <- page_navbar(
  navbar_options = navbar_options(bg = "#1f3b57"),
  theme = bs_theme(version = 5, primary = "#0072B2",
                   base_font = font_collection("Lato", "Helvetica", "Arial", "sans-serif")),
  sidebar = filters_sidebar,
  fillable = FALSE,

  # ---------------- Overview ----------------
  nav_panel(
    "Overview",
    layout_column_wrap(
      width = 1/4,
      # Every card answers a question about the outcome (y) and the
      # socioeconomic factor (x) chosen in the sidebar
      value_box("Counties analysed", textOutput("vb_n"),
                p(textOutput("vb_n_sub", inline = TRUE))),
      value_box(textOutput("vb_r_title", inline = TRUE), textOutput("vb_r"),
                p(textOutput("vb_r_sub", inline = TRUE))),
      value_box(textOutput("vb_gap_title", inline = TRUE), textOutput("vb_gap"),
                p(textOutput("vb_gap_sub", inline = TRUE))),
      value_box(textOutput("vb_rural_title", inline = TRUE), textOutput("vb_rural"),
                p("non-metro minus metro mean, before controls"))
    ),
    card(
      card_header("Selected outcome by group"),
      layout_columns(
        col_widths = c(8, 4),
        plotlyOutput("overview_bar", height = "320px"),
        div(radioButtons("overview_group", "Group by", group_choices,
                         selected = "IncomeQuintile"),
            uiOutput("overview_summary"))
      )
    )
  ),

  # ---------------- Map ----------------
  nav_panel(
    "Map",
    layout_columns(
      col_widths = c(9, 3),
      card(
        full_screen = TRUE,
        card_header(textOutput("map_title", inline = TRUE)),
        leafletOutput("map", height = "620px"),
        card_footer(class = "small text-muted",
          "Click a county for its profile. Grey = no value on this layer: filtered out by the sidebar,",
          "or not published for that county (e.g. no PLACES estimates for Kentucky and Pennsylvania).",
          "Alaska, Hawaii and Connecticut's planning regions are shown as dots.",
          "Colour classes are quintiles of the counties shown.")
      ),
      card(
        card_header("Map controls"),
        radioButtons("map_var", "Colour counties by",
                     c("Health outcome (sidebar)" = "outcome",
                       "Socioeconomic factor (sidebar)" = "predictor",
                       "Residual: beat / miss the odds" = "residual")),
        textInput("county_search", "Find a county",
                  placeholder = "e.g. Champaign County, IL"),
        uiOutput("search_result"),
        hr(),
        uiOutput("county_profile")
      )
    )
  ),

  # ---------------- Data Explorer ----------------
  nav_panel(
    "Data Explorer",
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("Relationship: outcome vs. factor"),
        plotlyOutput("scatter", height = "380px"),
        uiOutput("scatter_summary")
      ),
      card(
        card_header("Distribution by group"),
        radioButtons("box_group", NULL, group_choices, inline = TRUE),
        plotlyOutput("boxplot", height = "320px"),
        uiOutput("box_summary")
      )
    ),
    card(
      card_header("County data table (searchable)"),
      DTOutput("data_table")
    )
  ),

  # ---------------- Results ----------------
  nav_panel(
    "Results / Findings",
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Finding 1 · Rural gaps shrink or reverse once socioeconomic conditions are held fixed"),
        plotlyOutput("rural_plot", height = "340px"),
        p(class = "small text-muted",
          "Non-metro minus metro difference in prevalence (percentage points, 95% CI).",
          "Grey: no controls. Orange: + poverty, income, education, insurance, broadband and age. Blue: + Census division.",
          "Confidence intervals use state-clustered standard errors.",
          "Rural location may itself shape income and education, so this shows that the rural and socioeconomic gaps overlap, not that place has no effect.")
      ),
      card(
        card_header("Finding 2 · Food insecurity and poverty overlap in explaining diabetes"),
        plotlyOutput("food_plot", height = "340px"),
        p(class = "small text-muted",
          sprintf("n = %d counties with social-needs data. R² rises from %.2f to %.2f.",
                  food_fit$n, food_fit$r2[1], food_fit$r2[2]),
          "Both measures are PLACES estimates built from overlapping county data, so this shows overlap, not a proven pathway.")
      )
    ),
    card(
      card_header(textOutput("reg_title", inline = TRUE)),
      p(class = "small text-muted",
        "Multiple linear regression: y = the health outcome selected in the sidebar (one at a time); x = the socioeconomic factors you pick below (any number). Fitted on the filtered counties. Each coefficient is the association of that factor with the outcome, holding the other selected factors constant (not a causal effect). The default set is the paper's main specification. Standardised coefficients put factors on one scale, but when their confidence intervals overlap the data do not rank them."),
      layout_columns(
        col_widths = c(8, 4),
        selectizeInput("reg_x", "Socioeconomic factors (x, choose one or more)",
                       reg_choices, selected = ses_controls, multiple = TRUE,
                       width = "100%",
                       options = list(plugins = list("remove_button"))),
        checkboxGroupInput("reg_ctrl", "Also control for",
                           c("Metro status" = "MetroStatus",
                             "Census division (fixed effects)" = "CensusDivision"),
                           selected = c("MetroStatus", "CensusDivision"))
      ),
      uiOutput("reg_note"),
      DTOutput("reg_table")
    ),
    card(
      card_header("Finding 3 · Counties that beat, or miss, their odds"),
      p("Residual from a model of disease burden on disadvantage, age, metro status and Census division.",
        "Negative = healthier than predicted. Several of the worst-performing counties are in the northern Great Plains.",
        "PLACES's model includes race/ethnicity, which this model does not, and the most extreme counties are small (see Population), so treat them as leads rather than confirmed outliers."),
      DTOutput("deviance_table")
    )
  ),

  # ---------------- About ----------------
  nav_panel(
    "About the Project",
    card(
      card_header("Data"),
      tags$ul(
        tags$li(strong("CDC PLACES: County Data (GIS Friendly Format), 2025 release"),
                ". Model-based, age-adjusted prevalence estimates from BRFSS 2022–2023. ",
                a("catalog.data.gov",
                  href = "https://catalog.data.gov/dataset/places-county-data-gis-friendly-format-2025-release-ddbcc",
                  target = "_blank")),
        tags$li(strong("County socioeconomic data"), ": downloaded for every U.S. county by R/collect_ses.R, directly from the agencies' bulk files: ",
                a("U.S. Census Bureau", href = "https://www2.census.gov/programs-surveys/", target = "_blank"),
                " (ACS 2020–2024 5-year summary file; SAIPE 2024 poverty; SAHIE 2024 uninsured rate; Population Estimates V2025), ",
                a("BLS Local Area Unemployment Statistics", href = "https://www.bls.gov/lau/", target = "_blank"),
                " (2025 annual average, May 2026), ",
                a("NOAA nClimDiv", href = "https://www.ncei.noaa.gov/pub/data/cirs/climdiv/", target = "_blank"),
                " climate normals, and the OMB 2023 metro/micro delineation. Nothing was typed in by hand;",
                " the table of source files (URL, download date, MD5) is below.")
      ),
      p("Kentucky and Pennsylvania have no 2023-BRFSS estimates; social-needs measures are missing for nine further states.",
        "Results describe associations between counties, not individuals.",
        "PLACES estimates are model-based: CDC's model uses county poverty and individual age, sex, race/ethnicity and education, so part of every socioeconomic gradient shown here is built into the estimates.")
    ),
    card(
      card_header("Methods"),
      tags$ul(
        tags$li("ETL in R/etl.R: parsing, FIPS standardisation, and automated data-quality checks (all passed; see below)."),
        tags$li("Socioeconomic Disadvantage Index = first principal component of poverty, log income, bachelor's, uninsured and broadband rates."),
        tags$li("Chronic Disease Burden Index = mean z-score of six chronic conditions, standardised against all 3,143 U.S. counties."),
        tags$li(sprintf("Model sample: %s counties with chronic-disease estimates, complete socioeconomic data and at least 1,000 residents (smaller counties have unstable PLACES estimates).", format(nrow(ms), big.mark = ","))),
        tags$li("Nested OLS models with Census-division fixed effects; random-forest importance; residual analysis."),
        tags$li("Inference uses standard errors clustered by state, because model residuals are spatially clustered (Moran's I, see paper)."),
        tags$li("Robustness: the headline estimates are re-fitted with the smallest counties put back, for the contiguous U.S. only, with counties weighted by population, and with each Census region left out in turn (see paper).")
      )
    ),
    card(
      card_header("Data-quality checks"),
      DTOutput("checks_table"),
      p(class = "small text-muted mt-2",
        "Values the agencies do not publish (e.g. suppressed small-county estimates) are left missing, never imputed:"),
      DTOutput("missing_table")
    ),
    card(
      card_header("Source files"),
      DTOutput("sources_table")
    ),
    card(
      card_header("Data dictionary"),
      DTOutput("dict_table")
    ),
    card(
      card_header("Author"),
      p("Sz-Tsun Hou/MS Statistics, University of Illinois Urbana-Champaign/STAT 440 Final Portfolio"),
      p("Companion products: Quarto slides and R Markdown EDA paper")
    )
  )
)

# ---- Server -----------------------------------------------------------------
server <- function(input, output, session) {

  # Filtered study counties
  filtered <- reactive({
    out <- a |>
      filter(MetroStatus %in% input$metro,
             between(log10(TotalPopulation), input$pop[1], input$pop[2]))
    if (input$region != "All") out <- filter(out, CensusRegion == input$region)
    out
  })
  # Filtered rows with both selected variables available
  xy <- reactive({
    filtered() |>
      filter(!is.na(.data[[input$outcome]]), !is.na(.data[[input$predictor]]))
  })

  output$n_selected <- renderText(
    sprintf("%d counties selected (%d with both variables)",
            nrow(filtered()), nrow(xy())))

  # ---------- Overview ----------
  # Value boxes follow the sidebar filters (model sample within the selection)
  # Model-sample counties in the selection with both chosen variables
  vb_data <- reactive({
    filtered() |> filter(InModel, !is.na(.data[[input$outcome]]),
                         !is.na(.data[[input$predictor]]))
  })
  short_lab <- function(v) sub(" \\(.*\\)$", "", lab(v))    # drop "(%)" etc.
  y_level <- function(x) if (input$outcome == "CDBI") sprintf("%.2f", x) else sprintf("%.1f%%", x)
  y_diff  <- function(x) if (input$outcome == "CDBI") sprintf("%+.2f index pts", x) else sprintf("%+.1f pts", x)

  output$vb_n <- renderText(nrow(vb_data()))
  output$vb_n_sub <- renderText(sprintf("model sample with both variables (excl. counties < 1,000 pop. or with missing data), of %d selected · %d U.S. counties in total",
                                        nrow(filtered()), nrow(a)))

  # 1. Correlation between the chosen factor and outcome
  output$vb_r_title <- renderText(sprintf("%s vs %s", short_lab(input$predictor),
                                          tolower(short_lab(input$outcome))))
  vb_cor <- reactive({
    s <- vb_data()
    if (nrow(s) < 10) return(NA_real_)
    cor(s[[input$predictor]], s[[input$outcome]])
  })
  output$vb_r <- renderText(if (is.na(vb_cor())) "—" else sprintf("r = %.2f", vb_cor()))
  output$vb_r_sub <- renderText({
    r <- vb_cor()
    if (is.na(r)) return("too few counties selected")
    strength <- as.character(cut(abs(r), c(-Inf, .1, .3, .5, .7, Inf),
                                 c("no", "weak", "moderate", "strong", "very strong")))
    sprintf("%s %s association across counties",
            strength, if (r > 0) "positive" else "negative")
  })

  # 2. Outcome in counties with the lowest vs highest fifth of the factor
  output$vb_gap_title <- renderText(sprintf("%s by %s", short_lab(input$outcome),
                                            tolower(short_lab(input$predictor))))
  output$vb_gap <- renderText({
    s <- vb_data()
    if (nrow(s) < 10) return("—")
    q <- dplyr::ntile(s[[input$predictor]], 5)
    sprintf("%s vs %s", y_level(mean(s[[input$outcome]][q == 1])),
            y_level(mean(s[[input$outcome]][q == 5])))
  })
  output$vb_gap_sub <- renderText(sprintf("counties in the lowest vs highest fifth of %s",
                                          tolower(short_lab(input$predictor))))

  # 3. Raw rural-urban gap in the outcome (Results tab shows it after controls)
  output$vb_rural_title <- renderText(sprintf("%s: rural gap", short_lab(input$outcome)))
  output$vb_rural <- renderText({
    s <- vb_data()
    m <- tapply(s[[input$outcome]], s$MetroStatus, mean)
    if (anyNA(m[c("Metropolitan", "Nonmetropolitan")])) return("— (select both)")
    y_diff(m[["Nonmetropolitan"]] - m[["Metropolitan"]])
  })

  # Do the group means differ? A plain ANOVA treats neighbouring counties as
  # independent; this Wald test uses the paper's state-clustered errors
  # (HC1 when fewer than 20 states are selected)
  group_test <- function(y, g, cluster) {
    fit <- lm(y ~ g)
    V <- if (length(unique(cluster)) >= 20)
      sandwich::vcovCL(fit, cluster = cluster, type = "HC1") else
      sandwich::vcovHC(fit, type = "HC1")
    lmtest::waldtest(fit, . ~ 1, vcov = V, test = "F")[2, "Pr(>F)"]
  }

  group_summary <- function(df, group, y) {
    df |> filter(!is.na(.data[[y]])) |>
      group_by(group = .data[[group]]) |>
      summarise(mean = mean(.data[[y]]), sd = sd(.data[[y]]), n = n(),
                .groups = "drop")
  }

  output$overview_bar <- renderPlotly({
    s <- group_summary(filtered(), input$overview_group, input$outcome)
    req(nrow(s) > 0)
    p <- ggplot(s, aes(group, mean, fill = group,
                       text = sprintf("%s<br>Mean: %.2f<br>n = %d", group, mean, n))) +
      geom_col(show.legend = FALSE) +
      scale_fill_brewer(palette = "Set2") +
      labs(x = NULL, y = lab(input$outcome)) +
      theme_portfolio(11)
    ggplotly(p, tooltip = "text") |> layout(showlegend = FALSE)
  })

  output$overview_summary <- renderUI({
    s <- group_summary(filtered(), input$overview_group, input$outcome)
    req(nrow(s) > 1)
    hi <- s[which.max(s$mean), ]; lo <- s[which.min(s$mean), ]
    tagList(
      p(strong(lab(input$outcome))),
      p(sprintf("Highest: %s (%.2f)", hi$group, hi$mean)),
      p(sprintf("Lowest: %s (%.2f)", lo$group, lo$mean)),
      # a percentage is meaningless for the z-score index (means near or below 0)
      p(if (input$outcome == "CDBI" || lo$mean <= 0)
          sprintf("Gap: %.2f index points", hi$mean - lo$mean)
        else sprintf("Gap: %.2f (%.0f%% of the lowest group)",
                     hi$mean - lo$mean, 100 * (hi$mean - lo$mean) / lo$mean))
    )
  })

  # ---------- Explorer: scatter ----------
  output$scatter <- renderPlotly({
    df <- xy(); req(nrow(df) > 2)
    p <- ggplot(df, aes(.data[[input$predictor]], .data[[input$outcome]])) +
      # `text` is a plotly tooltip aesthetic that ggplot2 does not know about
      suppressWarnings(
        geom_point(aes(colour = MetroStatus,
                       text = sprintf("%s<br>%s: %s<br>%s: %s", County,
                                      lab(input$predictor),
                                      format(round(.data[[input$predictor]], 2), big.mark = ","),
                                      lab(input$outcome),
                                      round(.data[[input$outcome]], 2))),
                   alpha = 0.6, size = 1.6)) +
      geom_smooth(method = "lm", formula = y ~ x, colour = "grey20",
                  linewidth = 0.7, se = TRUE) +
      scale_colour_manual(values = metro_colors, name = NULL) +
      labs(x = lab(input$predictor), y = lab(input$outcome)) +
      theme_portfolio(11)
    ggplotly(p, tooltip = "text") |>
      layout(legend = list(orientation = "h", y = -0.2))
  })

  output$scatter_summary <- renderUI({
    df <- xy(); req(nrow(df) > 2)
    x <- df[[input$predictor]]; y <- df[[input$outcome]]
    fit <- lm(y ~ x)
    tc  <- tidy_cl(fit, df$StateAbbr)     # same inference as the paper
    r <- cor(x, y)
    strength <- cut(abs(r), c(-Inf, .1, .3, .5, .7, Inf),
                    c("no", "a weak", "a moderate", "a strong", "a very strong"))
    sd_change <- coef(fit)[2] * sd(x)
    div(class = "alert alert-light mb-0",
        HTML(sprintf(
          "Across <b>%d counties</b>, %s shows <b>%s %s association</b> with %s (r = %.2f, R² = %.2f).
           A one-SD increase in %s is associated with a <b>%+.2f</b> change in %s (p %s; standard errors %s).",
          nrow(df), lab(input$predictor), strength,
          ifelse(r > 0, "positive", "negative"), tolower(lab(input$outcome)),
          r, r^2, tolower(lab(input$predictor)), sd_change,
          tolower(lab(input$outcome)),
          ifelse(tc$p.value[2] < 0.001, "< 0.001", sprintf("= %.3f", tc$p.value[2])),
          attr(tc, "se_type"))))
  })

  # ---------- Explorer: boxplot ----------
  output$boxplot <- renderPlotly({
    df <- filtered() |> filter(!is.na(.data[[input$outcome]]))
    req(nrow(df) > 2)
    p <- ggplot(df, aes(.data[[input$box_group]], .data[[input$outcome]],
                        fill = .data[[input$box_group]])) +
      geom_boxplot(alpha = 0.75, outlier.size = 0.8) +
      scale_fill_brewer(palette = "Set2", guide = "none") +
      labs(x = NULL, y = lab(input$outcome)) +
      theme_portfolio(11) +
      theme(axis.text.x = element_text(angle = 20, hjust = 1))
    ggplotly(p) |> layout(showlegend = FALSE)
  })

  output$box_summary <- renderUI({
    df <- filtered() |> filter(!is.na(.data[[input$outcome]]))
    g  <- df[[input$box_group]] |> droplevels()
    req(nlevels(g) > 1)
    aov_p <- group_test(df[[input$outcome]], g, df$StateAbbr)
    s <- group_summary(df, input$box_group, input$outcome)
    div(class = "small",
        HTML(paste0(
          paste(sprintf("<b>%s</b>: median %.2f", s$group,
                        tapply(df[[input$outcome]], g, median)[as.character(s$group)]),
                collapse = " · "),
          sprintf("<br>Test of equal group means (state-clustered, as in the paper): groups %s (p %s).",
                  ifelse(aov_p < 0.05, "<b>differ</b>", "do not differ significantly"),
                  ifelse(aov_p < 0.001, "< 0.001", sprintf("= %.3f", aov_p))))))
  })

  # ---------- Map ----------
  # Values to colour by, keyed by FIPS, for the current controls and filters
  map_values <- reactive({
    if (input$map_var == "residual") {
      # unname(): resid() returns a named vector, which leaflet would receive
      # as a JSON object instead of an array (all polygons render black)
      dev_fit$data |> semi_join(filtered(), by = "FIPS") |>
        transmute(FIPS, value = unname(residual))
    } else {
      v <- if (input$map_var == "predictor") input$predictor else input$outcome
      filtered() |> transmute(FIPS, value = .data[[v]]) |> filter(!is.na(value))
    }
  })
  map_var_name <- reactive(switch(input$map_var,
                                  outcome = input$outcome,
                                  predictor = input$predictor,
                                  residual = "residual"))
  map_var_label <- reactive(switch(input$map_var,
                                   residual = "Residual disease burden",
                                   lab(map_var_name())))

  output$map_title <- renderText(
    sprintf("%s · %d counties shown", map_var_label(), nrow(map_values())))

  output$map <- renderLeaflet({
    # Esri grey canvas: CARTO basemaps now require an API key
    leaflet(options = leafletOptions(minZoom = 3)) |>
      addProviderTiles(providers$Esri.WorldGrayCanvas) |>
      setView(lng = -96, lat = 38.5, zoom = 4)
  })

  # The map only exists once its tab has been opened; proxy updates sent
  # earlier are dropped, so wait until the browser reports a zoom level.
  # (A reactiveVal set to the same value does not re-trigger observers.)
  map_ready <- reactiveVal(FALSE)
  observeEvent(input$map_zoom, map_ready(TRUE))

  observe({
    req(map_ready())
    vals <- map_values()
    var  <- map_var_name()
    proxy <- leafletProxy("map") |> clearGroup("counties") |>
      clearGroup("points") |> removeControl("legend")
    req(nrow(vals) > 0)

    if (var == "residual") {
      # cap the scale at the 95th percentile of |residual| so typical counties
      # are not washed out by a few extremes; capped values get the end colour
      lim <- unname(round(quantile(abs(vals$value), 0.95), 1))
      pal <- colorNumeric(c("#0072B2", "#F2F2F2", "#D55E00"), c(-lim, lim))
      vals$colour_value <- pmax(pmin(vals$value, lim), -lim)
      legend_vals  <- c(-lim, lim)
      legend_title <- sprintf("Residual burden<br>blue = healthier<br>than predicted<br>(capped at &plusmn;%.1f)", lim)
    } else {
      br  <- unique(quantile(vals$value, seq(0, 1, 0.2)))
      ramp <- if (input$map_var == "outcome") "YlOrRd" else "PuBu"
      pal <- if (length(br) >= 3)
        colorBin(ramp, domain = vals$value, bins = br, pretty = FALSE) else
        colorNumeric(ramp, vals$value)
      vals$colour_value <- vals$value
      legend_vals  <- vals$value
      legend_title <- map_var_label()
    }

    shp <- shapes |> left_join(vals, by = "FIPS") |>
      left_join(county_names, by = "FIPS") |>
      mutate(fill  = ifelse(is.na(value), "#BDBDBD", pal(colour_value)),
             alpha = ifelse(is.na(value), 0.25, 0.85),
             tip   = ifelse(is.na(value), Name,
                            paste0(Name, ": ", fmt_value(value, var))))
    pts <- vals |> filter(!FIPS %in% shapes$FIPS) |>
      inner_join(county_names, by = "FIPS") |>
      mutate(tip = paste0(Name, ": ", fmt_value(value, var)))

    proxy |>
      addPolygons(data = shp, group = "counties", layerId = ~FIPS,
                  fillColor = ~fill, fillOpacity = ~alpha,
                  color = "white", weight = 0.3, label = ~tip,
                  highlightOptions = highlightOptions(weight = 2, color = "#333333",
                                                      bringToFront = TRUE)) |>
      addLegend("bottomright", pal = pal, values = legend_vals,
                title = legend_title, opacity = 0.9, layerId = "legend",
                labFormat = if (var == "MedianIncome")
                  labelFormat(prefix = "$", big.mark = ",", digits = 0) else
                  labelFormat(digits = 2))
    # AK/HI/CT as dots; addCircleMarkers() errors on an empty data frame
    if (nrow(pts) > 0)
      proxy |>
        addCircleMarkers(data = pts, group = "points", layerId = ~FIPS,
                         lng = ~lon, lat = ~lat, radius = 5, stroke = TRUE,
                         color = "white", weight = 1, fillOpacity = 0.9,
                         fillColor = ~pal(colour_value), label = ~tip)
  })

  # Selected county (from a click or the search box)
  selected_fips <- reactiveVal(NULL)
  observeEvent(input$map_shape_click,  selected_fips(input$map_shape_click$id))
  observeEvent(input$map_marker_click, selected_fips(input$map_marker_click$id))

  # Outline the selected county; runs after the redraw (lower priority) so it stays on top
  observe(priority = -1, {
    req(map_ready())
    map_values()
    f <- selected_fips()
    proxy <- leafletProxy("map") |> clearGroup("highlight")
    req(f)
    if (f %in% shapes$FIPS) {
      proxy |> addPolylines(data = shapes[shapes$FIPS == f, ], group = "highlight",
                            color = "#111111", weight = 3, opacity = 1)
    } else {
      cn <- county_names[county_names$FIPS == f, ]
      proxy |> addCircles(lng = cn$lon, lat = cn$lat, radius = 15000,
                          group = "highlight", color = "#111111", weight = 3,
                          fill = FALSE)
    }
  })

  # County search over all counties, debounced while typing
  search_q <- debounce(reactive(trimws(input$county_search)), 400)
  search_hits <- reactive({
    q <- search_q()
    if (length(q) == 0 || nchar(q) < 3) return(NULL)
    # literal, case-insensitive match (a regex would crash on input like "(")
    ql <- tolower(q)
    county_names |> filter(grepl(ql, tolower(Name), fixed = TRUE) |
                             grepl(ql, tolower(AltName), fixed = TRUE))
  })
  observeEvent(search_hits(), {
    hit <- search_hits()
    if (is.null(hit) || nrow(hit) == 0) return()
    f <- hit$FIPS[1]
    selected_fips(f)
    if (f %in% shapes$FIPS) {
      bb <- sf::st_bbox(shapes[shapes$FIPS == f, ])
      leafletProxy("map") |>
        fitBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]],
                  options = list(maxZoom = 9))
    } else {
      leafletProxy("map") |> setView(hit$lon[1], hit$lat[1], zoom = 8)
    }
  })
  output$search_result <- renderUI({
    hit <- search_hits()
    if (is.null(hit)) return(NULL)
    if (nrow(hit) == 0) return(p(class = "text-danger small", "No matching county."))
    p(class = "small text-muted",
      if (nrow(hit) > 1) sprintf("Showing %s (+%d more matches; type more to narrow).",
                                 hit$Name[1], nrow(hit) - 1)
      else sprintf("Showing %s.", hit$Name[1]))
  })

  output$county_profile <- renderUI({
    f <- selected_fips()
    if (is.null(f)) return(p(class = "small text-muted",
                             "Click a county or search to see its profile."))
    cn  <- county_names[county_names$FIPS == f, ]
    row <- a[a$FIPS == f, ]
    y   <- input$outcome
    x   <- input$predictor
    pct_rank <- function(v, var) {
      if (is.na(v)) return("")
      sprintf(" (national percentile %.0f)", 100 * mean(a[[var]] <= v, na.rm = TRUE))
    }
    line <- function(label, value) tags$tr(tags$td(label), tags$td(tags$b(value)))
    res <- dev_fit$data$residual[dev_fit$data$FIPS == f]
    rows <- list(
      line("Population", format(cn$TotalPopulation, big.mark = ",")),
      line(lab(y), paste0(fmt_value(row[[y]], y), pct_rank(row[[y]], y))),
      line("Metro status", coalesce(as.character(row$MetroStatus), "—")),
      line("Census region", as.character(row$CensusRegion)),
      line(lab(x), paste0(fmt_value(row[[x]], x), pct_rank(row[[x]], x))),
      line("Disadvantage index (SDI)", fmt_value(row$SDI, "SDI")),
      line("Residual burden", if (length(res)) fmt_value(res, "residual") else "—"))
    why_out <- c(if (!row$HasHealthData) "no PLACES chronic-disease estimates for this state",
                 if (row$SmallPop) "fewer than 1,000 residents",
                 if (!row$CompleteSES) "a socioeconomic value is not published")
    tagList(
      h6(cn$Name),
      tags$table(class = "table table-sm small mb-1", tags$tbody(rows)),
      if (!row$InModel)
        p(class = "small text-muted",
          "Not in the model sample:", paste0(paste(why_out, collapse = "; "), "."))
    )
  })

  # ---------- Explorer: table ----------
  output$data_table <- renderDT({
    filtered() |>
      transmute(County, Region = CensusRegion, `Metro status` = MetroStatus,
                Population = TotalPopulation,
                `Median income` = MedianIncome, `Poverty %` = PovertyRate,
                `Bachelor's %` = BachelorRate, SDI = round(SDI, 2),
                `Diabetes %` = DIABETES, `Obesity %` = OBESITY, `CHD %` = CHD,
                `Depression %` = DEPRESSION, `Food insecurity %` = FOODINSECU,
                `In model sample` = InModel) |>
      datatable(rownames = FALSE, extensions = "Buttons",
                options = list(pageLength = 10, scrollX = TRUE, dom = "Bfrtip",
                               buttons = c("csv", "copy"))) |>
      formatCurrency("Median income", digits = 0) |>
      formatRound("Population", digits = 0)
  })

  # ---------- Results ----------
  output$rural_plot <- renderPlotly({
    df <- metro_fit |> filter(term == "Nonmetropolitan") |>
      mutate(outcome_label = factor(outcome_label,
                                    levels = outcome_labels[c("DIABETES", "OBESITY", "CHD", "DEPRESSION")]))
    p <- ggplot(df, aes(estimate, outcome_label, colour = model,
                        text = sprintf("%s<br>%s<br>%.2f [%.2f, %.2f]", outcome_label,
                                       model, estimate, conf.low, conf.high))) +
      geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
      geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = 0,
                    orientation = "y", position = position_dodge(width = 0.6)) +
      geom_point(position = position_dodge(width = 0.6), size = 2) +
      scale_colour_manual(values = c("#999999", "#E69F00", "#0072B2"), name = NULL) +
      labs(x = "Non-metro minus metro (pct. points)", y = NULL) +
      theme_portfolio(11)
    ggplotly(p, tooltip = "text") |>
      layout(legend = list(orientation = "h", y = -0.25))
  })

  output$food_plot <- renderPlotly({
    df <- food_fit$coefs |>
      filter(term %in% c("PovertyRate", "FOODINSECU", "BachelorRate", "LACKTRPT")) |>
      mutate(term = recode(term, PovertyRate = "Poverty rate", FOODINSECU = "Food insecurity",
                           BachelorRate = "Bachelor's degree", LACKTRPT = "Lack of transport"))
    p <- ggplot(df, aes(estimate, term, colour = model,
                        text = sprintf("%s<br>%s<br>%.3f [%.3f, %.3f]", term, model,
                                       estimate, conf.low, conf.high))) +
      geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
      geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = 0,
                    orientation = "y", position = position_dodge(width = 0.5)) +
      geom_point(position = position_dodge(width = 0.5), size = 2) +
      scale_colour_manual(values = c(`Without social needs` = "#999999",
                                     `With social needs` = "#D55E00"), name = NULL) +
      labs(x = "Change in diabetes % per 1-point increase", y = NULL) +
      theme_portfolio(11)
    ggplotly(p, tooltip = "text") |>
      layout(legend = list(orientation = "h", y = -0.25))
  })

  output$reg_title <- renderText(
    sprintf("Multivariable model: what predicts %s in the selected counties?",
            tolower(lab(input$outcome))))

  # SDI is built from poverty, income, education, insurance and broadband, so
  # putting it in with those components double-counts the same information
  output$reg_note <- renderUI({
    parts <- intersect(input$reg_x, c("PovertyRate", "logIncome", "BachelorRate",
                                      "UninsuredRate", "BroadbandRate"))
    if ("SDI" %in% input$reg_x && length(parts) > 0)
      p(class = "small text-danger",
        "Note: SDI is a combination of poverty, income, education, insurance and broadband.",
        "Using it together with those factors makes the coefficients unstable (multicollinearity);",
        "use SDI alone or its components instead.")
  })

  output$reg_table <- renderDT({
    xs <- input$reg_x
    validate(need(length(xs) > 0, "Choose at least one socioeconomic factor (x)."),
             need(input$outcome %in% names(a), "Choose a health outcome."))
    ctrl <- input$reg_ctrl
    df <- filtered() |> filter(InModel) |>
      select(all_of(unique(c(input$outcome, xs))), MetroStatus,
             CensusDivision, StateAbbr) |>
      na.omit() |> droplevels()
    validate(need(nrow(df) > length(xs) + 30,
                  "Select more counties to fit the model (need more than 30 + number of factors)."))
    num <- unique(c(input$outcome, xs))
    df <- df |> mutate(across(all_of(num), ~ as.numeric(scale(.x))))
    # Default = the paper's main model (M2): metro status + division fixed effects
    rhs <- c(xs,
             if ("MetroStatus" %in% ctrl && nlevels(df$MetroStatus) > 1) "MetroStatus",
             if ("CensusDivision" %in% ctrl && nlevels(df$CensusDivision) > 1) "CensusDivision")
    fit <- lm(reformulate(rhs, input$outcome), df)
    validate(need(!anyNA(coef(fit)),
                  "Some factors are perfectly collinear in this selection; remove one."))
    tc  <- tidy_cl(fit, df$StateAbbr)
    x_lab <- setNames(names(reg_choices), reg_choices)
    tc |>
      filter(term != "(Intercept)", !startsWith(term, "CensusDivision")) |>
      mutate(term = coalesce(x_lab[term], sub("MetroStatus", "Metro: ", term))) |>
      transmute(Predictor = term, `Std. coefficient` = estimate,
                `95% CI low` = conf.low, `95% CI high` = conf.high,
                `p-value` = p.value) |>
      arrange(desc(abs(`Std. coefficient`))) |>
      datatable(rownames = FALSE,
                caption = sprintf("n = %d counties · R² = %.2f · division fixed effects %s · standard errors %s",
                                  nrow(df), glance(fit)$r.squared,
                                  if ("CensusDivision" %in% rhs) "included (not shown)" else if ("CensusDivision" %in% ctrl) "not needed (one division)" else "not included",
                                  attr(tc, "se_type")),
                options = list(dom = "t", pageLength = 20)) |>
      formatRound(2:4, 3) |>
      formatSignif(5, 3) |>
      formatStyle("Std. coefficient",
                  color = styleInterval(0, c("#0072B2", "#D55E00")),
                  fontWeight = "bold")
  })

  output$deviance_table <- renderDT({
    dev_fit$data |>
      semi_join(filtered(), by = "FIPS") |>
      transmute(County, `Metro status` = MetroStatus, Population = TotalPopulation,
                SDI = round(SDI, 2), `Observed burden` = round(CDBI, 2),
                `Expected burden` = round(expected, 2), Residual = round(residual, 2)) |>
      arrange(Residual) |>
      datatable(rownames = FALSE, options = list(pageLength = 8, order = list(list(6, "asc")))) |>
      formatRound("Population", digits = 0) |>
      formatStyle("Residual",
                  background = styleInterval(c(-0.5, 0.5),
                                             c("#cfe3f2", "white", "#f6d3bf")))
  })

  # ---------- About ----------
  output$checks_table <- renderDT(
    datatable(d$quality_checks, rownames = FALSE, options = list(dom = "t")))
  output$missing_table <- renderDT(
    datatable(d$missing_log, rownames = FALSE, options = list(dom = "t", scrollX = TRUE)))
  output$sources_table <- renderDT(
    d$sources |> mutate(file = basename(file)) |>
      datatable(rownames = FALSE, options = list(pageLength = 6, scrollX = TRUE)))
  output$dict_table <- renderDT(
    datatable(d$dictionary, rownames = FALSE, options = list(pageLength = 8)))
}

shinyApp(ui, server)
