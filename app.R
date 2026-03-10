## HEADER -----------------------------------------------------
##  R file METADATA
##  algorithm name          brb_hearts / app.R
##  project:                BNR
##  analysts:               Kern Rocke
##  date first created      04-MAR-2026
## 	date last modified      08-MAR-2026
##  algorithm task          Create a Dashboard for Barbados HEARTS Programme
##  status                  Completed
##  objective               To have a dashboard for HEARTS programme meeting the PAHO/WHO standards
##  methods                 See dashboard for methods used for the dashboard



library(shiny)
library(shinydashboard)
library(shinyWidgets)
library(dplyr)
library(ggplot2)
library(lubridate)
library(scales)
library(DT)
library(tidyr)
library(readr)
library(sf)
library(leaflet)
library(viridis)
library(httr)


# ── Load credentials from environment variables ────────────────────────────────
# Credentials are defined in the .Renviron file (see .Renviron in this project).
# Each user is a pair of environment variables:
#
#   HEARTS_USER_1="admin"
#   HEARTS_PASS_1="cvd001!"
#
# Add more users by incrementing the index (HEARTS_USER_2, HEARTS_PASS_2, …).
# Never commit .Renviron to version control.

local_renviron <- file.path(getwd(), ".Renviron")
if (file.exists(local_renviron)) {
  readRenviron(local_renviron)
} else {
  stop(".Renviron file not found in the app directory: ", getwd())
}

load_env_credentials <- function() {
  users  <- character(0)
  passes <- character(0)
  i <- 1
  repeat {
    u <- Sys.getenv(paste0("HEARTS_USER_", i), unset = NA)
    p <- Sys.getenv(paste0("HEARTS_PASS_", i), unset = NA)
    if (is.na(u) || u == "") break
    users  <- c(users,  u)
    passes <- c(passes, p)
    i <- i + 1
  }
  if (length(users) == 0) {
    stop(
      "No credentials found in environment variables.\n",
      "Set HEARTS_USER_1 and HEARTS_PASS_1 in .Renviron and restart R."
    )
  }
  data.frame(username = users, password = passes, stringsAsFactors = FALSE)
}

app_credentials <- load_env_credentials()

# ── Login page CSS ─────────────────────────────────────────────────────────────
login_css <- "
  html, body {
    height: 100%;
    margin: 0;
    padding: 0;
  }
  body.login-page {
    background: linear-gradient(135deg, #2D0A0A 0%, #5C1515 50%, #8B1A1A 100%) !important;
    min-height: 100vh;
    margin: 0;
    padding: 0;
  }
  body.login-page .container-fluid {
    margin: 0;
    padding: 0;
    width: 100%;
    height: 100%;
  }
  .login-wrapper {
    position: fixed;
    top: 0; left: 0; right: 0; bottom: 0;
    display: flex;
    align-items: center;
    justify-content: center;
    font-family: 'Inter', 'Segoe UI', Tahoma, sans-serif;
  }
  .login-card {
    background: #FFFFFF;
    border-radius: 12px;
    box-shadow: 0 24px 64px rgba(0,0,0,0.45);
    padding: 40px 44px 36px 44px;
    width: 100%;
    max-width: 420px;
  }
  .login-flag-row {
    display: flex;
    align-items: center;
    justify-content: center;
    margin-bottom: 14px;
  }
  .login-flag-row img {
    height: 52px;
    width: auto;
    border-radius: 4px;
    box-shadow: 0 2px 8px rgba(0,0,0,0.18);
  }
  .login-logo-row {
    display: flex;
    align-items: center;
    justify-content: center;
    gap: 14px;
    margin-bottom: 10px;
  }
  .login-hearts-badge {
    background: linear-gradient(135deg, #C8102E 0%, #8B1A1A 100%);
    color: #fff;
    font-size: 20px;
    font-weight: 800;
    letter-spacing: 2px;
    padding: 6px 16px;
    border-radius: 5px;
  }
  .login-title {
    text-align: center;
    font-size: 18px;
    font-weight: 700;
    color: #2D0A0A;
    margin-bottom: 4px;
  }
  .login-subtitle {
    text-align: center;
    font-size: 12px;
    color: #B08080;
    margin-bottom: 28px;
  }
  .login-label {
    font-size: 12px;
    font-weight: 600;
    text-transform: uppercase;
    letter-spacing: 0.7px;
    color: #7A2020;
    margin-bottom: 5px;
    display: block;
  }
  .login-input {
    width: 100%;
    padding: 10px 14px;
    border: 1.5px solid #E0CECE;
    border-radius: 5px;
    font-size: 14px;
    color: #2D0A0A;
    background: #FFFAFA;
    margin-bottom: 18px;
    outline: none;
    box-sizing: border-box;
    transition: border-color 0.2s;
  }
  .login-input:focus { border-color: #C8102E; box-shadow: 0 0 0 3px rgba(200,16,46,0.12); }
  .login-btn {
    width: 100%;
    padding: 11px;
    background: linear-gradient(135deg, #C8102E 0%, #8B1A1A 100%);
    color: #fff;
    border: none;
    border-radius: 5px;
    font-size: 15px;
    font-weight: 700;
    letter-spacing: 0.5px;
    cursor: pointer;
    margin-top: 4px;
    transition: opacity 0.2s;
  }
  .login-btn:hover { opacity: 0.88; }
  .login-error {
    background: #FFF0F0;
    border: 1px solid #F0CECE;
    border-radius: 5px;
    color: #C8102E;
    font-size: 13px;
    padding: 9px 14px;
    margin-bottom: 16px;
    text-align: center;
  }
  .login-footer {
    text-align: center;
    font-size: 11px;
    color: #C0A0A0;
    margin-top: 22px;
  }
  .login-divider {
    border: none;
    border-top: 1px solid #F0E0E0;
    margin: 0 0 24px 0;
  }
"

# ── Load & prepare data ────────────────────────────────────────────────────────
# Read ALL columns as character first to avoid R guessing formats incorrectly,
# then parse dates explicitly with lubridate (matches working reference app).
df_raw <- read_csv(
  "data/BRB_HTN_2023-2025.csv",
  na       = c("", "NA", "NULL"),
  col_types = cols(
    patient_id              = col_character(),
    encounter_id            = col_character(),
    nrn                     = col_character(),
    visit_month             = col_character(),
    times_seen              = col_integer(),
    gender                  = col_character(),
    birth_date              = col_character(),
    parish                  = col_character(),
    last_visited_polyclinic = col_character(),
    last_visited_date       = col_character(),
    clinic_name             = col_character(),
    visit_reason            = col_character(),
    bp_encounter_id         = col_character(),
    most_recent_bp_date     = col_character(),
    most_recent_systoic     = col_double(),
    most_recent_diasystoic  = col_double(),
    htn_controlled          = col_integer(),
    diasystoic_controlled   = col_integer(),
    systolic_controlled     = col_integer()
  )
)

# 5-year age-band labels (0-4, 5-9, … 90-94, 95+)
age5_breaks <- c(seq(0, 95, 5), Inf)
age5_labels <- c(paste0(seq(0, 90, 5), "–", seq(4, 94, 5)), "95+")

df <- df_raw %>%
  mutate(
    # Parse dates: handle both "YYYY-MM-DD" and "DD/MM/YYYY" formats
    visit_month = if_else(grepl("/", visit_month),
                          dmy(visit_month,  quiet = TRUE),
                          ymd(visit_month,  quiet = TRUE)),
    birth_date  = if_else(grepl("/", birth_date),
                          dmy(birth_date,   quiet = TRUE),
                          ymd(birth_date,   quiet = TRUE)),
    visit_year    = year(visit_month),
    visit_mon_num = month(visit_month),
    # Age at time of visit: use last day of visit_month as reference date
    # (lubridate interval method — same as working reference app)
    age        = floor(interval(birth_date,
                                as.Date(paste0(format(visit_month, "%Y-%m"),
                                               "-01")) + months(1) - days(1))
                       / years(1)),
    age_group5 = cut(age,
                     breaks = age5_breaks,
                     labels = age5_labels,
                     right  = FALSE),
    htn_controlled = as.integer(htn_controlled),
    # ── Remove erroneous BP readings ──
    # Plausible ranges: systolic 70–300 mmHg, diastolic 40–140 mmHg
    most_recent_systoic    = if_else(
      !is.na(most_recent_systoic) &
        (most_recent_systoic < 70 | most_recent_systoic > 300),
      NA_real_, most_recent_systoic),
    most_recent_diasystoic = if_else(
      !is.na(most_recent_diasystoic) &
        (most_recent_diasystoic < 40 | most_recent_diasystoic > 140),
      NA_real_, most_recent_diasystoic),
    has_bp           = !is.na(most_recent_systoic),
    polyclinic_short = gsub(" Polyclinic$", "", last_visited_polyclinic),
    parish           = if_else(is.na(parish), "Unknown", parish),
    visit_month_name = format(visit_month, "%B")   # e.g. "January"
  ) %>%
  filter(!parish %in% c("Other", "Unknown"))   # exclude invalid/unknown parishes

# ── Parish shapefile ───────────────────────────────────────────────────────────
parish_shapefile <- tryCatch({
  shp <- st_read("data/Barbados_Parish.shp", quiet = TRUE)
  st_crs(shp) <- 3857
  shp <- st_transform(shp, 4326)
  st_make_valid(shp)
}, error = function(e) NULL)

# Standardise "St. X" → "Saint X" to match shapefile NAME_1 values
standardize_parish_names <- function(df, parish_col = "parish") {
  if (!(parish_col %in% names(df))) return(df)
  df %>%
    mutate(!!parish_col := case_when(
      !!sym(parish_col) %in% c("St. Andrew",  "St Andrew",  "St.Andrew")  ~ "Saint Andrew",
      !!sym(parish_col) %in% c("St. George",  "St George",  "St.George")  ~ "Saint George",
      !!sym(parish_col) %in% c("St. James",   "St James",   "St.James")   ~ "Saint James",
      !!sym(parish_col) %in% c("St. John",    "St John",    "St.John")    ~ "Saint John",
      !!sym(parish_col) %in% c("St. Joseph",  "St Joseph",  "St.Joseph")  ~ "Saint Joseph",
      !!sym(parish_col) %in% c("St. Lucy",    "St Lucy",    "St.Lucy")    ~ "Saint Lucy",
      !!sym(parish_col) %in% c("St. Michael", "St Michael", "St.Michael") ~ "Saint Michael",
      !!sym(parish_col) %in% c("St. Peter",   "St Peter",   "St.Peter")   ~ "Saint Peter",
      !!sym(parish_col) %in% c("St. Philip",  "St Philip",  "St.Philip")  ~ "Saint Philip",
      !!sym(parish_col) %in% c("St. Thomas",  "St Thomas",  "St.Thomas")  ~ "Saint Thomas",
      TRUE ~ !!sym(parish_col)
    ))
}

# Generic leaflet choropleth builder (mirrors cancer dashboard pattern)
create_parish_map <- function(shapefile, data_df, value_col, legend_title,
                              palette = "YlOrRd") {
  if (is.null(shapefile)) {
    return(leaflet() %>%
             addControl("Shapefile not found — place Barbados_Parish.shp in data/",
                        position = "topright"))
  }
  
  data_df <- standardize_parish_names(data_df, "parish")
  map_data <- shapefile %>%
    left_join(data_df, by = c("NAME_1" = "parish"))
  
  has_data <- any(!is.na(map_data[[value_col]]))
  
  if (!has_data) {
    return(
      leaflet(map_data) %>%
        addProviderTiles(providers$CartoDB.Positron) %>%
        addPolygons(fillColor = "#CCCCCC", weight = 2, opacity = 1,
                    color = "white", fillOpacity = 0.7) %>%
        addControl("No data available for selected filters", position = "topright")
    )
  }
  
  # Use quantile-derived breakpoints so colours are evenly distributed
  # but the legend shows actual patient counts (not percentile ranks)
  vals     <- map_data[[value_col]]
  n_bins   <- min(5, sum(!is.na(vals)))
  breaks   <- unique(quantile(vals, probs = seq(0, 1, length.out = n_bins + 1),
                              na.rm = TRUE))
  
  pal <- colorBin(palette  = palette,
                  domain   = vals,
                  bins     = breaks,
                  na.color = "#808080")
  
  leaflet(map_data) %>%
    addProviderTiles(providers$CartoDB.Positron) %>%
    addPolygons(
      fillColor   = ~pal(get(value_col)),
      weight      = 2,
      opacity     = 1,
      color       = "white",
      dashArray   = "3",
      fillOpacity = 0.75,
      highlight   = highlightOptions(
        weight      = 3,
        color       = "#444",
        dashArray   = "",
        fillOpacity = 0.9,
        bringToFront = TRUE
      ),
      label = ~paste0(NAME_1, ": ", format(round(get(value_col), 1), big.mark = ",")),
      labelOptions = labelOptions(
        style     = list("font-weight" = "normal", padding = "3px 8px"),
        textsize  = "14px",
        direction = "auto"
      )
    ) %>%
    addLegend(
      pal      = pal,
      values   = ~get(value_col),
      opacity  = 0.7,
      title    = legend_title,
      position = "bottomright",
      labFormat = labelFormat(
        prefix    = "",
        suffix    = "",
        between   = " – ",
        digits    = 0,
        big.mark  = ","
      )
    )
}

# ── Colours & theme ────────────────────────────────────────────────────────────
# Primary palette — HEARTS red as dominant brand colour
HEARTS_BLUE  <- "#8B1A1A"   # deep crimson (replaces navy in UI accent roles)
HEARTS_RED   <- "#C8102E"   # HEARTS primary red
HEARTS_TEAL  <- "#007A87"   # kept for contrast on charts
HEARTS_AMBER <- "#F4A900"
HEARTS_GREEN <- "#00843D"
HEARTS_GREY  <- "#6C757D"

# Dashboard UI palette
UI_DARK      <- "#2D0A0A"   # very dark red-black for sidebar
UI_MID       <- "#5C1515"   # mid red for sidebar hover / active
UI_ACCENT    <- "#E8192C"   # bright HEARTS red for accents / borders
UI_LIGHT_RED <- "#FDECEA"   # pale red tint for page background

pct <- function(x, n) ifelse(n == 0, NA_real_, round(100 * x / n, 1))

theme_hearts <- function(base_size = 13) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.background    = element_rect(fill = "white", colour = NA),
      panel.background   = element_rect(fill = "white", colour = NA),
      plot.title         = element_text(color = "#2D0A0A", face = "bold", size = 13),
      plot.subtitle      = element_text(color = "#B08080", size = 10),
      axis.title         = element_text(color = "#7A3030", size = 10),
      axis.text          = element_text(color = "#7A3030", size = 9),
      panel.grid.major   = element_line(colour = "#F5EAEA", linewidth = 0.5),
      panel.grid.minor   = element_blank(),
      legend.position    = "bottom",
      legend.text        = element_text(colour = "#7A3030", size = 9),
      plot.caption       = element_text(colour = "#B08080", size = 8),
      strip.text         = element_text(colour = "#2D0A0A", face = "bold", size = 10)
    )
}

# ── Static choices (derived from data) ────────────────────────────────────────
all_years          <- sort(unique(df$visit_year))
year_choices       <- c("All", as.character(all_years))

# All months present in the data — as 3-letter abbreviations for the slider
present_mon_nums   <- sort(unique(df$visit_mon_num))
month_abbr_all     <- c("Jan","Feb","Mar","Apr","May","Jun",
                        "Jul","Aug","Sep","Oct","Nov","Dec")
present_mon_abbr   <- month_abbr_all[present_mon_nums]   # only months in data

polyclinic_choices <- c("All", sort(unique(df$polyclinic_short[!is.na(df$polyclinic_short)])))
parish_choices     <- c("All", sort(unique(df$parish)))

# ── UI ─────────────────────────────────────────────────────────────────────────

# ── Power BI-inspired CSS — HEARTS Red theme ──────────────────────────────────
pbi_css <- "
  @import url('https://fonts.googleapis.com/css2?family=Inter:wght@300;400;500;600;700&display=swap');

  * { box-sizing: border-box; }
  body, .content-wrapper, .right-side, .main-sidebar, .wrapper {
    font-family: 'Inter', 'Segoe UI', Tahoma, sans-serif !important;
  }

  /* ── Page background ── */
  .content-wrapper, .right-side {
    background-color: #F5F0F0 !important;
  }

  /* ── Header — full-width title ── */
  .main-header .navbar,
  .main-header .logo {
    background-color: #8B1010 !important;
    border-bottom: 3px solid #F4A900 !important;
    color: #FFFFFF !important;
  }
  .main-header .logo {
    font-size: 15px !important;
    font-weight: 700 !important;
    letter-spacing: 0.4px;
    color: #FFFFFF !important;
    background-color: #8B1010 !important;
    border-right: none !important;
    width: 100% !important;
    float: none !important;
    display: block !important;
  }
  /* Hide the hamburger toggle and right-side navbar items so title can fill the bar */
  .main-header .navbar { display: none !important; }
  /* Prevent the sidebar toggle from taking space */
  .sidebar-toggle { display: none !important; }
  .main-header { max-height: 50px; }
  .main-header .logo { text-align: left; padding-left: 20px; }
  .main-header .navbar .nav > li > a { color: #FFFFFF !important; }
  .main-header .navbar .nav > li > a:hover { background-color: rgba(255,255,255,0.1) !important; }

  /* ── Logo bar (partner logos) ── */
  .logo-partner-bar {
    background: #FFFFFF;
    border-bottom: 2px solid #E8DEDE;
    padding: 8px 20px;
    display: flex;
    align-items: center;
    gap: 18px;
    flex-wrap: wrap;
  }
  .logo-partner-bar img {
    height: 38px;
    width: auto;
    object-fit: contain;
    filter: none;
    opacity: 0.92;
    transition: opacity 0.2s;
  }
  .logo-partner-bar img:hover { opacity: 1; }
  .logo-divider {
    width: 1px;
    height: 32px;
    background: #E0D0D0;
    flex-shrink: 0;
  }
  .hearts-brand {
    display: flex;
    align-items: center;
    gap: 10px;
    margin-left: auto;
    padding-left: 18px;
    border-left: 1px solid #E0D0D0;
  }
  .hearts-badge {
    background: linear-gradient(135deg, #C8102E 0%, #8B1A1A 100%);
    color: #fff;
    font-size: 18px;
    font-weight: 800;
    letter-spacing: 2px;
    padding: 5px 14px;
    border-radius: 4px;
    font-family: 'Inter', sans-serif;
    line-height: 1;
  }
  .hearts-badge-sub {
    font-size: 10px;
    font-weight: 600;
    color: #8B1A1A;
    text-transform: uppercase;
    letter-spacing: 0.8px;
    line-height: 1.3;
  }
  .hearts-badge-sub span {
    display: block;
    color: #B54040;
  }

  /* ── Sidebar ── */
  .main-sidebar, .left-side {
    background-color: #2D0A0A !important;
  }
  .sidebar-menu > li > a {
    color: #D4AAAA !important;
    font-size: 13px !important;
    font-weight: 500 !important;
    border-left: 3px solid transparent !important;
    transition: all 0.2s ease !important;
    padding: 11px 15px 11px 18px !important;
  }
  .sidebar-menu > li > a:hover,
  .sidebar-menu > li.active > a {
    color: #FFFFFF !important;
    background-color: #5C1515 !important;
    border-left: 3px solid #F4A900 !important;
  }
  .sidebar-menu > li > a .fa {
    color: #A06060 !important;
    width: 20px;
  }
  .sidebar-menu > li.active > a .fa { color: #F4A900 !important; }
  .sidebar { padding-top: 0 !important; }

  /* ── Sidebar filter labels & inputs ── */
  .filter-section { padding: 14px 16px 6px 16px; }
  .filter-section label {
    color: #C08080 !important;
    font-size: 11px !important;
    font-weight: 600 !important;
    text-transform: uppercase !important;
    letter-spacing: 0.8px !important;
    margin-bottom: 4px !important;
  }
  .filter-section .form-control,
  .filter-section .selectize-input {
    background-color: #4A1010 !important;
    border: 1px solid #6A2020 !important;
    color: #F0D0D0 !important;
    border-radius: 4px !important;
    font-size: 12px !important;
  }
  .filter-section .selectize-input.focus {
    border-color: #F4A900 !important;
    box-shadow: 0 0 0 2px rgba(244,169,0,0.25) !important;
  }
  .filter-section .selectize-dropdown {
    background-color: #3A0C0C !important;
    border: 1px solid #6A2020 !important;
    color: #F0D0D0 !important;
  }
  .filter-section .selectize-dropdown .option:hover,
  .filter-section .selectize-dropdown .option.active {
    background-color: #5C1515 !important;
  }

  /* ── Sidebar section labels & dividers ── */
  .sidebar-section-label {
    padding: 10px 18px 4px;
    font-size: 10px;
    font-weight: 700;
    text-transform: uppercase;
    letter-spacing: 1px;
    color: #8B4040;
  }

  /* ── KPI Cards ── */
  .kpi-card {
    background: #FFFFFF;
    border-radius: 6px;
    padding: 18px 20px 14px 20px;
    margin-bottom: 16px;
    box-shadow: 0 1px 4px rgba(139,16,16,0.10), 0 0 0 1px rgba(139,16,16,0.06);
    border-top: 3px solid transparent;
    position: relative;
    transition: box-shadow 0.2s;
  }
  .kpi-card:hover { box-shadow: 0 4px 14px rgba(139,16,16,0.16); }
  .kpi-card.red    { border-top-color: #C8102E; }
  .kpi-card.teal   { border-top-color: #007A87; }
  .kpi-card.amber  { border-top-color: #F4A900; }
  .kpi-card.green  { border-top-color: #00843D; }
  .kpi-card.crimson{ border-top-color: #8B1A1A; }
  .kpi-label {
    font-size: 11px;
    font-weight: 600;
    text-transform: uppercase;
    letter-spacing: 0.7px;
    color: #8B4A4A;
    margin-bottom: 6px;
  }
  .kpi-value {
    font-size: 28px;
    font-weight: 700;
    color: #2D0A0A;
    line-height: 1.1;
    letter-spacing: -0.5px;
  }
  .kpi-icon {
    position: absolute;
    top: 16px; right: 18px;
    font-size: 22px;
    opacity: 0.12;
    color: #C8102E;
  }
  .kpi-sub { font-size: 11px; color: #B08080; margin-top: 4px; }

  /* ── Chart Cards ── */
  .chart-card {
    background: #FFFFFF;
    border-radius: 6px;
    margin-bottom: 16px;
    box-shadow: 0 1px 4px rgba(139,16,16,0.08), 0 0 0 1px rgba(139,16,16,0.05);
    overflow: hidden;
  }
  .chart-card-header {
    padding: 12px 18px 10px 18px;
    border-bottom: 1px solid #F5EAEA;
    display: flex;
    align-items: center;
    justify-content: space-between;
    background: #FFFAFA;
  }
  .chart-card-title {
    font-size: 13px;
    font-weight: 600;
    color: #2D0A0A;
    letter-spacing: 0.1px;
  }
  .chart-card-title .accent-dot {
    display: inline-block;
    width: 8px; height: 8px;
    border-radius: 50%;
    background: #C8102E;
    margin-right: 8px;
    vertical-align: middle;
  }
  .chart-card-body { padding: 14px 16px 12px 16px; }

  /* ── Page title bar ── */
  .page-title-bar { padding: 14px 0 6px 0; margin-bottom: 6px; }
  .page-title {
    font-size: 20px;
    font-weight: 700;
    color: #2D0A0A;
    letter-spacing: -0.2px;
  }
  .page-subtitle { font-size: 12px; color: #B08080; margin-top: 2px; }

  /* ── General layout ── */
  .content { padding: 0 18px 18px 18px !important; }
  .tab-content { padding-top: 0 !important; }
  .shiny-plot-output { width: 100% !important; }

  /* ── DT tables ── */
  .dataTables_wrapper { font-size: 12px !important; font-family: 'Inter', sans-serif !important; }
  table.dataTable thead th {
    background-color: #FFF5F5 !important;
    color: #7A2020 !important;
    font-weight: 600 !important;
    font-size: 11px !important;
    text-transform: uppercase !important;
    letter-spacing: 0.5px !important;
    border-bottom: 2px solid #F0DADA !important;
  }
  table.dataTable tbody tr:hover { background-color: #FFF8F8 !important; }

  /* ── Scrollbar ── */
  ::-webkit-scrollbar { width: 6px; height: 6px; }
  ::-webkit-scrollbar-track { background: #F5F0F0; }
  ::-webkit-scrollbar-thumb { background: #D4AAAA; border-radius: 3px; }
  ::-webkit-scrollbar-thumb:hover { background: #B08080; }

  /* ── Leaflet ── */
  .leaflet-container { border-radius: 0 0 6px 6px; }

  /* ── Slider ── */
  .irs--shiny .irs-bar { background: #C8102E !important; border-top-color: #C8102E !important; border-bottom-color: #C8102E !important; }
  .irs--shiny .irs-handle { border-color: #C8102E !important; }
  .irs--shiny .irs-from, .irs--shiny .irs-to, .irs--shiny .irs-single { background: #C8102E !important; }

  /* ── Remove default shinydashboard box chrome ── */
  .box { box-shadow: none !important; border: none !important; }
  .box-header { display: none !important; }
  .box-body { padding: 0 !important; }
"

# ── UI helper functions ────────────────────────────────────────────────────────
kpi_card <- function(output_id, color = "red") {
  div(class = paste("kpi-card", color), uiOutput(output_id))
}

chart_card <- function(title, ..., icon_class = "fa fa-bar-chart") {
  div(class = "chart-card",
      div(class = "chart-card-header",
          div(class = "chart-card-title",
              tags$span(class = "accent-dot"), title),
          tags$i(class = icon_class, style = "color:#D4AAAA;font-size:13px;")
      ),
      div(class = "chart-card-body", ...)
  )
}

page_header <- function(title, subtitle = NULL) {
  div(class = "page-title-bar",
      div(class = "page-title", title),
      if (!is.null(subtitle)) div(class = "page-subtitle", subtitle)
  )
}

# ── Partner logo bar ───────────────────────────────────────────────────────────
# Local files — place in www/ folder alongside app.R:
#   www/moh_logo.png   — Barbados Ministry of Health & Wellness
#   www/paho_logo.png  — PAHO / WHO Americas Region (combined logo)
#
# In Shiny, files in www/ are served automatically at their filename.

partner_logo_bar <- div(
  class = "logo-partner-bar",
  
  # Barbados Ministry of Health & Wellness — local file
  tags$img(
    src   = "moh_logo.png",
    alt   = "Barbados Ministry of Health and Wellness",
    title = "Barbados Ministry of Health and Wellness",
    style = "height:52px;width:auto;"
  ),
  
  div(class = "logo-divider"),
  
  # BNR — local file
  tags$img(
    src   = "bnr_logo.png",
    alt   = "Barbados National Registry",
    title = "Barbados National Registry",
    style = "height:52px;width:auto;"
  ),
  
  div(class = "logo-divider"),
  
  # PAHO + WHO Americas Region — local combined logo file
  tags$img(
    src   = "paho_logo.png",
    alt   = "Pan American Health Organization / World Health Organization",
    title = "PAHO / WHO",
    style = "height:42px;width:auto;"
  ),
  
  # HEARTS branding — pushed to the right
  div(class = "hearts-brand",
      div(class = "hearts-badge", "HEARTS"),
      div(class = "hearts-badge-sub",
          "in the Americas",
          tags$span("Barbados \u2022 HTN Control")
      )
  )
)

# ── Login UI ──────────────────────────────────────────────────────────────────
login_ui <- fluidPage(
  tags$head(
    tags$style(HTML(login_css)),
    tags$link(rel = "stylesheet",
              href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;600;700;800&display=swap")
  ),
  # Add class to body and set background via JS to bypass Shiny's style overrides
  tags$script(HTML("
    document.addEventListener('DOMContentLoaded', function() {
      document.body.classList.add('login-page');
    });
  ")),
  div(class = "login-wrapper",
      div(class = "login-card",
          
          # Barbados flag
          div(class = "login-flag-row",
              tags$img(src = "flag_Barbados.svg", alt = "Flag of Barbados")
          ),
          
          # HEARTS badge
          div(class = "login-logo-row",
              div(class = "login-hearts-badge", "HEARTS")
          ),
          
          div(class = "login-title", "HEARTS | Barbados"),
          div(class = "login-subtitle", "Hypertension Control Dashboard \u2022 Secure Access"),
          
          tags$hr(class = "login-divider"),
          
          uiOutput("login_error_msg"),
          
          tags$label(class = "login-label", `for` = "login_user", "Username"),
          tags$input(id = "login_user", type = "text", class = "login-input",
                     placeholder = "Enter username", autocomplete = "username"),
          tags$label(class = "login-label", `for` = "login_pass", "Password"),
          tags$input(id = "login_pass", type = "password", class = "login-input",
                     placeholder = "Enter password", autocomplete = "current-password"),
          tags$button("Sign In", id = "login_btn", class = "login-btn",
                      onclick = "Shiny.setInputValue('login_attempt', {
                        user: document.getElementById('login_user').value,
                        pass: document.getElementById('login_pass').value,
                        nonce: Math.random()
                      });"),
          tags$script(HTML("
            document.addEventListener('keydown', function(e) {
              if (e.key === 'Enter') {
                Shiny.setInputValue('login_attempt', {
                  user: document.getElementById('login_user').value,
                  pass: document.getElementById('login_pass').value,
                  nonce: Math.random()
                });
              }
            });
          ")),
          div(class = "login-footer",
              "Barbados National Registry \u2022 Ministry of Health & Wellness")
      )
  )
)

# ── Main UI ───────────────────────────────────────────────────────────────────
dashboard_ui <- dashboardPage(
  skin = "red",
  
  dashboardHeader(
    title = tags$span(
      style = "display:flex;align-items:center;justify-content:center;width:100%",
      tags$img(
        src   = "flag_Barbados.svg",
        style = "height:50px;width:auto;margin-right:8px;vertical-align:middle;border-radius:2px;"
      ),
      tags$span(
        "HEARTS | Barbados",
        style = "font-size:40px;font-weight:700;letter-spacing:1px;vertical-align:middle;"
      )
    ),
    titleWidth = "100%"
  ),
  
  dashboardSidebar(
    width = 270,
    
    tags$div(
      style = "padding:12px 18px 10px;border-bottom:1px solid #4A1010;",
      tags$div(style = "font-size:20px;font-weight:700;text-transform:uppercase;letter-spacing:1px;color:#8B4040;",
               "HEARTS in the Americas"),
      tags$div(style = "font-size:11px;color:#C08080;margin-top:2px;",
               "Barbados \u2022 Jan 2023\u2013Dec 2025")
    ),
    
    tags$div(class = "sidebar-section-label", "Navigation"),
    sidebarMenu(
      id = "tabs",
      menuItem("Overview",               tabName = "overview",  icon = icon("th-large")),
      menuItem("Coverage & Control",     tabName = "control",   icon = icon("heartbeat")),
      menuItem("Polyclinic Performance", tabName = "facility",  icon = icon("hospital-o")),
      menuItem("Parish View",            tabName = "parish",    icon = icon("map-o")),
      menuItem("Demographics",           tabName = "demo",      icon = icon("users")),
      menuItem("Patient Register",       tabName = "register",  icon = icon("table"))
    ),
    
    tags$div(style = "margin-top:8px;border-top:1px solid #4A1010;"),
    tags$div(class = "sidebar-section-label", "Filters"),
    tags$div(class = "filter-section",
             selectInput("sel_year", "Year",
                         choices  = year_choices,
                         selected = "All"),
             sliderTextInput(
               inputId     = "sel_mon_range",
               label       = "Month of Year",
               choices     = present_mon_abbr,
               selected    = c(present_mon_abbr[1], present_mon_abbr[length(present_mon_abbr)]),
               force_edges = TRUE
             ),
             br(),
             selectInput("sel_polyclinic", "Polyclinic",
                         choices = polyclinic_choices, selected = "All"),
             selectInput("sel_parish", "Parish",
                         choices = parish_choices, selected = "All"),
             selectInput("sel_gender", "Gender",
                         choices = c("All","Female","Male"), selected = "All")
    )
  ),
  
  dashboardBody(
    tags$head(tags$style(HTML(pbi_css))),
    
    # Partner logo bar appears above all tab content
    partner_logo_bar,
    
    tabItems(
      
      # ── OVERVIEW ──────────────────────────────────────────────────────────────
      tabItem("overview",
              page_header("Overview", "High-level summary of hypertension programme performance"),
              fluidRow(
                column(3, kpi_card("kpi_patients",   "crimson")),
                column(3, kpi_card("kpi_encounters", "teal")),
                column(3, kpi_card("kpi_bp_taken",   "amber")),
                column(3, kpi_card("kpi_controlled", "green"))
              ),
              fluidRow(
                column(8,
                       chart_card("Monthly Encounters & BP Measurements",
                                  plotOutput("plot_monthly_trend", height = 280))
                ),
                column(4,
                       chart_card("HEARTS Performance Summary",
                                  plotOutput("plot_perf_gauge", height = 280))
                )
              ),
              fluidRow(
                column(12,
                       chart_card("Hypertension Treatment Cascade",
                                  plotOutput("plot_cascade", height = 210))
                )
              )
      ),
      
      # ── COVERAGE & CONTROL ────────────────────────────────────────────────────
      tabItem("control",
              page_header("Coverage & Control", "Hypertension control rates, BP distributions and trends"),
              fluidRow(
                column(8,
                       chart_card("Monthly Hypertension Control Rate (%)",
                                  plotOutput("plot_control_trend", height = 280))
                ),
                column(4,
                       chart_card("Control Status Breakdown",
                                  plotOutput("plot_control_donut", height = 280))
                )
              ),
              fluidRow(
                column(6,
                       chart_card("BP Distribution — Systolic (mmHg)",
                                  plotOutput("plot_bp_hist_sys", height = 260))
                ),
                column(6,
                       chart_card("BP Distribution — Diastolic (mmHg)",
                                  plotOutput("plot_bp_hist_dia", height = 260))
                )
              ),
              fluidRow(
                column(8,
                       chart_card("Control Rate by 5-Year Age Group",
                                  plotOutput("plot_ctrl_age", height = 300))
                ),
                column(4,
                       chart_card("Control Rate by Gender (Monthly)",
                                  plotOutput("plot_ctrl_gender", height = 300))
                )
              )
      ),
      
      # ── POLYCLINIC PERFORMANCE ────────────────────────────────────────────────
      tabItem("facility",
              page_header("Polyclinic Performance", "Facility-level control rates and monthly trends"),
              fluidRow(
                column(12,
                       chart_card("Polyclinic Scorecard — Control Rate & Volume",
                                  plotOutput("plot_facility_bar", height = 380))
                )
              ),
              fluidRow(
                column(12,
                       chart_card("Polyclinic Monthly Control Trends",
                                  plotOutput("plot_facility_trend", height = 340))
                )
              )
      ),
      
      # ── PARISH VIEW ───────────────────────────────────────────────────────────
      tabItem("parish",
              page_header("Parish View", "Geographic breakdown of hypertension outcomes"),
              fluidRow(
                column(7,
                       chart_card("Control Rate by Parish",
                                  plotOutput("plot_parish_bar", height = 360))
                ),
                column(5,
                       chart_card("Patient Volume by Parish",
                                  leafletOutput("map_parish_volume", height = 360))
                )
              ),
              fluidRow(
                column(12,
                       chart_card("Parish Summary Table",
                                  DTOutput("tbl_parish"))
                )
              )
      ),
      
      # ── DEMOGRAPHICS ──────────────────────────────────────────────────────────
      tabItem("demo",
              page_header("Demographics", "Age, sex and clinic-type breakdown"),
              fluidRow(
                column(7,
                       chart_card("Age-Sex Pyramid — Hypertensive Patients (5-Year Bands)",
                                  plotOutput("plot_age_pyramid", height = 500))
                ),
                column(5,
                       chart_card("Age Distribution — Controlled vs Uncontrolled",
                                  plotOutput("plot_age_violin", height = 500))
                )
              ),
              fluidRow(
                column(12,
                       chart_card("Clinic Type Utilisation",
                                  plotOutput("plot_clinic_type", height = 260))
                )
              )
      ),
      
      # ── PATIENT REGISTER ──────────────────────────────────────────────────────
      tabItem("register",
              page_header("Patient Register", "Row-level patient data with BP readings"),
              fluidRow(
                column(12,
                       chart_card("Patient-Level Register (with BP)",
                                  DTOutput("tbl_patients"))
                )
              )
      )
    )
  )
)

# ── Top-level UI: shows login page or dashboard based on auth state ────────────
ui <- uiOutput("app_ui")

# ── SERVER ─────────────────────────────────────────────────────────────────────
server <- function(input, output, session) {
  
  # ── Authentication state ────────────────────────────────────────────────────
  auth <- reactiveVal(FALSE)
  login_error <- reactiveVal(FALSE)
  
  # Render the correct UI (login or dashboard)
  output$app_ui <- renderUI({
    if (auth()) dashboard_ui else login_ui
  })
  
  # Handle login attempts
  observeEvent(input$login_attempt, {
    req(input$login_attempt)
    attempt_user <- trimws(input$login_attempt$user)
    attempt_pass <- input$login_attempt$pass
    
    # Look up username (case-insensitive)
    idx <- which(tolower(app_credentials$username) == tolower(attempt_user))
    
    valid <- tryCatch({
      length(idx) == 1 &&
        attempt_pass == app_credentials$password[idx]
    }, error = function(e) FALSE)
    
    if (valid) {
      auth(TRUE)
      login_error(FALSE)
    } else {
      login_error(TRUE)
    }
  })
  
  output$login_error_msg <- renderUI({
    if (login_error()) {
      div(class = "login-error",
          tags$i(class = "fa fa-exclamation-circle",
                 style = "margin-right:6px;"),
          "Invalid username or password. Please try again.")
    }
  })
  
  
  # ── Filtered base dataset ─────────────────────────────────────────────────────
  fdf <- reactive({
    req(auth())   # only compute when logged in
    req(input$sel_year, input$sel_mon_range)
    # Convert selected month abbreviations back to month numbers (1–12)
    mon_lo <- match(input$sel_mon_range[1], month_abbr_all)
    mon_hi <- match(input$sel_mon_range[2], month_abbr_all)
    d <- df %>%
      filter(
        visit_mon_num >= mon_lo,
        visit_mon_num <= mon_hi
      )
    if (input$sel_year != "All")
      d <- d %>% filter(visit_year == as.integer(input$sel_year))
    if (input$sel_polyclinic != "All")
      d <- d %>% filter(polyclinic_short == input$sel_polyclinic)
    if (input$sel_parish != "All")
      d <- d %>% filter(parish == input$sel_parish)
    if (input$sel_gender != "All")
      d <- d %>% filter(gender == input$sel_gender)
    d
  })
  
  # Encounters with a valid BP reading
  htn <- reactive({ fdf() %>% filter(has_bp) })
  
  # BP encounters with a non-NA controlled flag
  htn_ctrl <- reactive({ htn() %>% filter(!is.na(htn_controlled)) })
  
  # ── KPI Cards ─────────────────────────────────────────────────────────────────
  output$kpi_patients <- renderUI({
    val <- format(length(unique(fdf()$patient_id)), big.mark = ",")
    tagList(
      tags$i(class = "fa fa-user kpi-icon"),
      div(class = "kpi-label", "Unique Patients"),
      div(class = "kpi-value", val),
      div(class = "kpi-sub", "Registered in period")
    )
  })
  output$kpi_encounters <- renderUI({
    val <- format(nrow(fdf()), big.mark = ",")
    tagList(
      tags$i(class = "fa fa-calendar-check-o kpi-icon"),
      div(class = "kpi-label", "Total Encounters"),
      div(class = "kpi-value", val),
      div(class = "kpi-sub", "All visits recorded")
    )
  })
  output$kpi_bp_taken <- renderUI({
    n   <- sum(fdf()$has_bp, na.rm = TRUE)
    tot <- nrow(fdf())
    tagList(
      tags$i(class = "fa fa-stethoscope kpi-icon"),
      div(class = "kpi-label", "BP Recorded"),
      div(class = "kpi-value", paste0(pct(n, tot), "%")),
      div(class = "kpi-sub", paste0(format(n, big.mark = ","), " of ", format(tot, big.mark = ","), " encounters"))
    )
  })
  output$kpi_controlled <- renderUI({
    h   <- htn_ctrl()
    n   <- sum(h$htn_controlled == 1)
    tot <- nrow(h)
    tagList(
      tags$i(class = "fa fa-heartbeat kpi-icon"),
      div(class = "kpi-label", "HTN Control Rate"),
      div(class = "kpi-value", paste0(pct(n, tot), "%")),
      div(class = "kpi-sub", paste0(format(n, big.mark = ","), " controlled of ", format(tot, big.mark = ",")))
    )
  })
  
  # ── Monthly encounter & BP trend ──────────────────────────────────────────────
  output$plot_monthly_trend <- renderPlot({
    d <- fdf() %>%
      group_by(visit_month) %>%
      summarise(encounters = n(), bp_taken = sum(has_bp), .groups = "drop")
    validate(need(nrow(d) > 0, "No data for selected filters."))
    ggplot(d, aes(x = visit_month)) +
      geom_col(aes(y = encounters, fill = "Encounters"), alpha = 0.7) +
      geom_line(aes(y = bp_taken, colour = "BP Recorded"), linewidth = 1.3) +
      geom_point(aes(y = bp_taken, colour = "BP Recorded"), size = 3) +
      scale_x_date(date_labels = "%b %Y", date_breaks = "1 month") +
      scale_fill_manual(values  = c("Encounters"  = HEARTS_BLUE)) +
      scale_colour_manual(values = c("BP Recorded" = HEARTS_RED)) +
      labs(x = NULL, y = "Count", fill = NULL, colour = NULL) +
      theme_hearts() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
  
  # ── HEARTS Performance gauge ──────────────────────────────────────────────────
  output$plot_perf_gauge <- renderPlot({
    h    <- htn_ctrl()
    ctrl <- sum(h$htn_controlled == 1)
    tot  <- nrow(h)
    rate <- pct(ctrl, tot)
    perf_level <- case_when(
      rate >= 80 ~ "Excellent",
      rate >= 70 ~ "High",
      rate >= 60 ~ "On Track",
      rate >= 50 ~ "Incipient",
      TRUE       ~ "Poor"
    )
    tiers <- data.frame(
      level = c("Poor","Incipient","On Track","High","Excellent"),
      ymin  = c(0, 50, 60, 70, 80),
      ymax  = c(50, 60, 70, 80, 100),
      col   = c(HEARTS_RED, HEARTS_AMBER, HEARTS_TEAL, "#0047AB", HEARTS_GREEN)
    )
    ggplot(tiers) +
      geom_rect(aes(xmin = 0, xmax = 1, ymin = ymin, ymax = ymax, fill = col),
                colour = "white", linewidth = 0.5) +
      scale_fill_identity() +
      geom_hline(yintercept = rate, colour = "black", linewidth = 2) +
      annotate("text", x = 0.5, y = pmin(rate + 3, 98),
               label = paste0(rate, "%"), fontface = "bold", size = 5) +
      annotate("text", x = 1.3, y = tiers$ymin + 5,
               label = tiers$level, hjust = 0, size = 3.5) +
      xlim(0, 1.8) +
      labs(title    = paste("Performance Level:", perf_level),
           subtitle = "HEARTS Performance Index",
           x = NULL, y = "Control Rate (%)") +
      theme_hearts() +
      theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
  })
  
  # ── Treatment cascade ─────────────────────────────────────────────────────────
  output$plot_cascade <- renderPlot({
    total_enc  <- nrow(fdf())
    with_bp    <- sum(fdf()$has_bp)
    controlled <- sum(htn_ctrl()$htn_controlled == 1)
    cascade <- data.frame(
      step  = factor(c("Total Encounters","BP Recorded","On Treatment","Controlled"),
                     levels = c("Total Encounters","BP Recorded","On Treatment","Controlled")),
      value = c(total_enc, with_bp, with_bp, controlled)
    )
    ggplot(cascade, aes(x = step, y = value, fill = step)) +
      geom_col(width = 0.55, show.legend = FALSE) +
      geom_text(aes(label = paste0(format(value, big.mark = ","),
                                   "\n(", round(100 * value / total_enc, 1), "%)")),
                vjust = -0.4, size = 3.8, fontface = "bold") +
      scale_fill_manual(values = c(HEARTS_BLUE, HEARTS_TEAL, HEARTS_AMBER, HEARTS_GREEN)) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
      labs(x = NULL, y = "Count") +
      theme_hearts()
  })
  
  # ── Monthly control rate trend ────────────────────────────────────────────────
  output$plot_control_trend <- renderPlot({
    d <- htn_ctrl() %>%
      group_by(visit_month) %>%
      summarise(ctrl_rate = mean(htn_controlled) * 100, n = n(), .groups = "drop")
    validate(need(nrow(d) > 0, "No data for selected filters."))
    ggplot(d, aes(x = visit_month, y = ctrl_rate)) +
      geom_line(colour = HEARTS_TEAL, linewidth = 1.4) +
      geom_point(aes(size = n), colour = HEARTS_TEAL, alpha = 0.8) +
      geom_hline(yintercept = 70, linetype = "dashed", colour = HEARTS_AMBER, linewidth = 1) +
      geom_hline(yintercept = 80, linetype = "dashed", colour = HEARTS_GREEN, linewidth = 1) +
      annotate("text", x = min(d$visit_month), y = 71.5,
               label = "High (70%)",      hjust = 0, size = 3, colour = HEARTS_AMBER) +
      annotate("text", x = min(d$visit_month), y = 81.5,
               label = "Excellent (80%)", hjust = 0, size = 3, colour = HEARTS_GREEN) +
      scale_x_date(date_labels = "%b %Y", date_breaks = "1 month") +
      scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
      labs(x = NULL, y = "Control Rate (%)", size = "Patients with BP") +
      theme_hearts() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
  
  # ── Control donut ─────────────────────────────────────────────────────────────
  output$plot_control_donut <- renderPlot({
    d <- htn() %>%
      mutate(status = case_when(
        htn_controlled == 1 ~ "Controlled",
        htn_controlled == 0 ~ "Uncontrolled",
        TRUE                ~ "No BP Data"
      )) %>%
      count(status) %>%
      mutate(pct = n / sum(n) * 100)
    ggplot(d, aes(x = 2, y = n, fill = status)) +
      geom_col(colour = "white", linewidth = 0.5) +
      coord_polar("y") + xlim(0.5, 2.5) +
      geom_text(aes(label = paste0(round(pct, 1), "%")),
                position = position_stack(vjust = 0.5), size = 4, fontface = "bold") +
      scale_fill_manual(values = c("Controlled"   = HEARTS_GREEN,
                                   "Uncontrolled" = HEARTS_RED,
                                   "No BP Data"   = HEARTS_GREY)) +
      labs(fill = NULL) +
      theme_void() + theme(legend.position = "bottom")
  })
  
  # ── Systolic BP histogram ─────────────────────────────────────────────────────
  output$plot_bp_hist_sys <- renderPlot({
    d <- htn() %>%
      filter(!is.na(most_recent_systoic)) %>%
      mutate(ctrl_label = case_when(
        htn_controlled == 1 ~ "Controlled",
        htn_controlled == 0 ~ "Uncontrolled",
        TRUE                ~ "Unknown"
      ))
    validate(need(nrow(d) > 0, "No valid systolic BP data."))
    ggplot(d, aes(x = most_recent_systoic, fill = ctrl_label)) +
      geom_histogram(binwidth = 5, colour = "white", alpha = 0.85, position = "stack") +
      geom_vline(xintercept = 140, linetype = "dashed", colour = HEARTS_RED, linewidth = 1) +
      annotate("text", x = 141, y = Inf, label = "140 mmHg",
               hjust = 0, vjust = 1.5, size = 3.5, colour = HEARTS_RED) +
      scale_fill_manual(values = c("Controlled"   = HEARTS_GREEN,
                                   "Uncontrolled" = HEARTS_RED,
                                   "Unknown"      = HEARTS_GREY)) +
      scale_x_continuous(breaks = seq(70, 300, 10),
                         limits = c(70, 300)) +
      labs(x = "Systolic BP (mmHg)", y = "Count", fill = NULL,
           caption = "Erroneous values (<70 or >300 mmHg) excluded") +
      theme_hearts() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
  
  # ── Diastolic BP histogram ────────────────────────────────────────────────────
  output$plot_bp_hist_dia <- renderPlot({
    d <- htn() %>%
      filter(!is.na(most_recent_diasystoic)) %>%
      mutate(ctrl_label = case_when(
        htn_controlled == 1 ~ "Controlled",
        htn_controlled == 0 ~ "Uncontrolled",
        TRUE                ~ "Unknown"
      ))
    validate(need(nrow(d) > 0, "No valid diastolic BP data."))
    ggplot(d, aes(x = most_recent_diasystoic, fill = ctrl_label)) +
      geom_histogram(binwidth = 5, colour = "white", alpha = 0.85, position = "stack") +
      geom_vline(xintercept = 90, linetype = "dashed", colour = HEARTS_RED, linewidth = 1) +
      annotate("text", x = 91, y = Inf, label = "90 mmHg",
               hjust = 0, vjust = 1.5, size = 3.5, colour = HEARTS_RED) +
      scale_fill_manual(values = c("Controlled"   = HEARTS_GREEN,
                                   "Uncontrolled" = HEARTS_RED,
                                   "Unknown"      = HEARTS_GREY)) +
      scale_x_continuous(breaks = seq(40, 140, 10),
                         limits = c(40, 140)) +
      labs(x = "Diastolic BP (mmHg)", y = "Count", fill = NULL,
           caption = "Erroneous values (<40 or >140 mmHg) excluded") +
      theme_hearts() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
  
  # ── Control rate by 5-year age group ─────────────────────────────────────────
  output$plot_ctrl_age <- renderPlot({
    d <- htn_ctrl() %>%
      filter(!is.na(age_group5)) %>%
      mutate(age_group5 = factor(age_group5, levels = age5_labels)) %>%
      group_by(age_group5, .drop = FALSE) %>%
      summarise(
        ctrl_rate = ifelse(n() >= 5, mean(htn_controlled) * 100, NA_real_),
        n         = n(),
        .groups   = "drop"
      ) %>%
      filter(!is.na(ctrl_rate))     # suppress bands with <5 obs
    validate(need(nrow(d) > 0, "No data for selected filters."))
    ggplot(d, aes(x = age_group5, y = ctrl_rate, fill = ctrl_rate)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = paste0(round(ctrl_rate, 1), "%\n(n=", n, ")")),
                vjust = -0.25, size = 2.8) +
      scale_x_discrete(drop = FALSE) +
      scale_fill_gradient2(low = HEARTS_RED, mid = HEARTS_AMBER, high = HEARTS_GREEN,
                           midpoint = 60, limits = c(0, 100)) +
      scale_y_continuous(limits = c(0, 115), labels = function(x) paste0(x, "%")) +
      labs(x = "Age Group (5-year bands)", y = "Control Rate (%)") +
      theme_hearts() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 9))
  })
  
  # ── Control rate by gender (monthly) ─────────────────────────────────────────
  output$plot_ctrl_gender <- renderPlot({
    d <- htn_ctrl() %>%
      filter(gender %in% c("Male","Female")) %>%
      group_by(gender, visit_month) %>%
      summarise(ctrl_rate = mean(htn_controlled) * 100, .groups = "drop")
    validate(need(nrow(d) > 0, "No data for selected filters."))
    ggplot(d, aes(x = visit_month, y = ctrl_rate, colour = gender, group = gender)) +
      geom_line(linewidth = 1.3) +
      geom_point(size = 3) +
      scale_colour_manual(values = c("Female" = "#9B59B6", "Male" = HEARTS_TEAL)) +
      scale_x_date(date_labels = "%b %Y", date_breaks = "1 month") +
      scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
      labs(x = NULL, y = "Control Rate (%)", colour = "Gender") +
      theme_hearts() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
  
  # ── Polyclinic performance bar ────────────────────────────────────────────────
  output$plot_facility_bar <- renderPlot({
    d <- htn_ctrl() %>%
      filter(!is.na(polyclinic_short)) %>%
      group_by(polyclinic_short) %>%
      summarise(ctrl_rate = mean(htn_controlled) * 100, n = n(), .groups = "drop") %>%
      mutate(polyclinic_short = reorder(polyclinic_short, ctrl_rate))
    validate(need(nrow(d) > 0, "No data."))
    ggplot(d, aes(x = polyclinic_short, y = ctrl_rate, fill = ctrl_rate)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = paste0(round(ctrl_rate, 1), "%  (n=", n, ")")),
                hjust = -0.04, size = 3.2) +
      scale_fill_gradient2(low = HEARTS_RED, mid = HEARTS_AMBER, high = HEARTS_GREEN,
                           midpoint = 60, limits = c(0, 100)) +
      geom_hline(yintercept = 70, linetype = "dashed", colour = HEARTS_AMBER) +
      geom_hline(yintercept = 80, linetype = "dashed", colour = HEARTS_GREEN) +
      coord_flip() +
      scale_y_continuous(limits = c(0, 120), labels = function(x) paste0(x, "%")) +
      labs(x = NULL, y = "Control Rate (%)") +
      theme_hearts()
  })
  
  # ── Polyclinic monthly trends ─────────────────────────────────────────────────
  output$plot_facility_trend <- renderPlot({
    d <- htn_ctrl() %>%
      filter(!is.na(polyclinic_short)) %>%
      group_by(polyclinic_short, visit_month) %>%
      summarise(ctrl_rate = mean(htn_controlled) * 100, n = n(), .groups = "drop") %>%
      filter(n >= 5)
    validate(need(nrow(d) > 0, "No data."))
    ggplot(d, aes(x = visit_month, y = ctrl_rate,
                  colour = polyclinic_short, group = polyclinic_short)) +
      geom_line(linewidth = 1) +
      geom_point(size = 2) +
      scale_x_date(date_labels = "%b %Y", date_breaks = "1 month") +
      scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
      geom_hline(yintercept = 70, linetype = "dashed", colour = HEARTS_AMBER, alpha = 0.6) +
      labs(x = NULL, y = "Control Rate (%)", colour = "Polyclinic") +
      theme_hearts() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            legend.text  = element_text(size = 9))
  })
  
  # ── Parish bar ────────────────────────────────────────────────────────────────
  output$plot_parish_bar <- renderPlot({
    d <- htn_ctrl() %>%
      filter(parish != "Unknown") %>%
      group_by(parish) %>%
      summarise(ctrl_rate = mean(htn_controlled) * 100, n = n(), .groups = "drop") %>%
      mutate(parish = reorder(parish, ctrl_rate))
    validate(need(nrow(d) > 0, "No data."))
    ggplot(d, aes(x = parish, y = ctrl_rate, fill = ctrl_rate)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = paste0(round(ctrl_rate, 1), "% (n=", n, ")")),
                hjust = -0.04, size = 3.5) +
      scale_fill_gradient2(low = HEARTS_RED, mid = HEARTS_AMBER, high = HEARTS_GREEN,
                           midpoint = 60, limits = c(0, 100)) +
      coord_flip() +
      scale_y_continuous(limits = c(0, 115), labels = function(x) paste0(x, "%")) +
      labs(x = NULL, y = "Control Rate (%)") +
      theme_hearts()
  })
  
  output$map_parish_volume <- renderLeaflet({
    d <- fdf() %>%
      count(parish, name = "patients") %>%
      standardize_parish_names("parish")
    validate(need(nrow(d) > 0, "No data for selected filters."))
    create_parish_map(
      shapefile    = parish_shapefile,
      data_df      = d,
      value_col    = "patients",
      legend_title = "Patients"
    )
  })
  
  output$tbl_parish <- renderDT({
    d <- htn_ctrl() %>%
      filter(parish != "Unknown") %>%
      group_by(Parish = parish) %>%
      summarise(
        `Patients with BP` = n(),
        Controlled         = sum(htn_controlled == 1),
        Uncontrolled       = sum(htn_controlled == 0),
        `Control Rate (%)` = round(mean(htn_controlled) * 100, 1),
        `Mean SBP`         = round(mean(most_recent_systoic,    na.rm = TRUE), 1),
        `Mean DBP`         = round(mean(most_recent_diasystoic, na.rm = TRUE), 1),
        .groups = "drop"
      ) %>%
      arrange(desc(`Control Rate (%)`))
    datatable(d, rownames = FALSE, options = list(pageLength = 15, dom = "t")) %>%
      formatStyle("Control Rate (%)",
                  background        = styleColorBar(c(0, 100), HEARTS_GREEN),
                  backgroundSize    = "100% 90%",
                  backgroundRepeat  = "no-repeat",
                  backgroundPosition = "center")
  })
  
  # ── Age-sex pyramid — 5-year bands ───────────────────────────────────────────
  output$plot_age_pyramid <- renderPlot({
    # Keep all factor levels so every band appears even if count is 0
    d <- htn() %>%
      filter(!is.na(age_group5), gender %in% c("Male","Female")) %>%
      count(age_group5, gender, .drop = FALSE) %>%
      mutate(
        age_group5 = factor(age_group5, levels = age5_labels),
        n_plot     = ifelse(gender == "Male", -n, n)
      )
    validate(need(sum(abs(d$n_plot)) > 0, "No data."))
    
    max_n <- max(abs(d$n_plot), na.rm = TRUE)
    if (max_n == 0) max_n <- 1  # guard against all-zero edge case
    
    ggplot(d, aes(x = age_group5, y = n_plot, fill = gender)) +
      geom_col(alpha = 0.85, width = 0.8) +
      coord_flip() +
      geom_hline(yintercept = 0, colour = "white", linewidth = 0.8) +
      scale_x_discrete(drop = FALSE) +            # show all bands even if empty
      scale_y_continuous(
        labels = function(x) format(abs(x), big.mark = ","),
        limits = c(-max_n * 1.18, max_n * 1.18)
      ) +
      scale_fill_manual(values = c("Female" = "#9B59B6", "Male" = HEARTS_TEAL)) +
      labs(x = "Age Group (years)", y = "Count", fill = NULL,
           caption = "← Male   |   Female →") +
      theme_hearts(base_size = 10) +
      theme(
        legend.position  = "bottom",
        axis.text.y      = element_text(size = 8),
        plot.caption     = element_text(hjust = 0.5, size = 10,
                                        colour = HEARTS_GREY, face = "bold")
      )
  })
  
  # ── Age distribution violin ───────────────────────────────────────────────────
  output$plot_age_violin <- renderPlot({
    d <- htn_ctrl() %>%
      filter(!is.na(age)) %>%
      mutate(status = ifelse(htn_controlled == 1, "Controlled", "Uncontrolled"))
    validate(need(nrow(d) > 0, "No data."))
    ggplot(d, aes(x = status, y = age, fill = status)) +
      geom_violin(alpha = 0.6, trim = FALSE) +
      geom_boxplot(width = 0.1, outlier.shape = NA, fill = "white") +
      scale_fill_manual(values = c("Controlled" = HEARTS_GREEN, "Uncontrolled" = HEARTS_RED)) +
      labs(x = NULL, y = "Age (years)", fill = NULL) +
      theme_hearts() + theme(legend.position = "none")
  })
  
  # ── Clinic type utilisation ───────────────────────────────────────────────────
  output$plot_clinic_type <- renderPlot({
    d <- fdf() %>%
      mutate(clinic_cat = case_when(
        grepl("General Practice|NCD|Diabetic|Renal|Geriatric", clinic_name, ignore.case = TRUE) ~ "Chronic Disease",
        grepl("Mental|Psycho|Counsel",  clinic_name, ignore.case = TRUE) ~ "Mental Health",
        grepl("Child|Adolescent|School",clinic_name, ignore.case = TRUE) ~ "Child/Adolescent",
        grepl("Phlebotomy|Blood|Urine|Pathology", clinic_name, ignore.case = TRUE) ~ "Lab/Diagnostics",
        grepl("Dental|Physio|Podiatry|Wound|Ophthal|Visual|Kerato|Derm", clinic_name, ignore.case = TRUE) ~ "Allied Health",
        grepl("Antenatal|Postnatal|Family Planning|O & G", clinic_name, ignore.case = TRUE) ~ "Maternal Health",
        TRUE ~ "Other"
      )) %>%
      count(clinic_cat) %>%
      mutate(clinic_cat = reorder(clinic_cat, n))
    ggplot(d, aes(x = clinic_cat, y = n, fill = clinic_cat)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = format(n, big.mark = ",")), hjust = -0.1, size = 3.8) +
      coord_flip() +
      scale_fill_brewer(palette = "Set2") +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(x = NULL, y = "Encounters") +
      theme_hearts()
  })
  
  # ── Patient register ──────────────────────────────────────────────────────────
  output$tbl_patients <- renderDT({
    htn() %>%
      select(
        `Patient ID`   = patient_id,
        NRN            = nrn,
        Year           = visit_year,
        Month          = visit_month_name,
        Gender         = gender,
        Age            = age,
        `Age Group`    = age_group5,
        Parish         = parish,
        Polyclinic     = polyclinic_short,
        `Systolic BP`  = most_recent_systoic,
        `Diastolic BP` = most_recent_diasystoic,
        Controlled     = htn_controlled
      ) %>%
      mutate(Controlled = case_when(
        Controlled == 1 ~ "Yes",
        Controlled == 0 ~ "No",
        TRUE            ~ "—"
      )) %>%
      datatable(
        rownames = FALSE,
        filter   = "top",
        options  = list(pageLength = 20, scrollX = TRUE,
                        columnDefs = list(list(className = "dt-center", targets = "_all")))
      ) %>%
      formatStyle("Controlled",
                  color      = styleEqual(c("Yes","No"), c(HEARTS_GREEN, HEARTS_RED)),
                  fontWeight = "bold")
  })
}

shinyApp(ui, server)