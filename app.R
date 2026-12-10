# =============================================================================
# Softball Coaches Dashboard
# Tabs: Pitching | Hitting | Player Development | Scouting
#
# HOW TO USE
#   1. Put every game / session CSV export in the  data/  folder next to this file.
#   2. Open this file in RStudio and click "Run App".
#   3. New CSVs dropped into data/ are picked up automatically (checks every 5 s).
#
# Packages (install once):
#   install.packages(c("shiny", "bslib", "dplyr", "tidyr", "ggplot2", "DT",
#                      "readr", "stringr", "purrr", "plotly"))
#
# Optional theme files: put ccu-logo.png and styles.css in a folder named www/
# next to this file. Without them the app uses a built-in teal/bronze look.
# Needs R >= 4.1 (uses the |> pipe) and bslib >= 0.5.
# =============================================================================

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(ggplot2)
library(DT)
library(readr)
library(stringr)
library(purrr)
library(plotly)

# ---- SETTINGS (edit these) ---------------------------------------------------
MY_TEAM  <- "COA_CAR_SB"   # exactly as it appears in PitcherTeam / BatterTeam
# Finds your CSV folder whether it is named data, Data, or DATA
DATA_DIR <- local({
  override <- Sys.getenv("TRACKMAN_DATA_DIR", unset = "")
  if (nzchar(override)) normalizePath(path.expand(override), mustWork = FALSE)
  else {
    d <- list.dirs(".", recursive = FALSE, full.names = TRUE)
    m <- d[tolower(basename(d)) %in% c("data", "trackman csv's", "trackman csvs")]
    if (length(m)) normalizePath(m[1], mustWork = FALSE)
    else normalizePath("data", mustWork = FALSE)
  }
})
csv_files <- function(dir = DATA_DIR) {
  f <- list.files(dir, pattern = "\\.csv$", full.names = TRUE,
                  recursive = TRUE, ignore.case = TRUE)
  f[!is.na(file.size(f)) & file.size(f) > 0]
}


# Strike zone in feet (catcher's view). Width = 17 in plate. Height is a
# generic softball zone - adjust to taste.
ZONE_L <- -0.708; ZONE_R <- 0.708
ZONE_B <-  1.5;   ZONE_T <-  3.5

# The raw horizontal location comes out mirrored from a catcher's view in this
# data, so it is flipped for plotting. Set to FALSE if it ever looks backwards.
FLIP_PLATE <- TRUE
plate_x <- function(x) if (FLIP_PLATE) -x else x
PLATE_LABEL <- if (FLIP_PLATE) "Horizontal location (ft, catcher's view)" else "Horizontal location (ft, pitcher's view)"

# ---- CCU THEME COLORS --------------------------------------------------------
ccu_teal   <- "#006F71"
ccu_bronze <- "#A27752"
ccu_black  <- "#111111"
ccu_white  <- "#FFFFFF"
ccu_gray   <- "#A1A1A4"

# ---- SPRAY CHART / FIELD SETTINGS --------------------------------------------
FENCE_FT   <- 220   # outfield fence distance (ft). Set this to your park.
BASE_FT    <- 60    # softball base path (ft)
MIN_HANG   <- 0.5   # sec: below this the tracked path is too short to trust
MIN_DIST   <- 30    # ft:  same idea
RAY_FT     <- 60    # length of the direction-only line for untracked balls
STRONG_MIN <- 60    # exit velo (mph) where "Strong" contact starts;
                    # "Hard" starts at the sidebar hard-hit threshold

quality_palette <- c(Weak = ccu_gray, Strong = ccu_bronze, Hard = ccu_teal)
result_palette  <- c(Hit = ccu_teal, Error = ccu_bronze, Out = ccu_gray,
                     Foul = ccu_black, Other = "#7A7A7A")

# Pitch-outcome colors for the strike-zone chart (Pitching > Pitch outcomes)
outcome_palette <- c("Hard hit"       = "#D62828",   # red
                     "Strong contact" = "#F77F00",   # orange
                     "Weak contact"   = "#FFD60A",   # yellow
                     "Strike / whiff" = "#2E9E4F",   # green
                     "Ball / other"   = "#B7BCBC")   # gray

# Teal / bronze family used to color pitch types on the other pitching charts
PITCH_COLS <- c(ccu_teal, ccu_bronze, ccu_black, "#33A1A3", "#D6B99F",
                "#6B4A2F", "#7A7A7A", "#00A3A6")
pitch_scale_color <- function() scale_color_manual(values = rep(PITCH_COLS, length.out = 24))
pitch_scale_fill  <- function() scale_fill_manual(values = rep(PITCH_COLS, length.out = 24))

# ---- LOGO + CSS (optional files in www/) -------------------------------------
if (dir.exists("www")) addResourcePath("assets", "www")
HAS_LOGO <- file.exists("www/ccu-logo.png")
HAS_CSS  <- file.exists("www/styles.css")

# Used only when www/styles.css is not there
FALLBACK_CSS <- r"---(
/* =========================================================
   CCU SOFTBALL ANALYTICS  -  teal + bronze "bubble" theme
   Drop this file in  www/styles.css  (next to app.R)
   ========================================================= */

:root {
  --ccu-teal: #006F71;
  --ccu-teal-dark: #004F50;
  --ccu-teal-soft: #33A1A3;
  --ccu-bronze: #A27752;
  --ccu-bronze-soft: #D6B99F;
  --ccu-black: #111111;
  --ccu-white: #FFFFFF;
  --ccu-gray: #A1A1A4;
  --ccu-light: #F4F6F6;
  --ccu-ink-soft: #5B6263;

  --bubble-radius: 22px;
  --pill: 999px;
  --shadow-sm: 0 3px 10px rgba(0, 60, 62, 0.08);
  --shadow-md: 0 8px 22px rgba(0, 60, 62, 0.14);
  --shadow-lg: 0 14px 32px rgba(0, 60, 62, 0.20);
  --bubble-gradient: linear-gradient(135deg, #00898C 0%, #006F71 45%, #004F50 100%);
}


/* =========================================================
   PAGE  (soft floating bubbles in the background)
   ========================================================= */

body {
  color: var(--ccu-black);
  font-family: -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, Arial, sans-serif;
  background-color: var(--ccu-light);
  background-image:
    radial-gradient(circle at 8% 12%,  rgba(0, 111, 113, 0.10) 0, rgba(0, 111, 113, 0) 190px),
    radial-gradient(circle at 94% 20%, rgba(162, 119, 82, 0.13) 0, rgba(162, 119, 82, 0) 230px),
    radial-gradient(circle at 80% 88%, rgba(0, 111, 113, 0.09) 0, rgba(0, 111, 113, 0) 260px),
    radial-gradient(circle at 12% 82%, rgba(162, 119, 82, 0.10) 0, rgba(162, 119, 82, 0) 200px);
  background-attachment: fixed;
}

h1, h2, h3, h4 { font-weight: 800; }


/* =========================================================
   NAVBAR
   ========================================================= */

.navbar {
  background: linear-gradient(180deg, #008083 0%, var(--ccu-teal) 60%, #005C5E 100%) !important;
  border-bottom: 4px solid var(--ccu-bronze);
  box-shadow: 0 4px 16px rgba(0, 0, 0, 0.22);
  padding-top: 8px;
  padding-bottom: 8px;
}

.navbar-brand,
.navbar-nav .nav-link { color: white !important; }

.navbar-nav .nav-link {
  margin: 0 3px;
  padding: 7px 18px !important;
  border-radius: var(--pill);
  border-bottom: none;
  font-weight: 700;
  letter-spacing: 0.4px;
  transition: background 0.18s ease, transform 0.18s ease;
}

.navbar-nav .nav-link:hover {
  background: rgba(255, 255, 255, 0.16);
  color: #FFFFFF !important;
  transform: translateY(-1px);
}

.navbar-nav .nav-link.active {
  background: var(--ccu-bronze);
  color: white !important;
  box-shadow: 0 3px 9px rgba(0, 0, 0, 0.22), inset 0 0 0 2px rgba(255, 255, 255, 0.25);
}


/* =========================================================
   NAVBAR LOGO / BRAND BUBBLE
   ========================================================= */

.navbar-brand-custom {
  display: flex;
  align-items: center;
  gap: 12px;
  color: white;
  font-weight: 800;
  letter-spacing: 1px;
}

.navbar-logo { height: 42px; width: auto; }

.brand-bubble {
  display: inline-flex;
  align-items: center;
  justify-content: center;
  width: 44px;
  height: 44px;
  border-radius: 50%;
  background: radial-gradient(circle at 30% 28%, #FFFFFF 0%, #F1E6DB 100%);
  border: 3px solid var(--ccu-bronze);
  color: var(--ccu-teal);
  font-size: 13px;
  font-weight: 900;
  letter-spacing: 0.5px;
  box-shadow: 0 3px 9px rgba(0, 0, 0, 0.28);
}


/* =========================================================
   SIDEBAR
   ========================================================= */

.bslib-sidebar-layout > .sidebar {
  background: rgba(255, 255, 255, 0.92) !important;
  border-right: 3px solid var(--ccu-bronze-soft) !important;
}

.sidebar .help-block,
.sidebar .form-text,
.sidebar .shiny-input-container > .help-block {
  color: var(--ccu-ink-soft);
  font-size: 12.5px;
}


/* =========================================================
   CARDS
   ========================================================= */

.card {
  border: 1px solid #E1E6E6;
  border-top: 5px solid var(--ccu-teal);
  border-radius: var(--bubble-radius);
  box-shadow: var(--shadow-sm);
  overflow: hidden;
  transition: box-shadow 0.2s ease;
}

.card:hover { box-shadow: var(--shadow-md); }

.card-header {
  background: linear-gradient(180deg, #FFFFFF, #F4F6F6);
  border-bottom: 3px solid var(--ccu-bronze);
  color: var(--ccu-teal);
  font-weight: 800;
  letter-spacing: 0.3px;
}


/* =========================================================
   TABS  (pill bubbles)
   ========================================================= */

.nav-tabs {
  gap: 6px;
  margin-bottom: 18px;
  border-bottom: 2px solid #DDE3E3;
  padding-bottom: 10px;
}

.nav-tabs .nav-link {
  border: 2px solid transparent;
  border-radius: var(--pill);
  padding: 7px 18px;
  color: #4F5657;
  font-weight: 700;
  transition: background 0.15s ease, color 0.15s ease;
}

.nav-tabs .nav-link:hover {
  background: rgba(0, 111, 113, 0.09);
  color: var(--ccu-teal);
}

.nav-tabs .nav-link.active {
  background: var(--ccu-teal);
  border-color: var(--ccu-bronze);
  color: white;
  font-weight: 800;
  box-shadow: 0 3px 8px rgba(0, 111, 113, 0.28);
}


/* =========================================================
   INPUTS
   ========================================================= */

label.control-label,
.shiny-input-container > label {
  color: var(--ccu-teal);
  font-size: 12.5px;
  font-weight: 800;
  letter-spacing: 0.5px;
  text-transform: uppercase;
}

.form-control,
.form-select,
.selectize-input {
  border: 2px solid #D5DCDC;
  border-radius: 14px !important;
  box-shadow: none;
}

.form-control:focus,
.form-select:focus,
.selectize-input.focus {
  border-color: var(--ccu-teal);
  box-shadow: 0 0 0 4px rgba(0, 111, 113, 0.15);
}

.selectize-input.has-items .item {
  background: var(--ccu-teal);
  border-radius: var(--pill);
  color: white;
  padding: 2px 10px;
}

.selectize-dropdown .active {
  background: rgba(0, 111, 113, 0.12);
  color: var(--ccu-teal);
}

.form-check-input:checked {
  background-color: var(--ccu-teal);
  border-color: var(--ccu-teal);
}

.btn-primary,
.btn-default {
  border-radius: var(--pill);
  font-weight: 800;
}

.btn-primary {
  background: var(--ccu-teal);
  border-color: var(--ccu-teal);
}


/* =========================================================
   VALUE BOXES  (Player Development)
   ========================================================= */

.bslib-value-box {
  position: relative;
  overflow: hidden;
  border: none !important;
  border-bottom: 6px solid var(--ccu-bronze) !important;
  border-radius: 26px !important;
  background: var(--bubble-gradient) !important;
  box-shadow: var(--shadow-md);
}

.bslib-value-box::after {
  content: "";
  position: absolute;
  right: -34px;
  top: -34px;
  width: 120px;
  height: 120px;
  border-radius: 50%;
  background: radial-gradient(circle at 35% 35%, rgba(255, 255, 255, 0.30), rgba(255, 255, 255, 0));
  pointer-events: none;
}

.bslib-value-box .value-box-title { font-weight: 700; opacity: 0.92; }
.bslib-value-box .value-box-value { font-weight: 900; }


/* =========================================================
   DATA TABLES
   ========================================================= */

.dataTables_wrapper {
  padding: 16px;
  background: white;
  border-radius: 18px;
}

table.dataTable thead th {
  color: var(--ccu-teal);
  border-bottom: 3px solid var(--ccu-bronze) !important;
  font-weight: 800;
}

table.dataTable tbody tr:hover { background: rgba(0, 111, 113, 0.06) !important; }

.dataTables_wrapper .dataTables_paginate .paginate_button {
  border-radius: var(--pill) !important;
  border: none !important;
}

.dataTables_wrapper .dataTables_paginate .paginate_button.current,
.dataTables_wrapper .dataTables_paginate .paginate_button.current:hover {
  background: var(--ccu-teal) !important;
  color: white !important;
}


/* =========================================================
   GRAPH SIZING
   ========================================================= */

.shiny-plot-output {
  max-width: 100%;
  background: white;
  border-radius: 18px;
  overflow: hidden;
}

.html-widget,
.plotly {
  width: 100% !important;
  max-width: 100% !important;
}

.js-plotly-plot .legend .traces:hover { opacity: 0.85; }


/* =========================================================
   PITCH OUTCOMES  (outcome chips + clickable pitch detail)
   ========================================================= */

.outcome-chips {
  display: flex;
  flex-wrap: wrap;
  gap: 10px;
  margin-bottom: 8px;
}

.outcome-chip {
  display: inline-flex;
  align-items: center;
  gap: 8px;
  padding: 6px 16px 6px 8px;
  background: white;
  border: 2px solid #E1E6E6;
  border-radius: var(--pill);
  box-shadow: var(--shadow-sm);
}

.outcome-dot {
  display: inline-block;
  flex: 0 0 auto;
  width: 22px;
  height: 22px;
  border-radius: 50%;
  border: 2px solid white;
  box-shadow: 0 0 0 2px rgba(0, 0, 0, 0.12), inset 0 -3px 5px rgba(0, 0, 0, 0.15);
}

.outcome-count { color: var(--ccu-black); font-size: 18px; font-weight: 900; }
.outcome-name  { color: var(--ccu-ink-soft); font-size: 12.5px; font-weight: 700; }
.outcome-note  { margin: 4px 4px 8px; font-size: 12.5px; }

.pitch-detail-empty {
  margin-top: 14px;
  padding: 18px 22px;
  background: rgba(0, 111, 113, 0.07);
  border: 2px dashed var(--ccu-teal-soft);
  border-radius: var(--bubble-radius);
  color: var(--ccu-teal);
  font-weight: 700;
  text-align: center;
}

.pitch-detail {
  margin-top: 16px;
  padding: 22px 26px;
  background: white;
  border: 1px solid #E1E6E6;
  border-left: 8px solid var(--ccu-bronze);
  border-radius: var(--bubble-radius);
  box-shadow: var(--shadow-md);
}

.pitch-detail-head {
  display: flex;
  align-items: center;
  gap: 10px;
  margin-bottom: 14px;
  color: var(--ccu-teal);
  font-size: 18px;
  font-weight: 900;
}

.bubble-row {
  display: flex;
  flex-wrap: wrap;
  justify-content: center;
  gap: 22px;
  margin: 6px 0 18px;
}

/* Round bubble stat: pitch type / velo / spin */
.stat-bubble {
  display: flex;
  flex-direction: column;
  align-items: center;
  justify-content: center;
  width: 138px;
  height: 138px;
  padding: 10px;
  border-radius: 50%;
  border: 5px solid var(--ccu-bronze);
  background: radial-gradient(circle at 30% 25%, #00A3A6 0%, var(--ccu-teal) 50%, var(--ccu-teal-dark) 100%);
  color: white;
  text-align: center;
  box-shadow: var(--shadow-md), inset 0 -8px 14px rgba(0, 0, 0, 0.22);
  transition: transform 0.2s ease;
}

.stat-bubble:hover { transform: translateY(-5px) scale(1.04); }

.stat-bubble-value {
  max-width: 100%;
  font-size: 26px;
  font-weight: 900;
  line-height: 1.05;
  overflow-wrap: anywhere;
}

.stat-bubble-label {
  margin-top: 6px;
  color: var(--ccu-bronze-soft);
  font-size: 10.5px;
  font-weight: 800;
  letter-spacing: 1px;
}

.pitch-detail-table th {
  width: 32%;
  color: var(--ccu-teal);
  font-weight: 800;
}


/* =========================================================
   HOME PAGE  (original site classes, kept + bubble-ified)
   ========================================================= */

.home-page {
  min-height: calc(100vh - 70px);
  padding: 50px 30px 70px;
  background: linear-gradient(180deg, rgba(0, 111, 113, 0.08), rgba(255, 255, 255, 0));
}

.hero-section { text-align: center; margin-bottom: 45px; }
.hero-logo { max-height: 130px; max-width: 230px; margin-bottom: 20px; }

.hero-section h1 {
  margin: 0;
  color: var(--ccu-black);
  font-size: 44px;
  font-weight: 900;
  letter-spacing: 2px;
}

.hero-section h3 {
  margin-top: 8px;
  color: var(--ccu-teal);
  font-size: 20px;
  font-weight: 800;
  letter-spacing: 5px;
}

.quadrant-grid {
  display: grid;
  grid-template-columns: 1fr 1fr;
  gap: 24px;
  max-width: 1000px;
  margin: auto;
}

.quadrant-card {
  position: relative;
  overflow: hidden;
  height: 205px;
  border: none !important;
  border-bottom: 8px solid var(--ccu-bronze) !important;
  border-radius: 40px !important;
  background: var(--bubble-gradient) !important;
  color: white !important;
  font-size: 25px !important;
  font-weight: 900 !important;
  letter-spacing: 1.5px;
  box-shadow: var(--shadow-md);
  transition: transform 0.2s ease, box-shadow 0.2s ease;
}

.quadrant-card::before {
  content: "";
  position: absolute;
  left: -40px;
  top: -50px;
  width: 170px;
  height: 170px;
  border-radius: 50%;
  background: radial-gradient(circle at 35% 35%, rgba(255, 255, 255, 0.28), rgba(255, 255, 255, 0));
  pointer-events: none;
}

.quadrant-card:hover { transform: translateY(-8px) scale(1.01); box-shadow: var(--shadow-lg); }


/* =========================================================
   CONTENT / PLAYER PAGES
   ========================================================= */

.content-page,
.player-profile-page { max-width: 1300px; margin: auto; padding: 35px 30px 70px; }

.page-title {
  border-left: 7px solid var(--ccu-bronze);
  padding-left: 17px;
  margin-bottom: 30px;
}

.page-title h1 { margin: 0; color: var(--ccu-teal); font-size: 38px; font-weight: 900; }
.page-title p  { margin: 6px 0 0; color: #686D6E; }

.player-card {
  min-height: 230px;
  margin: 13px 4px;
  padding: 28px 23px;
  background: white;
  border: 1px solid #E1E4E4;
  border-top: 5px solid var(--ccu-teal);
  border-radius: 26px;
  text-align: center;
  box-shadow: var(--shadow-sm);
  transition: transform 0.2s ease, box-shadow 0.2s ease;
}

.player-card:hover { transform: translateY(-6px); box-shadow: var(--shadow-md); }

.player-number {
  display: inline-flex;
  align-items: center;
  justify-content: center;
  min-width: 62px;
  height: 62px;
  padding: 0 10px;
  border-radius: 50%;
  background: rgba(162, 119, 82, 0.14);
  border: 3px solid var(--ccu-bronze);
  color: var(--ccu-bronze);
  font-size: 28px;
  font-weight: 900;
}

.player-card h3 { margin: 10px 0 4px; font-size: 22px; font-weight: 800; }
.player-position { color: var(--ccu-teal); font-weight: 800; }
.player-card p { color: #686D6E; }

.player-button {
  width: 100%;
  margin-top: 12px;
  padding: 10px 14px;
  border: none !important;
  border-radius: var(--pill) !important;
  background: var(--ccu-teal) !important;
  color: white !important;
  font-weight: 800 !important;
}

.player-button:hover { background: #00585A !important; }

.profile-header {
  margin-bottom: 25px;
  padding: 30px 34px;
  background: var(--bubble-gradient);
  border-bottom: 6px solid var(--ccu-bronze);
  border-radius: 30px;
  color: white;
  box-shadow: var(--shadow-md);
}

.profile-number { color: #D6B99F; font-size: 28px; font-weight: 900; }
.profile-header h1 { margin: 0; font-size: 39px; font-weight: 900; }
.profile-header h4 { margin-top: 8px; color: rgba(255, 255, 255, 0.90); }
.profile-header p  { margin-bottom: 0; color: rgba(255, 255, 255, 0.75); }


/* =========================================================
   STAT GRID / STAT CARDS
   ========================================================= */

.stat-grid {
  display: grid;
  grid-template-columns: repeat(auto-fit, minmax(190px, 1fr));
  gap: 18px;
  margin-top: 25px;
}

.stat-card {
  padding: 25px 18px;
  background: white;
  border: 1px solid #E2E5E5;
  border-top: 5px solid var(--ccu-teal);
  border-radius: 24px;
  text-align: center;
  box-shadow: var(--shadow-sm);
}

.stat-value { color: var(--ccu-black); font-size: 30px; font-weight: 900; }
.stat-label { margin-top: 6px; color: #74797A; font-size: 12px; font-weight: 800; letter-spacing: 1px; }

.hard-hit-card { background: var(--bubble-gradient); border-top: 5px solid var(--ccu-bronze); }
.hard-hit-card .stat-value { color: white; }
.hard-hit-card .stat-label { color: rgba(255, 255, 255, 0.82); }


/* =========================================================
   SPRAY CHART CONTROLS / COMING SOON
   ========================================================= */

.flight-controls {
  margin-bottom: 15px;
  padding: 15px 20px;
  background: white;
  border-left: 5px solid var(--ccu-bronze);
  border-radius: 18px;
  box-shadow: var(--shadow-sm);
}

.flight-controls label { color: var(--ccu-teal); font-weight: 800; }

.spray-controls { display: flex; flex-wrap: wrap; align-items: center; gap: 8px 32px; }
.spray-controls .shiny-input-container,
.spray-controls .form-group { margin-bottom: 0; }

.coming-soon-card {
  padding: 35px;
  background: white;
  border-left: 6px solid var(--ccu-teal);
  border-radius: 22px;
  box-shadow: var(--shadow-sm);
}


/* =========================================================
   MOBILE
   ========================================================= */

@media (max-width: 800px) {
  .quadrant-grid { grid-template-columns: 1fr; }
  .hero-section h1 { font-size: 32px; }
  .hero-section h3 { font-size: 16px; }
  .profile-header h1 { font-size: 30px; }
  .stat-grid { grid-template-columns: 1fr 1fr; }
  .stat-bubble { width: 112px; height: 112px; }
  .stat-bubble-value { font-size: 21px; }
  .bubble-row { gap: 14px; }
  .navbar-nav .nav-link { padding: 7px 14px !important; }
}

@media (max-width: 500px) {
  .stat-grid { grid-template-columns: 1fr; }
}

/* Multi-player selectors and count tables */
.selectize-input { min-height: 42px; }
.selectize-input.has-items .item { white-space: normal; max-width: 100%; }
.stat-bubble-pitch .stat-bubble-value { font-size: 19px; overflow-wrap: anywhere; }

/* Restore prominent outcome bubbles and preserve their shape in flex layouts. */
.outcome-chip { min-height: 54px; padding: 7px 16px 7px 9px; }
.outcome-dot { width: 34px; height: 34px; flex: 0 0 34px; background-image: radial-gradient(circle at 30% 25%, rgba(255,255,255,.65), transparent 65%) !important; box-shadow: 0 2px 6px rgba(0,0,0,.22), inset 0 -4px 7px rgba(0,0,0,.18); }
.stat-bubble { flex-shrink: 0; box-sizing: border-box; }
.stat-bubble-pitch .stat-bubble-value { font-size: clamp(15px, 2vw, 19px); }

)---"

# ---- COLUMN GROUPS -----------------------------------------------------------
NUM_COLS <- c("RelSpeed", "SpinRate", "InducedVertBreak", "HorzBreak", "Extension",
              "RelHeight", "RelSide", "PlateLocSide", "PlateLocHeight",
              "ExitSpeed", "Angle", "Direction", "Bearing", "Distance", "HangTime",
              "Balls", "Strikes", "Inning", "PAofInning", "PitchNo",
              # TrackMan ball-flight polynomials (used for the spray-chart paths)
              paste0("HitTrajectory", rep(c("X", "Y", "Z"), each = 9), "c", 0:8))

SWING_CALLS  <- c("StrikeSwinging", "FoulBallFieldable", "FoulBallNotFieldable", "InPlay")
STRIKE_CALLS <- c("StrikeCalled", SWING_CALLS)

PIT_METRICS <- c("Avg velo (mph)" = "Velo", "Max velo (mph)" = "MaxVelo",
                 "Spin rate (rpm)" = "Spin", "Induced vert break (in)" = "IVB",
                 "Horizontal break (in)" = "HB", "Extension (ft)" = "Ext",
                 "Zone %" = "Zone", "Strike %" = "Strike", "Whiff %" = "Whiff",
                 "CSW %" = "CSW", "Chase %" = "Chase")
HIT_METRICS <- c("Avg exit velo (mph)" = "EV", "Max exit velo (mph)" = "MaxEV",
                 "Avg launch angle" = "LA", "Hard-hit %" = "HardHit",
                 "Swing %" = "Swing", "Whiff %" = "Whiff", "Chase %" = "Chase",
                 "Z-contact %" = "ZContact", "AVG" = "AVG", "OBP" = "OBP",
                 "SLG" = "SLG", "OPS" = "OPS")

# ---- SMALL HELPERS -----------------------------------------------------------
rate <- function(n, d) ifelse(d == 0, NA_real_, n / d)
smean <- function(x) if (length(x) == 0 || all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
smax  <- function(x) if (length(x) == 0 || all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
fmt   <- function(x, digits = 1) ifelse(is.na(x), "-", formatC(x, format = "f", digits = digits))

# Round for display: 1 decimal everywhere, 3 decimals for slash-line stats
round_df <- function(df, d3 = c("AVG", "OBP", "SLG", "OPS")) {
  df |>
    mutate(across(where(is.numeric) & !any_of(d3), ~ round(.x, 1)),
           across(any_of(d3), ~ round(.x, 3)))
}

show_table <- function(df, page = 15) {
  datatable(round_df(df), rownames = FALSE,
            options = list(pageLength = page, scrollX = TRUE, dom = "tip"))
}

need_rows <- function(d, msg = "No data for this selection.") {
  validate(need(!is.null(d) && nrow(d) > 0, msg))
}

# ---- DATA LOADING ------------------------------------------------------------
load_data <- function(dir = DATA_DIR) {
  files <- csv_files(dir)
  if (!length(files)) stop("No CSV files found in: ", dir)
  raw <- map_dfr(files, function(f) {
    x <- read_csv(f, col_types = cols(.default = col_character()),
                  progress = FALSE, show_col_types = FALSE)
    names(x) <- trimws(names(x))
    required <- c("PitchUID", "Date", "GameID", "Pitcher", "Batter",
                  "PitcherTeam", "BatterTeam", "HomeTeam", "AwayTeam",
                  "Inning", "Top/Bottom", "PAofInning", "PitchCall")
    missing <- setdiff(required, names(x))
    if (length(missing)) stop(basename(f), ": missing columns: ", paste(missing, collapse = ", "))
    optional <- c(NUM_COLS, "KorBB", "PlayResult", "TaggedPitchType",
                  "BatterSide", "PitcherThrows", "Time", "HitLandingConfidence")
    for (nm in setdiff(optional, names(x))) x[[nm]] <- rep(NA_character_, nrow(x))
    x$PitchUID <- trimws(x$PitchUID)
    absent <- is.na(x$PitchUID) | x$PitchUID == ""
    if (any(absent)) x$PitchUID[absent] <- paste0("missing:", f, ":", which(absent))
    x
  })
  if (!nrow(raw)) stop("CSV files contain no data rows.")
  for (nm in c("PitcherTeam", "BatterTeam", "HomeTeam", "AwayTeam"))
    raw[[nm]] <- trimws(raw[[nm]])
  dates <- trimws(raw$Date)
  parsed <- as.Date(rep(NA_character_, length(dates)))
  for (format in c("%Y-%m-%d", "%m/%d/%Y", "%m/%d/%y")) {
    idx <- which(is.na(parsed) & !is.na(dates))
    parsed[idx] <- as.Date(dates[idx], format = format)
  }
  if (anyNA(parsed)) stop("Missing or unrecognized Date values in CSV exports.")
  raw$Date <- parsed

  raw |>
    filter(!is.na(PitchUID)) |>
    distinct(PitchUID, .keep_all = TRUE) |>
    mutate(across(any_of(NUM_COLS), ~ suppressWarnings(as.numeric(.x))),
           Date = as.Date(Date),
           across(c(PitchCall, KorBB, PlayResult, TaggedPitchType, BatterSide, PitcherThrows),
                  ~ replace_na(.x, "Undefined"))) |>
    mutate(
      # session label ---------------------------------------------------------
      Opp = case_when(
        HomeTeam == AwayTeam ~ "Intrasquad",
        HomeTeam == MY_TEAM  ~ AwayTeam,
        AwayTeam == MY_TEAM  ~ HomeTeam,
        TRUE                 ~ paste(AwayTeam, "@", HomeTeam)),
      Session = paste0(format(Date, "%b %d"), " - ", Opp, " (",
                       coalesce(str_extract(GameID, "[A-Za-z]+-\\d+$"), GameID), ")"),
      PA_ID   = paste(GameID, Inning, `Top/Bottom`, PAofInning, Batter, sep = "|"),
      # pitch-level flags -----------------------------------------------------
      in_zone = coalesce(PlateLocSide >= ZONE_L & PlateLocSide <= ZONE_R &
                         PlateLocHeight >= ZONE_B & PlateLocHeight <= ZONE_T, FALSE),
      swing   = PitchCall %in% SWING_CALLS,
      whiff   = PitchCall == "StrikeSwinging",
      contact = swing & !whiff,
      chase   = swing & !in_zone,
      bbe     = PitchCall == "InPlay" & !is.na(ExitSpeed),
      pa_end  = PitchCall %in% c("InPlay", "HitByPitch") | KorBB %in% c("Strikeout", "Walk"),
      is_hit  = PlayResult %in% c("Single", "Double", "Triple", "HomeRun"),
      total_bases = case_when(PlayResult == "Single" ~ 1, PlayResult == "Double" ~ 2,
                              PlayResult == "Triple" ~ 3, PlayResult == "HomeRun" ~ 4,
                              TRUE ~ 0),
      count_state = case_when(
        Balls == 0 & Strikes == 0 ~ "First pitch",
        Strikes == 2              ~ "Two strikes",
        Balls > Strikes           ~ "Hitter ahead",
        Strikes > Balls           ~ "Pitcher ahead",
        TRUE                      ~ "Even")
    ) |> group_by(Date, PA_ID, Pitcher) |> arrange(PitchNo, .by_group = TRUE) |>
    mutate(PreviousPitch = if_else(!is.na(PitchNo) & !is.na(lag(PitchNo)) &
                                    PitchNo == lag(PitchNo) + 1,
                                    lag(TaggedPitchType), NA_character_)) |> ungroup()
}

# ---- COUNT AND SEQUENCE ANALYTICS --------------------------------------------
player_pick <- function(id, label, choices, current = NULL) {
  choices <- sort(unique(choices[!is.na(choices) & nzchar(choices)]))
  selected <- if (is.null(current)) "All" else intersect(current, c("All", choices))
  if (!length(selected)) selected <- "All"
  selectizeInput(id, label, choices = c("All players" = "All", choices),
                 selected = selected, multiple = TRUE,
                 options = list(plugins = list("remove_button")))
}
all_players <- function(x) is.null(x) || !length(setdiff(x, "All"))
valid_counts <- function(d) {
  d |> filter(Balls %in% 0:3, Strikes %in% 0:2) |>
    mutate(Count = paste(Balls, Strikes, sep = "-"))
}
strike_by_count <- function(d) {
  valid_counts(d) |> group_by(Pitcher, Balls, Strikes, Count) |>
    summarise(Pitches = n(), StrikesThrown = sum(PitchCall %in% STRIKE_CALLS),
              `Strike%` = 100 * rate(StrikesThrown, Pitches), .groups = "drop") |>
    arrange(Pitcher, Balls, Strikes) |> select(-Balls, -Strikes)
}
known_type <- function(x) !is.na(x) & !x %in% c("", "Undefined", "Unknown")
pitch_probability <- function(d, sequence = FALSE) {
  d <- valid_counts(d) |> filter(known_type(TaggedPitchType))
  if (sequence) d <- d |> filter(known_type(PreviousPitch))
  keys <- c("Pitcher", "Balls", "Strikes", "Count", if (sequence) "PreviousPitch")
  d |> group_by(across(all_of(keys)), TaggedPitchType) |>
    summarise(N = n(), .groups = "drop_last") |>
    mutate(Sample = sum(N), Probability = 100 * N / Sample,
           `Most likely` = paste(sort(TaggedPitchType[N == max(N)]), collapse = " / ")) |>
    ungroup() |> select(-N) |>
    pivot_wider(names_from = TaggedPitchType, values_from = Probability,
                names_prefix = "P(%): ", values_fill = 0) |>
    arrange(Pitcher, Balls, Strikes) |> select(-Balls, -Strikes)
}
hitting_by_count <- function(d, threshold) {
  valid_counts(d) |> group_by(Batter, Balls, Strikes, Count) |>
    summarise(Pitches = n(), Swings = sum(swing), Contact = sum(contact),
              InPlay = sum(PitchCall == "InPlay"), Hits = sum(is_hit),
              AB = sum(pa_end & KorBB != "Walk" & PitchCall != "HitByPitch" &
                         !str_detect(PlayResult, "^Sacrifice")),
              AVG = rate(Hits, AB), `Contact%` = 100 * rate(Contact, Swings),
              `Hit per pitch%` = 100 * rate(Hits, Pitches),
              Tracked = sum(bbe), `Avg EV` = smean(ExitSpeed[bbe]),
              `Hard Hit%` = 100 * rate(sum(bbe & ExitSpeed >= threshold, na.rm = TRUE), Tracked),
              .groups = "drop") |>
    arrange(Batter, Balls, Strikes) |> select(-Balls, -Strikes)
}

# ---- SUMMARY FUNCTIONS (shared by every tab) ---------------------------------
# Pitching: one row per group in `by`
arsenal <- function(d, by = "TaggedPitchType") {
  d |>
    group_by(across(all_of(by))) |>
    summarise(
      Pitches = n(),
      Velo    = smean(RelSpeed),
      MaxVelo = smax(RelSpeed),
      Spin    = smean(SpinRate),
      IVB     = smean(InducedVertBreak),
      HB      = smean(HorzBreak),
      Ext     = smean(Extension),
      Zone    = rate(sum(in_zone), n()) * 100,
      Strike  = rate(sum(PitchCall %in% STRIKE_CALLS), n()) * 100,
      Whiff   = rate(sum(whiff), sum(swing)) * 100,
      CSW     = rate(sum(PitchCall %in% c("StrikeCalled", "StrikeSwinging")), n()) * 100,
      Chase   = rate(sum(chase), sum(!in_zone)) * 100,
      .groups = "drop_last") |>
    mutate(Usage = Pitches / sum(Pitches) * 100, .after = Pitches) |>
    ungroup()
}

arsenal_display <- function(a) {
  rename(a, any_of(c("Pitch" = "TaggedPitchType", "Max Velo" = "MaxVelo",
                     "Usage%" = "Usage", "Zone%" = "Zone", "Strike%" = "Strike",
                     "Whiff%" = "Whiff", "CSW%" = "CSW", "Chase%" = "Chase")))
}

# Hitting: one row per group in `by`
hit_summary <- function(d, by = "Batter", hard_hit = 60) {
  d |>
    group_by(across(all_of(by))) |>
    summarise(
      Bats    = paste(sort(unique(BatterSide)), collapse = "/"),
      Pitches = n(),
      PA      = sum(pa_end),
      BB      = sum(KorBB == "Walk"),
      HBP     = sum(PitchCall == "HitByPitch"),
      K       = sum(KorBB == "Strikeout"),
      SAC     = sum(str_detect(PlayResult, "^Sacrifice")),
      H       = sum(is_hit),
      X2B     = sum(PlayResult == "Double"),
      X3B     = sum(PlayResult == "Triple"),
      HR      = sum(PlayResult == "HomeRun"),
      TB      = sum(total_bases),
      swings  = sum(swing),
      whiffs  = sum(whiff),
      z_sw    = sum(swing & in_zone),
      z_con   = sum(contact & in_zone),
      o_n     = sum(!in_zone),
      chases  = sum(chase),
      BBE     = sum(bbe),
      EV      = smean(ExitSpeed[bbe]),
      MaxEV   = smax(ExitSpeed[bbe]),
      LA      = smean(Angle[bbe]),
      hard    = sum(bbe & ExitSpeed >= hard_hit, na.rm = TRUE),
      .groups = "drop") |>
    mutate(
      AB       = PA - BB - HBP - SAC,
      AVG      = rate(H, AB),
      OBP      = rate(H + BB + HBP, PA),
      SLG      = rate(TB, AB),
      OPS      = OBP + SLG,
      Kpct     = rate(K, PA) * 100,
      BBpct    = rate(BB, PA) * 100,
      Swing    = rate(swings, Pitches) * 100,
      Whiff    = rate(whiffs, swings) * 100,
      Chase    = rate(chases, o_n) * 100,
      ZContact = rate(z_con, z_sw) * 100,
      HardHit  = rate(hard, BBE) * 100
    )
}

hit_results_display <- function(h, by = "Batter") {
  h |>
    select(any_of(c(by, "Bats")), PA, AB, H, X2B, X3B, HR, BB, HBP, K, AVG, OBP, SLG, OPS, Kpct, BBpct) |>
    rename(any_of(c("2B" = "X2B", "3B" = "X3B", "K%" = "Kpct", "BB%" = "BBpct")))
}

hit_quality_display <- function(h, by = "Batter") {
  h |>
    select(any_of(c(by, "Bats")), Pitches, BBE, EV, MaxEV, LA, HardHit, Swing, Whiff, Chase, ZContact) |>
    rename(any_of(c("Avg EV" = "EV", "Max EV" = "MaxEV", "Avg LA" = "LA",
                    "Hard Hit%" = "HardHit", "Swing%" = "Swing", "Whiff%" = "Whiff",
                    "Chase%" = "Chase", "Z-Contact%" = "ZContact")))
}

# ---- PLOT FUNCTIONS ----------------------------------------------------------
theme_sb <- function() {
  theme_minimal(base_size = 14) +
    theme(legend.position  = "bottom",
          panel.grid.minor = element_blank(),
          panel.grid.major = element_line(color = "#E4EAEA"),
          axis.title       = element_text(color = "#4A5253", face = "bold", size = 11),
          plot.title       = element_text(face = "bold", color = ccu_teal),
          plot.background  = element_rect(fill = "white", color = NA))
}

zone_layers <- function() {
  list(
    annotate("rect", xmin = ZONE_L, xmax = ZONE_R, ymin = ZONE_B, ymax = ZONE_T,
             fill = ccu_teal, alpha = 0.06, color = ccu_teal, linewidth = 1.1),
    coord_equal(xlim = c(-2.2, 2.2), ylim = c(0, 5.2))
  )
}

plot_location <- function(d) {
  ggplot(d, aes(plate_x(PlateLocSide), PlateLocHeight, color = TaggedPitchType)) +
    geom_point(size = 3.5, alpha = 0.85) +
    pitch_scale_color() +
    zone_layers() +
    labs(x = PLATE_LABEL, y = "Height (ft)", color = NULL) +
    theme_sb()
}

plot_movement <- function(d) {
  ggplot(d, aes(HorzBreak, InducedVertBreak, color = TaggedPitchType)) +
    geom_hline(yintercept = 0, color = "grey70") +
    geom_vline(xintercept = 0, color = "grey70") +
    geom_point(size = 3.5, alpha = 0.85) +
    pitch_scale_color() +
    labs(x = "Horizontal break (in)", y = "Induced vertical break (in)", color = NULL) +
    theme_sb()
}

plot_velo <- function(d) {
  ggplot(d, aes(TaggedPitchType, RelSpeed, fill = TaggedPitchType)) +
    geom_boxplot(alpha = 0.5, outlier.shape = NA, show.legend = FALSE) +
    geom_jitter(width = 0.15, alpha = 0.5, size = 1.5, show.legend = FALSE) +
    pitch_scale_fill() +
    labs(x = NULL, y = "Release speed (mph)") +
    theme_sb()
}

plot_swing_map <- function(d) {
  d <- d |>
    mutate(Outcome = case_when(
      whiff                        ~ "Whiff",
      PitchCall %in% c("FoulBallFieldable", "FoulBallNotFieldable") ~ "Foul ball",
      swing                        ~ "Swing - in play",
      PitchCall == "StrikeCalled"  ~ "Called strike",
      TRUE                         ~ "Take (ball)"))
  ggplot(d, aes(plate_x(PlateLocSide), PlateLocHeight, color = Outcome)) +
    geom_point(size = 3, alpha = 0.8) +
    scale_color_manual(values = c("Whiff" = "#d73027", "Foul ball" = "#7b3294",
                                  "Swing - in play" = "#4575b4",
                                  "Called strike" = "#fdae61", "Take (ball)" = "grey60")) +
    zone_layers() +
    labs(x = PLATE_LABEL, y = "Height (ft)", color = NULL) +
    theme_sb()
}

# Called strikes (red), hard-hit balls (green), swings and misses (blue), hits (black)
plot_hit_map <- function(d, ev_cut = 68) {
  hh_label <- paste0("Hard hit (> ", ev_cut, " mph)")
  d <- d |>
    mutate(Type = case_when(
      PitchCall == "StrikeCalled"        ~ "Called strike",
      whiff                              ~ "Swing and miss",
      is_hit                             ~ "Hit",
      bbe & ExitSpeed > ev_cut           ~ hh_label,
      TRUE                               ~ NA_character_)) |>
    filter(!is.na(Type))
  need_rows(d, "No called strikes, swings and misses, or hard-hit balls for this selection.")
  cols <- setNames(c("red", "#2ca02c", "blue", "black"),
                   c("Called strike", hh_label, "Swing and miss", "Hit"))
  ggplot(d, aes(plate_x(PlateLocSide), PlateLocHeight, color = Type)) +
    geom_point(size = 3.5, alpha = 0.85) +
    scale_color_manual(values = cols) +
    zone_layers() +
    labs(x = PLATE_LABEL, y = "Height (ft)", color = NULL) +
    theme_sb()
}

# ---- PITCH OUTCOME STRIKE-ZONE HELPERS ---------------------------------------
# Classifies every pitch with a tracked location:
#   Hard hit (red)       in play, exit velo >= hard-hit threshold (sidebar)
#   Strong contact (orange)  in play, exit velo >= STRONG_MIN but below "hard"
#   Weak contact (yellow)    in play, anything softer
#   Strike / whiff (green)   swinging strike, called strike, or foul
#   Ball / other (gray)      balls, HBP, and in-play with no exit velo
pitch_prep <- function(d, hard_min = 70) {
  strong_min <- min(STRONG_MIN, hard_min)
  d |>
    filter(!is.na(PlateLocSide), !is.na(PlateLocHeight)) |>
    mutate(
      Outcome = factor(
        case_when(
          PitchCall == "InPlay" & !is.na(ExitSpeed) & ExitSpeed >= hard_min   ~ "Hard hit",
          PitchCall == "InPlay" & !is.na(ExitSpeed) & ExitSpeed >= strong_min ~ "Strong contact",
          PitchCall == "InPlay" & !is.na(ExitSpeed)                           ~ "Weak contact",
          PitchCall %in% c("StrikeSwinging", "StrikeCalled",
                           "FoulBallFieldable", "FoulBallNotFieldable")        ~ "Strike / whiff",
          TRUE                                                                ~ "Ball / other"),
        levels = names(outcome_palette)),
      CallLabel = case_when(
        PitchCall == "StrikeSwinging"                              ~ "Swing and miss",
        PitchCall == "StrikeCalled"                                ~ "Called strike",
        PitchCall %in% c("FoulBallFieldable", "FoulBallNotFieldable") ~ "Foul ball",
        PitchCall == "InPlay"                                      ~ "In play",
        PitchCall == "BallCalled"                                  ~ "Ball",
        PitchCall == "HitByPitch"                                  ~ "Hit by pitch",
        TRUE                                                       ~ PitchCall),
      HoverText = paste0(
        "<b>", TaggedPitchType, "</b> - ", CallLabel,
        "<br>Velo: ", fmt(RelSpeed), " mph",
        "<br>Spin: ", fmt(SpinRate, 0), " rpm",
        ifelse(PitchCall == "InPlay" & !is.na(ExitSpeed),
               paste0("<br>Exit velo: ", fmt(ExitSpeed), " mph"), ""),
        "<br><i>Click for full pitch details</i>")
    )
}

# Strike zone (3x3 grid + shadow/chase border + home plate), catcher's view.
# `key = PitchUID` lets a click be matched back to its pitch.
pitch_zone_ggplot <- function(df) {
  pad <- 0.25                                   # "shadow zone" margin (ft)
  xs  <- seq(ZONE_L, ZONE_R, length.out = 4)
  ys  <- seq(ZONE_B, ZONE_T, length.out = 4)
  half <- (ZONE_R - ZONE_L) / 2
  plate <- data.frame(x = c(-half, half, half, 0, -half),
                      y = c(0.75, 0.75, 0.40, 0.05, 0.40))
  df$px <- plate_x(df$PlateLocSide)

  ggplot() +
    annotate("rect", xmin = ZONE_L - pad, xmax = ZONE_R + pad,
             ymin = ZONE_B - pad, ymax = ZONE_T + pad,
             fill = ccu_bronze, alpha = 0.10, color = ccu_bronze,
             linetype = "dashed", linewidth = 0.5) +
    annotate("rect", xmin = ZONE_L, xmax = ZONE_R, ymin = ZONE_B, ymax = ZONE_T,
             fill = ccu_teal, alpha = 0.07, color = NA) +
    annotate("segment", x = xs[2:3], xend = xs[2:3], y = ZONE_B, yend = ZONE_T,
             color = ccu_teal, alpha = 0.35, linewidth = 0.5) +
    annotate("segment", x = ZONE_L, xend = ZONE_R, y = ys[2:3], yend = ys[2:3],
             color = ccu_teal, alpha = 0.35, linewidth = 0.5) +
    annotate("rect", xmin = ZONE_L, xmax = ZONE_R, ymin = ZONE_B, ymax = ZONE_T,
             fill = NA, color = ccu_teal, linewidth = 1.3) +
    geom_polygon(data = plate, aes(x, y), fill = "white", color = ccu_black, linewidth = 0.6) +
    geom_point(data = df,
               aes(x = px, y = PlateLocHeight, color = Outcome,
                   text = HoverText, key = PitchUID),
               size = 6.5, alpha = 0.96) +
    scale_color_manual(values = outcome_palette, name = NULL) +
    coord_fixed(xlim = c(-2.2, 2.2), ylim = c(0, 5)) +
    labs(x = PLATE_LABEL, y = "Height (ft)") +
    theme_sb()
}

# Round "bubble" stat used in the pitch detail panel
stat_bubble <- function(value, label) {
  div(class = if (label == "PITCH TYPE") "stat-bubble stat-bubble-pitch" else "stat-bubble",
      div(class = "stat-bubble-value", value),
      div(class = "stat-bubble-label", label))
}

# ---- SPRAY CHART HELPERS (landing spot + real flight paths) -------------------
# TrackMan HitTrajectory columns: X = toward center field, Y = height,
# Z = lateral (+ = right field). Each is a polynomial in time (degree 8).
poly_eval <- function(coefs, t) {
  coefs[is.na(coefs)] <- 0
  as.vector(outer(t, 0:8, "^") %*% coefs)
}

# Adds landing coordinates, tracked flag, color groups and hover text.
# Landing spot uses Bearing (where it landed), NOT Direction (launch direction).
spray_prep <- function(d, include_fouls = FALSE, hard_min = 70) {
  d <- d |> filter(!is.na(ExitSpeed), !is.na(Direction))
  if (!include_fouls) d <- d |> filter(bbe)
  strong_min <- min(STRONG_MIN, hard_min)

  d |>
    mutate(
      Tracked = coalesce(
        HangTime >= MIN_HANG & Distance >= MIN_DIST &
          !is.na(Bearing) & !is.na(HitTrajectoryXc1),
        FALSE),
      LandX = Distance * sin(Bearing * pi / 180),
      LandY = Distance * cos(Bearing * pi / 180),
      RayX  = RAY_FT * sin(Direction * pi / 180),
      RayY  = RAY_FT * cos(Direction * pi / 180),
      EndX  = if_else(Tracked, LandX, RayX),
      EndY  = if_else(Tracked, LandY, RayY),
      ContactGroup = factor(
        case_when(ExitSpeed < strong_min ~ "Weak",
                  ExitSpeed < hard_min   ~ "Strong",
                  TRUE                   ~ "Hard"),
        levels = c("Weak", "Strong", "Hard")),
      ResultGroup = factor(
        case_when(
          PlayResult %in% c("Single", "Double", "Triple", "HomeRun")     ~ "Hit",
          PlayResult == "Error"                                          ~ "Error",
          PlayResult %in% c("Out", "FieldersChoice", "Sacrifice")        ~ "Out",
          str_detect(PitchCall, "Foul")                                  ~ "Foul",
          TRUE                                                           ~ "Other"),
        levels = c("Hit", "Error", "Out", "Foul", "Other")),
      ResultLabel = case_when(
        PlayResult %in% c("Undefined", NA) & str_detect(PitchCall, "Foul") ~ "Foul ball",
        PlayResult %in% c("Undefined", NA)                                 ~ PitchCall,
        TRUE                                                               ~ PlayResult),
      HoverText = paste0(
        "<b>", ResultLabel, "</b>",
        "<br>", Batter, " | ", format(Date, "%b %d"),
        "<br>Pitch: ", TaggedPitchType,
        "<br>Exit Velocity: ", round(ExitSpeed, 1), " mph",
        "<br>Launch Angle: ", round(Angle, 1), "\u00b0",
        ifelse(Tracked,
               paste0("<br>Distance: ", round(Distance), " ft",
                      "<br>Hang Time: ", round(HangTime, 2), " s"),
               "<br><i>Direction only (path not tracked far enough)</i>"),
        "<br>Landing confidence: ", coalesce(HitLandingConfidence, "n/a"))
    )
}

# Real flight paths from the trajectory polynomials
build_flight_paths <- function(df, n = 60) {
  df <- df |> filter(Tracked)
  if (nrow(df) == 0) return(NULL)

  cx <- paste0("HitTrajectoryXc", 0:8)
  cy <- paste0("HitTrajectoryYc", 0:8)
  cz <- paste0("HitTrajectoryZc", 0:8)

  paths <- map_dfr(seq_len(nrow(df)), function(i) {
    r <- df[i, ]
    t <- seq(0, r$HangTime, length.out = n)
    tibble(
      PitchUID = r$PitchUID,
      Forward  = poly_eval(unlist(r[cx], use.names = FALSE), t),
      Height   = pmax(poly_eval(unlist(r[cy], use.names = FALSE), t), 0),
      Lateral  = poly_eval(unlist(r[cz], use.names = FALSE), t)
    )
  })

  paths |>
    mutate(Carry = sqrt(Forward^2 + Lateral^2)) |>
    left_join(df |> select(PitchUID, ContactGroup, ResultGroup, HoverText),
              by = "PitchUID")
}

# Field drawn to scale (home plate at 0,0; x = lateral, y = toward CF)
field_geometry <- function(fence = FENCE_FT, base = BASE_FT) {
  a <- seq(-pi / 4, pi / 4, length.out = 200)
  b <- base / sqrt(2)
  e <- fence * sin(pi / 4)
  ring_distances <- c(100, 150, 200)
  ring_distances <- ring_distances[ring_distances < fence]
  list(
    fence   = data.frame(x = fence * sin(a), y = fence * cos(a)),
    left    = data.frame(x = c(0, -e), y = c(0, e)),
    right   = data.frame(x = c(0, e),  y = c(0, e)),
    diamond = data.frame(x = c(0, b, 0, -b, 0), y = c(0, b, 2 * b, b, 0)),
    rings   = map_dfr(ring_distances, function(d) {
      data.frame(x = d * sin(a), y = d * cos(a), ring = d)
    })
  )
}

# The spray chart itself (a ggplot; wrap in ggplotly() to make it interactive).
# `key = PitchUID` is what lets a click be matched back to its swing.
spray_ggplot <- function(df, by_result = FALSE, show_paths = TRUE) {
  df$ColorGroup <- if (by_result) df$ResultGroup else df$ContactGroup
  pal           <- if (by_result) result_palette else quality_palette
  legend_title  <- if (by_result) "Result" else "Contact Quality"
  g <- field_geometry()

  p <- ggplot() +
    geom_path(data = g$rings, aes(x, y, group = ring), color = "#D6D6D6", linewidth = 0.7) +
    geom_path(data = g$fence,   aes(x, y), color = ccu_black, linewidth = 1) +
    geom_path(data = g$left,    aes(x, y), color = ccu_black, linewidth = 1) +
    geom_path(data = g$right,   aes(x, y), color = ccu_black, linewidth = 1) +
    geom_path(data = g$diamond, aes(x, y), color = ccu_black, linewidth = 0.8)

  if (show_paths) {
    paths <- build_flight_paths(df)
    if (!is.null(paths)) {
      paths$ColorGroup <- if (by_result) paths$ResultGroup else paths$ContactGroup
      p <- p + geom_path(data = paths,
                         aes(Lateral, Forward, group = PitchUID, color = ColorGroup),
                         linewidth = 0.8, alpha = 0.45)
    }
    rays <- df |> filter(!Tracked)
    if (nrow(rays) > 0) {
      p <- p + geom_segment(data = rays,
                            aes(x = 0, y = 0, xend = EndX, yend = EndY, color = ColorGroup),
                            linetype = "dashed", linewidth = 0.7, alpha = 0.5)
    }
  }

  label_r <- FENCE_FT + 18
  xr   <- range(c(df$EndX, g$left$x, g$right$x), na.rm = TRUE)
  ymin <- min(c(-10, df$EndY), na.rm = TRUE)

  p +
    geom_point(data = df,
               aes(x = EndX, y = EndY, color = ColorGroup, shape = Tracked,
                   text = HoverText, key = PitchUID),
               size = 4.5, alpha = 0.9) +
    geom_point(data = data.frame(x = 0, y = 0), aes(x, y),
               shape = 23, size = 5, fill = ccu_white, color = ccu_black) +
    annotate("text", x = -label_r * sin(pi / 6), y = label_r * cos(pi / 6),
             label = "LEFT FIELD", size = 4, fontface = "bold", color = ccu_gray) +
    annotate("text", x = 0, y = label_r,
             label = "CENTER FIELD", size = 4, fontface = "bold", color = ccu_gray) +
    annotate("text", x = label_r * sin(pi / 6), y = label_r * cos(pi / 6),
             label = "RIGHT FIELD", size = 4, fontface = "bold", color = ccu_gray) +
    scale_color_manual(values = pal, name = legend_title) +
    scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 1), guide = "none") +
    coord_fixed(xlim = xr + c(-20, 20), ylim = c(ymin - 10, FENCE_FT + 40)) +
    labs(title = "Batted-Ball Spray Chart", x = NULL, y = NULL) +
    theme_void(base_size = 14) +
    theme(plot.title = element_text(face = "bold", size = 22),
          legend.position = "bottom")
}

plot_ev_la <- function(d, hard_hit) {
  d <- d |> filter(bbe, !is.na(Angle))
  need_rows(d, "No batted balls for this selection.")
  ggplot(d, aes(Angle, ExitSpeed, color = PlayResult)) +
    geom_hline(yintercept = hard_hit, linetype = "dashed", color = "grey50") +
    geom_point(size = 3, alpha = 0.85) +
    labs(x = "Launch angle (deg)", y = "Exit velocity (mph)", color = NULL,
         caption = "Dashed line = hard-hit threshold") +
    theme_sb()
}

# ---- UI ----------------------------------------------------------------------
ui <- page_navbar(
  id = "main_navigation",
  title = div(
    class = "navbar-brand-custom",
    if (HAS_LOGO) tags$img(src = "assets/ccu-logo.png", class = "navbar-logo")
    else span(class = "brand-bubble", "CCU"),
    span("CCU SOFTBALL ANALYTICS")
  ),
  theme = bs_theme(version = 5, bg = ccu_white, fg = ccu_black,
                   primary = ccu_teal, secondary = ccu_bronze,
                   "border-radius" = "0.9rem"),
  fillable = FALSE,
  header = tags$head(
    tags$style(HTML(FALLBACK_CSS)),
    if (HAS_CSS) tags$link(rel = "stylesheet", type = "text/css", href = "assets/styles.css")
  ),
  sidebar = sidebar(
    width = 300,
    uiOutput("session_ui"),
    uiOutput("data_status"),
    numericInput("hard_hit", "Hard-hit threshold (mph)", value = 70, min = 30, max = 100),
    helpText("Drop new CSV exports into the data/ folder - the app refreshes on its own.")
  ),

  # ---- PITCHING --------------------------------------------------------------
  nav_panel(
    "Pitching",
    layout_columns(
      col_widths = c(4, 3, 5),
      uiOutput("pit_player_ui"),
      uiOutput("pit_game_ui"),
      uiOutput("pit_pa_ui")
    ),
    layout_columns(
      col_widths = c(8, 4),
      uiOutput("pit_type_ui"),
      selectInput("pit_side", "Batter side", c("All", "Left", "Right"))
    ),
    card(card_header("Arsenal"), DTOutput("pit_table")),
    navset_card_tab(
      nav_panel(
        "Pitch outcomes",
        checkboxGroupInput("pit_strength", "Filter pitch outcomes / contact strength",
                           choices = names(outcome_palette),
                           selected = names(outcome_palette), inline = TRUE),
        uiOutput("pit_outcome_chips"),
        plotlyOutput("pit_zone", height = 640),
        uiOutput("pit_detail")
      ),
      nav_panel("Strike % by count", helpText("Strike calls include balls put in play and fouls, consistent with Arsenal."), DTOutput("pit_strike_count")),
      nav_panel("Pitch predictability", helpText("Historical percentages by count; all pitch types included. Unknown types excluded. Small samples are uncertain."), DTOutput("pit_predict")),
      nav_panel("Pitch sequencing", helpText("Next pitch probabilities by count and previous pitch within the same at-bat."), DTOutput("pit_sequence")),
      nav_panel("Location", plotOutput("pit_loc", height = 480)),
      nav_panel("Movement", plotOutput("pit_mov", height = 480)),
      nav_panel("Velocity", plotOutput("pit_velo", height = 480))
    )
  ),

  # ---- HITTING ---------------------------------------------------------------
  nav_panel(
    "Hitting",
    layout_columns(
      col_widths = c(3, 3, 4, 2),
      uiOutput("hit_player_ui"),
      uiOutput("hit_game_ui"),
      uiOutput("hit_pa_ui"),
      selectInput("hit_hand", "Pitcher throws", c("All", "Left", "Right"))
    ),
    div(class = "text-muted", textOutput("hit_lb_note")),
    navset_card_tab(
      title = "Leaderboard (follows Player / Game / At-bat)",
      nav_panel("Results", DTOutput("hit_results")),
      nav_panel("Contact & discipline", DTOutput("hit_quality")),
      nav_panel("Success by count", helpText("AVG uses at-bats ending on this count; contact uses swings; hard-hit uses tracked balls in play."), DTOutput("hit_count"))
    ),
    navset_card_tab(
      title = "Selected hitter (or whole team)",
      nav_panel(
        "Spray chart",
        layout_columns(
          col_widths = c(5, 3, 4),
          radioButtons("spray_color_by", "Color by",
                       choices = c("Contact Quality", "Result"), inline = TRUE),
          checkboxInput("spray_include_fouls", "Include foul balls", value = FALSE),
          checkboxInput("spray_show_paths", "Show ball paths", value = TRUE)
        ),
        plotlyOutput("hit_spray", height = 650),
        uiOutput("spray_note"),
        uiOutput("spray_detail")
      ),
      nav_panel("Exit velo vs launch angle", plotOutput("hit_evla", height = 480)),
      nav_panel("Swing decisions", plotOutput("hit_swing", height = 480)),
      nav_panel("Strikes / whiffs / hard hit",
                numericInput("hit_map_ev", "Hard-hit exit velo above (mph)", value = 68,
                             min = 30, max = 100, width = "260px"),
                plotOutput("hit_map", height = 480))
    )
  ),

  # ---- PLAYER DEVELOPMENT ----------------------------------------------------
  nav_panel(
    "Player Development",
    layout_columns(
      col_widths = c(4, 4, 4),
      uiOutput("dev_player_ui"),
      selectInput("dev_pit_metric", "Pitching metric", PIT_METRICS),
      selectInput("dev_hit_metric", "Hitting metric", HIT_METRICS)
    ),
    uiOutput("dev_boxes"),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Pitching trend by session"), plotOutput("dev_pit_plot", height = 360)),
      card(card_header("Hitting trend by session (dashed = team)"), plotOutput("dev_hit_plot", height = 360))
    ),
    card(card_header("Session log - pitching"), DTOutput("dev_pit_tbl")),
    card(card_header("Session log - hitting"), DTOutput("dev_hit_tbl"))
  ),

  # ---- SCOUTING --------------------------------------------------------------
  nav_panel(
    "Scouting",
    uiOutput("sc_team_ui"),
    navset_card_tab(
      nav_panel(
        "Opponent hitters",
        DTOutput("sc_hit_tbl"),
        uiOutput("sc_hit_player_ui"),
        navset_card_tab(
          nav_panel("Swing decisions", plotOutput("sc_hit_swing", height = 480)),
          nav_panel("Spray chart", plotlyOutput("sc_hit_spray", height = 650)),
          nav_panel("By pitch type seen", DTOutput("sc_hit_bytype")),
          nav_panel("Success by count", DTOutput("sc_hit_count"))
        )
      ),
      nav_panel(
        "Opponent pitchers",
        DTOutput("sc_pit_tbl"),
        uiOutput("sc_pit_player_ui"),
        navset_card_tab(
          nav_panel("Location", plotOutput("sc_pit_loc", height = 480)),
          nav_panel("Movement", plotOutput("sc_pit_mov", height = 480)),
          nav_panel("Pitch mix by count", DTOutput("sc_pit_count")),
          nav_panel("Strike % by count", DTOutput("sc_strike_count")),
          nav_panel("Pitch sequencing", DTOutput("sc_sequence"))
        )
      )
    )
  )
)

# ---- SERVER ------------------------------------------------------------------
server <- function(input, output, session) {

  # Data: re-read automatically whenever the data/ folder changes
  raw <- reactivePoll(
    5000, session,
    checkFunc = function() {
      f <- csv_files(DATA_DIR)
      if (!length(f)) return("no-files")
      paste(f, file.size(f), file.mtime(f), collapse = "|")
    },
    valueFunc = function() tryCatch(load_data(DATA_DIR), error = function(e) e)
  )

  all_data <- reactive({
    d <- raw()
    validate(need(!inherits(d, "error"), if (inherits(d, "error")) conditionMessage(d) else ""))
    validate(need(!is.null(d) && nrow(d) > 0,
                  "No data found. Put your CSV exports in the data/ folder."))
    d
  })

  output$data_status <- renderUI({
    d <- raw()
    f <- csv_files(DATA_DIR)
    if (inherits(d, "error")) return(div(class = "alert alert-danger", conditionMessage(d)))
    teams <- sort(unique(na.omit(c(d$PitcherTeam, d$BatterTeam))))
    matched <- sum(d$PitcherTeam == MY_TEAM | d$BatterTeam == MY_TEAM, na.rm = TRUE)
    div(class = if (matched > 0) "alert alert-success" else "alert alert-warning",
        tags$strong(paste(length(f), "CSV files |", nrow(d), "pitches")),
        tags$p(paste("CCU matching pitches:", matched)),
        tags$p(paste("Teams:", paste(teams, collapse = ", "))),
        tags$small(DATA_DIR))
  })

  output$session_ui <- renderUI({
    s <- all_data() |> distinct(Date, Session) |> arrange(Date) |> pull(Session)
    selectizeInput("sessions", "Sessions", choices = s, selected = s, multiple = TRUE)
  })

  dat <- reactive({
    req(input$sessions)
    all_data() |> filter(Session %in% input$sessions)
  })

  hard_hit <- reactive({
    if (is.null(input$hard_hit) || is.na(input$hard_hit)) 60 else input$hard_hit
  })

  # ===========================================================================
  # PITCHING
  # ===========================================================================
  my_pitching <- reactive(dat() |> filter(PitcherTeam == MY_TEAM))

  output$pit_player_ui <- renderUI({
    p <- sort(unique(my_pitching()$Pitcher))
    player_pick("pit_player", "Pitcher", p, isolate(input$pit_player))
  })

  output$pit_type_ui <- renderUI({
    req(input$pit_player)
    d <- my_pitching()
    if (!all_players(input$pit_player)) d <- filter(d, Pitcher %in% input$pit_player)
    t <- sort(unique(d$TaggedPitchType))
    selectizeInput("pit_type", "Pitch types", choices = t, selected = t, multiple = TRUE)
  })

  # Game dropdown (only games the chosen pitcher appeared in)
  output$pit_game_ui <- renderUI({
    req(input$pit_player)
    d <- my_pitching()
    if (!all_players(input$pit_player)) d <- filter(d, Pitcher %in% input$pit_player)
    g <- d |> distinct(Date, Session) |> arrange(Date) |> pull(Session)
    selectInput("pit_game", "Game", c("All games" = "All", g))
  })

  # At-bat dropdown (for selected pitchers)
  output$pit_pa_ui <- renderUI({
    req(input$pit_player, input$pit_game)
    d <- my_pitching()
    if (!all_players(input$pit_player)) d <- filter(d, Pitcher %in% input$pit_player)
    if (input$pit_game != "All") d <- filter(d, Session == input$pit_game)
    pa <- d |>
      arrange(Date, Time) |>
      group_by(PA_ID) |>
      summarise(
        T0      = first(Time),
        Date    = first(Date),
        Inning  = first(Inning),
        Batter  = first(Batter),
        Pitches = n(),
        Result  = case_when(
          last(KorBB) != "Undefined"      ~ last(KorBB),
          last(PitchCall) == "HitByPitch" ~ "HBP",
          last(PlayResult) != "Undefined" ~ last(PlayResult),
          TRUE                            ~ "incomplete"),
        .groups = "drop") |>
      arrange(Date, T0)
    labels <- paste0(format(pa$Date, "%m/%d"), " - Inn ", pa$Inning, " vs ", pa$Batter,
                     " - ", pa$Result, " (", pa$Pitches, " pitches)")
    selectInput("pit_pa", "At-bat", c("All at-bats" = "All", setNames(pa$PA_ID, labels)))
  })

  # The arsenal table and all pitching charts use this: pitcher + game + at-bat
  pit_base <- reactive({
    req(input$pit_player)
    d <- my_pitching()
    if (!all_players(input$pit_player)) d <- filter(d, Pitcher %in% input$pit_player)
    if (input$pit_side != "All")   d <- filter(d, BatterSide == input$pit_side)
    if (!is.null(input$pit_game) && input$pit_game != "All") d <- filter(d, Session == input$pit_game)
    if (!is.null(input$pit_pa) && input$pit_pa != "All") d <- filter(d, PA_ID == input$pit_pa)
    d
  })

  pit_d <- reactive({ req(input$pit_type); pit_base() |> filter(TaggedPitchType %in% input$pit_type) })

  output$pit_table <- renderDT({
    d <- pit_d(); need_rows(d)
    by <- c("Pitcher", "TaggedPitchType")
    show_table(arsenal_display(arsenal(d, by)))
  })
  output$pit_loc  <- renderPlot({ d <- pit_d(); need_rows(d); plot_location(d) })
  output$pit_mov  <- renderPlot({ d <- pit_d(); need_rows(d); plot_movement(d) })
  output$pit_velo <- renderPlot({ d <- pit_d(); need_rows(d); plot_velo(d) })

  # ---- Pitch outcomes: strike zone with clickable pitch bubbles --------------
  pit_zone_df <- reactive({
    d <- pit_d(); need_rows(d)
    df <- pitch_prep(d, hard_hit())
    need_rows(df, "No pitches with a tracked location for this selection.")
    df
  })

  pit_zone_filtered <- reactive({
    df <- pit_zone_df() |> filter(as.character(Outcome) %in% input$pit_strength)
    df
  })

  output$pit_outcome_chips <- renderUI({
    df  <- pit_zone_filtered()
    n   <- table(df$Outcome)
    hh  <- hard_hit()
    sm  <- min(STRONG_MIN, hh)
    tagList(
      div(class = "outcome-chips",
          lapply(names(outcome_palette), function(k) {
            div(class = "outcome-chip",
                span(class = "outcome-dot", style = paste0("background:", outcome_palette[[k]], ";")),
                span(class = "outcome-count", as.integer(n[[k]])),
                span(class = "outcome-name", k))
          })),
      tags$p(class = "text-muted outcome-note",
             sprintf(paste0("Hard hit = exit velo of %s mph or more (sidebar threshold). ",
                            "Strong = %s to %s mph. Weak = below %s mph. ",
                            "Click any bubble for spin, pitch type and velo. ",
                            "Use the checkboxes above to filter outcomes; counts reflect visible categories."),
                     hh, sm, hh, sm))
    )
  })

  output$pit_zone <- renderPlotly({
    df <- pit_zone_filtered()
    need_rows(df, "No pitches match the selected outcomes. Select another category.")
    ggplotly(pitch_zone_ggplot(df), tooltip = "text", source = "pitch_zone") |>
      event_register("plotly_click") |>
      layout(autosize = TRUE,
             legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.12)) |>
      config(responsive = TRUE, displaylogo = FALSE)
  })

  pit_clicked <- reactive({
    ev <- event_data("plotly_click", source = "pitch_zone")
    if (is.null(ev) || nrow(ev) == 0 || !"key" %in% names(ev) || is.na(ev$key[1])) return(NULL)
    hit <- pit_zone_filtered() |> filter(PitchUID == as.character(ev$key[1]))
    if (nrow(hit) == 0) NULL else hit[1, ]
  })

  output$pit_detail <- renderUI({
    b <- pit_clicked()
    if (is.null(b)) {
      return(div(class = "pitch-detail-empty",
                 "Click a pitch bubble on the strike zone to see its spin rate, pitch type and velo."))
    }
    txt <- function(x) ifelse(is.na(x) | x == "", "-", as.character(x))
    row <- function(label, value) tags$tr(tags$th(label), tags$td(value))
    div(class = "pitch-detail",
      div(class = "pitch-detail-head",
          span(class = "outcome-dot",
               style = paste0("background:", outcome_palette[[as.character(b$Outcome)]], ";")),
          span(paste0(txt(b$Pitcher), " - ", b$CallLabel))),
      div(class = "bubble-row",
          stat_bubble(txt(b$TaggedPitchType), "PITCH TYPE"),
          stat_bubble(fmt(b$RelSpeed), "VELO (MPH)"),
          stat_bubble(fmt(b$SpinRate, 0), "SPIN (RPM)")),
      tags$table(class = "table table-sm pitch-detail-table",
        tags$tbody(
          row("Game", txt(b$Session)),
          row("Batter", paste0(txt(b$Batter), " (", txt(b$BatterSide), ")")),
          row("Inning / count", paste0("Inn ", txt(b$Inning), " | ", txt(b$Balls), "-", txt(b$Strikes))),
          row("Location", paste0(ifelse(isTRUE(b$in_zone), "In zone", "Out of zone"),
                                 " (", fmt(b$PlateLocSide, 2), " ft side, ",
                                 fmt(b$PlateLocHeight, 2), " ft high)")),
          row("Break", paste0(fmt(b$InducedVertBreak), " in vert / ", fmt(b$HorzBreak), " in horz")),
          row("Outcome", paste0(b$CallLabel, ifelse(!is.na(b$ExitSpeed) & b$PitchCall == "InPlay",
                                                    paste0(" - ", fmt(b$ExitSpeed), " mph exit velo (",
                                                           b$Outcome, ")"), "")))
        )))
  })

  # ===========================================================================
  # HITTING
  # ===========================================================================
  my_hitting <- reactive(dat() |> filter(BatterTeam == MY_TEAM))

  output$hit_player_ui <- renderUI({
    b <- sort(unique(my_hitting()$Batter))
    player_pick("hit_player", "Batter", b, isolate(input$hit_player))
  })

  hit_d <- reactive({
    d <- my_hitting()
    if (input$hit_hand != "All") d <- filter(d, PitcherThrows == input$hit_hand)
    d
  })

  # Game dropdown (only games the chosen hitter appeared in)
  output$hit_game_ui <- renderUI({
    req(input$hit_player)
    d <- my_hitting()
    if (!all_players(input$hit_player)) d <- filter(d, Batter %in% input$hit_player)
    g <- d |> distinct(Date, Session) |> arrange(Date) |> pull(Session)
    selectInput("hit_game", "Game", c("All games" = "All", g))
  })

  # At-bat dropdown (for selected hitters)
  output$hit_pa_ui <- renderUI({
    req(input$hit_player, input$hit_game)
    d <- my_hitting()
    if (!all_players(input$hit_player)) d <- filter(d, Batter %in% input$hit_player)
    if (input$hit_game != "All") d <- filter(d, Session == input$hit_game)
    pa <- d |>
      arrange(Date, Time) |>
      group_by(PA_ID) |>
      summarise(
        T0      = first(Time),
        Date    = first(Date),
        Inning  = first(Inning),
        Pitcher = first(Pitcher),
        Pitches = n(),
        Result  = case_when(
          last(KorBB) != "Undefined"      ~ last(KorBB),
          last(PitchCall) == "HitByPitch" ~ "HBP",
          last(PlayResult) != "Undefined" ~ last(PlayResult),
          TRUE                            ~ "incomplete"),
        .groups = "drop") |>
      arrange(Date, T0)
    labels <- paste0(format(pa$Date, "%m/%d"), " - Inn ", pa$Inning, " vs ", pa$Pitcher,
                     " - ", pa$Result, " (", pa$Pitches, " pitches)")
    selectInput("hit_pa", "At-bat", c("All at-bats" = "All", setNames(pa$PA_ID, labels)))
  })

  # Game + at-bat filter shared by the leaderboard tables AND the charts.
  # Player selection also applies to the leaderboard.
  hit_gp <- reactive({
    d <- hit_d()
    if (!all_players(input$hit_player)) d <- filter(d, Batter %in% input$hit_player)
    if (!is.null(input$hit_game) && input$hit_game != "All") d <- filter(d, Session == input$hit_game)
    if (!is.null(input$hit_pa) && input$hit_pa != "All") d <- filter(d, PA_ID == input$hit_pa)
    d
  })

  # The charts also narrow to the chosen hitter
  hit_sel <- reactive({
    req(input$hit_player)
    d <- hit_gp()
    if (!all_players(input$hit_player)) d <- filter(d, Batter %in% input$hit_player)
    d
  })

  hit_tbl <- reactive({
    d <- hit_gp(); need_rows(d)
    hit_summary(d, "Batter", hard_hit())
  })

  output$hit_lb_note <- renderText({
    d <- hit_gp()
    sprintf("Leaderboard is using %d pitches, %d plate appearances, %d hitter(s).",
            nrow(d), sum(d$pa_end), n_distinct(d$Batter))
  })

  output$hit_results <- renderDT(show_table(hit_results_display(hit_tbl())))
  output$hit_quality <- renderDT(show_table(hit_quality_display(hit_tbl())))

  # ---- Spray chart (interactive; click a dot for the swing details) ----------
  spray_df <- reactive({
    d <- hit_sel(); need_rows(d)
    df <- spray_prep(d, isTRUE(input$spray_include_fouls), hard_hit())
    need_rows(df, "No tracked batted balls for this selection.")
    df
  })

  output$hit_spray <- renderPlotly({
    df <- spray_df()
    p  <- spray_ggplot(df, identical(input$spray_color_by, "Result"),
                       isTRUE(input$spray_show_paths))
    ggplotly(p, tooltip = "text", source = "spray") |>
      event_register("plotly_click") |>
      layout(autosize = TRUE) |>
      config(responsive = TRUE)
  })

  output$spray_note <- renderUI({
    df <- spray_df()
    tags$p(
      class = "text-muted", style = "margin-top: 10px;",
      sprintf(paste0("%d balls shown. %d have a fully tracked flight path; %d are shown as ",
                     "direction-only dashed lines with hollow markers. %d have low landing ",
                     "confidence. Click a dot for full details on that swing."),
              nrow(df), sum(df$Tracked), sum(!df$Tracked),
              sum(df$HitLandingConfidence == "Low", na.rm = TRUE))
    )
  })

  # The ball that was clicked (matched by PitchUID; nearest dot as a fallback)
  clicked_ball <- reactive({
    ev <- event_data("plotly_click", source = "spray")
    if (is.null(ev) || nrow(ev) == 0) return(NULL)
    d <- spray_df()
    if ("key" %in% names(ev) && !is.na(ev$key[1])) {
      hit <- d[d$PitchUID == as.character(ev$key[1]), ]
    } else {
      hit <- d[which.min((d$EndX - ev$x[1])^2 + (d$EndY - ev$y[1])^2), ]
    }
    if (nrow(hit) == 0) NULL else hit[1, ]
  })

  output$spray_detail <- renderUI({
    b <- clicked_ball()
    if (is.null(b)) {
      return(div(class = "text-muted",
                 "Click a dot on the spray chart to see details about that swing."))
    }
    txt <- function(x) ifelse(is.na(x) | x == "", "-", as.character(x))
    row <- function(label, value) {
      tags$tr(tags$th(label, style = "width: 45%; font-weight: 600;"), tags$td(value))
    }
    card(
      card_header(paste0(b$Batter, " - ", b$ResultLabel)),
      layout_columns(
        col_widths = c(7, 5),
        tags$table(
          class = "table table-sm",
          tags$tbody(
            row("Game", txt(b$Session)),
            row("Inning / count", paste0("Inn ", txt(b$Inning), " | ", txt(b$Balls), "-", txt(b$Strikes))),
            row("Pitcher", paste0(txt(b$Pitcher), " (", txt(b$PitcherThrows), "-handed)")),
            row("Pitch", paste0(txt(b$TaggedPitchType), " | ", fmt(b$RelSpeed), " mph | ",
                                fmt(b$SpinRate, 0), " rpm")),
            row("Pitch location", paste0(ifelse(isTRUE(b$in_zone), "In zone", "Out of zone"),
                                         " (", fmt(b$PlateLocSide, 2), " ft side, ",
                                         fmt(b$PlateLocHeight, 2), " ft high)")),
            row("Outcome", paste0(txt(b$ResultLabel), " (", txt(b$PitchCall), ")")),
            row("Exit velo", paste0(fmt(b$ExitSpeed), " mph  -  ", txt(b$ContactGroup), " contact")),
            row("Launch angle", paste0(fmt(b$Angle), "\u00b0")),
            row("Distance / hang time", ifelse(b$Tracked,
                                               paste0(fmt(b$Distance, 0), " ft / ", fmt(b$HangTime, 2), " s"),
                                               "not tracked far enough")),
            row("Direction / bearing", paste0(fmt(b$Direction), "\u00b0 / ", fmt(b$Bearing), "\u00b0")),
            row("Landing confidence", txt(b$HitLandingConfidence))
          )
        ),
        plotOutput("spray_pitch_loc", height = 300)
      )
    )
  })

  output$spray_pitch_loc <- renderPlot({
    b <- clicked_ball(); req(b)
    validate(need(!is.na(b$PlateLocSide), "No pitch location tracked."))
    ggplot(b, aes(plate_x(PlateLocSide), PlateLocHeight)) +
      geom_point(size = 6, color = ccu_teal) +
      zone_layers() +
      labs(title = "Pitch location", x = NULL, y = NULL) +
      theme_sb()
  })

  output$hit_evla  <- renderPlot({ d <- hit_sel(); need_rows(d); plot_ev_la(d, hard_hit()) })
  output$hit_swing <- renderPlot({ d <- hit_sel(); need_rows(d); plot_swing_map(d) })
  output$hit_map <- renderPlot({
    d <- hit_sel(); need_rows(d)
    ev <- if (is.null(input$hit_map_ev) || is.na(input$hit_map_ev)) 68 else input$hit_map_ev
    plot_hit_map(d, ev)
  })

  # ===========================================================================
  # PLAYER DEVELOPMENT
  # ===========================================================================
  output$dev_player_ui <- renderUI({
    d <- dat()
    p <- sort(unique(c(d$Pitcher[d$PitcherTeam == MY_TEAM], d$Batter[d$BatterTeam == MY_TEAM])))
    player_pick("dev_player", "Player", p, isolate(input$dev_player))
  })

  dev_pit <- reactive({
    req(input$dev_player)
    my_pitching() |> filter(Pitcher %in% input$dev_player | all_players(input$dev_player))
  })
  dev_hit <- reactive({
    req(input$dev_player)
    my_hitting() |> filter(Batter %in% input$dev_player | all_players(input$dev_player))
  })

  output$dev_boxes <- renderUI({
    p <- dev_pit(); h <- dev_hit()
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box("Top pitch speed (mph)", fmt(smax(p$RelSpeed)), theme = "primary"),
      value_box("Pitches thrown", nrow(p), theme = "primary"),
      value_box("Top exit velo (mph)", fmt(smax(h$ExitSpeed[h$bbe])), theme = "primary"),
      value_box("Longest tracked batted ball (ft)", fmt(smax(h$Distance[h$bbe]), 0), theme = "primary")
    )
  })

  output$dev_pit_plot <- renderPlot({
    d <- dev_pit(); need_rows(d, "This player has no pitching data in the selected sessions.")
    s <- arsenal(d, c("Pitcher", "Date", "TaggedPitchType"))
    m <- input$dev_pit_metric
    ggplot(s, aes(Date, .data[[m]], color = TaggedPitchType, group = interaction(Pitcher, TaggedPitchType))) +
      geom_line(linewidth = 1) +
      facet_wrap(~Pitcher) +
      geom_point(aes(size = Pitches)) +
      scale_x_date(breaks = unique(s$Date), date_labels = "%b %d") +
      scale_size_continuous(range = c(2, 7)) +
      labs(x = NULL, y = names(PIT_METRICS)[PIT_METRICS == m], color = NULL,
           size = "Pitches") +
      theme_sb()
  })

  output$dev_hit_plot <- renderPlot({
    d <- dev_hit(); need_rows(d, "This player has no hitting data in the selected sessions.")
    m <- input$dev_hit_metric
    s <- hit_summary(d, c("Batter", "Date"), hard_hit())
    tm <- hit_summary(my_hitting(), "Date", hard_hit())
    ggplot(s, aes(Date, .data[[m]])) +
      geom_line(data = tm, color = "grey55", linetype = "dashed", linewidth = 1) +
      geom_point(data = tm, color = "grey55", size = 2) +
      geom_line(aes(color = Batter, group = Batter), linewidth = 1.2) +
      geom_point(aes(size = Pitches, color = Batter)) +
      scale_x_date(breaks = unique(s$Date), date_labels = "%b %d") +
      scale_size_continuous(range = c(2, 7)) +
      labs(x = NULL, y = names(HIT_METRICS)[HIT_METRICS == m], size = "Pitches seen") +
      theme_sb()
  })

  output$dev_pit_tbl <- renderDT({
    d <- dev_pit(); need_rows(d, "This player has no pitching data in the selected sessions.")
    show_table(arsenal_display(arsenal(d, c("Pitcher", "Date", "TaggedPitchType"))))
  })
  output$dev_hit_tbl <- renderDT({
    d <- dev_hit(); need_rows(d, "This player has no hitting data in the selected sessions.")
    h <- hit_summary(d, c("Batter", "Date"), hard_hit())
    show_table(left_join(hit_results_display(h, c("Batter", "Date")),
                         hit_quality_display(h, c("Batter", "Date")) |> select(-any_of("Bats")),
                         by = c("Batter", "Date")))
  })

  # ===========================================================================
  # SCOUTING
  # ===========================================================================
  output$sc_team_ui <- renderUI({
    d <- dat()
    teams <- sort(setdiff(unique(c(d$PitcherTeam, d$BatterTeam)), MY_TEAM))
    if (length(teams) == 0) {
      return(div(class = "alert alert-info",
                 "No opponent data in the selected sessions (intrasquads only so far)."))
    }
    selectInput("sc_team", "Opponent", teams)
  })

  sc_hit  <- reactive({ req(input$sc_team); dat() |> filter(BatterTeam  == input$sc_team) })
  sc_pit  <- reactive({ req(input$sc_team); dat() |> filter(PitcherTeam == input$sc_team) })

  # ---- opponent hitters ----
  output$sc_hit_tbl <- renderDT({
    d <- sc_hit_sel(); need_rows(d, "No opponent hitters in the selected sessions.")
    h <- hit_summary(d, "Batter", hard_hit())
    show_table(left_join(hit_results_display(h),
                         hit_quality_display(h) |> select(-any_of("Bats")),
                         by = "Batter"))
  })

  output$sc_hit_player_ui <- renderUI({
    b <- sort(unique(sc_hit()$Batter))
    player_pick("sc_hit_player", "Batter", b, isolate(input$sc_hit_player))
  })

  sc_hit_sel <- reactive({
    req(input$sc_hit_player)
    d <- sc_hit()
    if (!all_players(input$sc_hit_player)) d <- filter(d, Batter %in% input$sc_hit_player)
    d
  })

  output$sc_hit_swing <- renderPlot({ d <- sc_hit_sel(); need_rows(d); plot_swing_map(d) })
  output$sc_hit_spray <- renderPlotly({
    d <- sc_hit_sel(); need_rows(d)
    df <- spray_prep(d, FALSE, hard_hit())
    need_rows(df, "No tracked batted balls for this selection.")
    ggplotly(spray_ggplot(df, FALSE, TRUE), tooltip = "text", source = "scout_spray") |>
      layout(autosize = TRUE) |>
      config(responsive = TRUE)
  })
  output$sc_hit_bytype <- renderDT({
    d <- sc_hit_sel(); need_rows(d)
    h <- hit_summary(d, "TaggedPitchType", hard_hit())
    show_table(h |>
      select(Pitch = TaggedPitchType, Pitches, BBE, `Avg EV` = EV, `Hard Hit%` = HardHit,
             `Swing%` = Swing, `Whiff%` = Whiff, `Chase%` = Chase, `Z-Contact%` = ZContact))
  })

  # ---- opponent pitchers ----
  output$sc_pit_tbl <- renderDT({
    d <- sc_pit_sel(); need_rows(d, "No opponent pitchers in the selected sessions.")
    show_table(arsenal_display(arsenal(d, c("Pitcher", "TaggedPitchType"))))
  })

  output$sc_pit_player_ui <- renderUI({
    p <- sort(unique(sc_pit()$Pitcher))
    player_pick("sc_pit_player", "Pitcher", p, isolate(input$sc_pit_player))
  })

  sc_pit_sel <- reactive({
    req(input$sc_pit_player)
    d <- sc_pit()
    if (!all_players(input$sc_pit_player)) d <- filter(d, Pitcher %in% input$sc_pit_player)
    d
  })

  output$sc_pit_loc <- renderPlot({ d <- sc_pit_sel(); need_rows(d); plot_location(d) })
  output$sc_pit_mov <- renderPlot({ d <- sc_pit_sel(); need_rows(d); plot_movement(d) })
  output$sc_pit_count <- renderDT({ d <- sc_pit_sel(); need_rows(d); show_table(pitch_probability(d)) })
  output$pit_strike_count <- renderDT({ d <- pit_d(); need_rows(d); show_table(strike_by_count(d)) })
  output$pit_predict <- renderDT({ d <- pit_base(); need_rows(d); show_table(pitch_probability(d)) })
  output$pit_sequence <- renderDT({ d <- pit_base(); need_rows(d); show_table(pitch_probability(d, TRUE)) })
  output$hit_count <- renderDT({ d <- hit_sel(); need_rows(d); show_table(hitting_by_count(d, hard_hit())) })
  output$sc_hit_count <- renderDT({ d <- sc_hit_sel(); need_rows(d); show_table(hitting_by_count(d, hard_hit())) })
  output$sc_strike_count <- renderDT({ d <- sc_pit_sel(); need_rows(d); show_table(strike_by_count(d)) })
  output$sc_sequence <- renderDT({ d <- sc_pit_sel(); need_rows(d); show_table(pitch_probability(d, TRUE)) })

}

shinyApp(ui, server)
