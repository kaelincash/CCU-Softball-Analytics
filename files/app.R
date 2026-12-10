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
DATA_DIR <- "data"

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

# ---- LOGO + CSS (optional files in www/) -------------------------------------
if (dir.exists("www")) addResourcePath("assets", "www")
HAS_LOGO <- file.exists("www/ccu-logo.png")
HAS_CSS  <- file.exists("www/styles.css")

# Used only when www/styles.css is not there
FALLBACK_CSS <- "
.navbar { background-color: #006F71 !important; }
.navbar .navbar-brand, .navbar .nav-link { color: #FFFFFF !important; }
.navbar .nav-link.active, .navbar .nav-link:hover { border-bottom: 3px solid #A27752; }
.navbar-brand-custom { display: flex; align-items: center; gap: 10px; font-weight: 700; letter-spacing: 0.5px; }
.navbar-logo { height: 34px; }
.card-header { background-color: #F4F4F4; border-bottom: 3px solid #A27752; font-weight: 600; }
.nav-tabs .nav-link.active { color: #006F71; font-weight: 600; }
.brand-bubble { display: inline-flex; align-items: center; justify-content: center; width: 34px; height: 34px;
  border-radius: 50%; background: #A27752; color: #fff; font-size: 0.8rem; font-weight: 800; }
"

# Pitch type table look + print layout (always applied, even with a custom styles.css)
PRINT_CSS <- "
.pt-avg { font-weight: 700; font-size: 1.05em; }
.pt-rng { color: #6b6b6b; font-size: 0.82em; }
table.pt-table thead th { text-align: center; vertical-align: middle; font-size: 0.85em; }
table.pt-table thead th.pt-grp { background: #006F71; color: #fff; border-bottom: 1px solid #fff; }
table.pt-table tbody td { padding: 6px 8px; border-bottom: 1px solid #ddd; }
.pt-printtitle { display: none; font-size: 16pt; font-weight: 700; color: #006F71; margin-bottom: 6px; }
@media print {
  @page { size: landscape; margin: 0.4in; }
  .navbar, .bslib-sidebar-layout > .sidebar, .bslib-sidebar-layout > .collapse-toggle,
  .nav-tabs, .no-print, .card-header, .shiny-input-container { display: none !important; }
  .bslib-sidebar-layout { display: block !important; }
  .bslib-sidebar-layout > .main { padding: 0 !important; }
  .card, .card-body { border: none !important; overflow: visible !important; height: auto !important; }
  .pt-printtitle { display: block; }
  .dataTables_scroll, .dataTables_scrollBody { overflow: visible !important; height: auto !important; max-height: none !important; }
  table.pt-table { font-size: 9pt; width: 100% !important; }
  table.pt-table tr { page-break-inside: avoid; }
  table.pt-table thead th.pt-grp { -webkit-print-color-adjust: exact; print-color-adjust: exact; }
  body { -webkit-print-color-adjust: exact; print-color-adjust: exact; }
}
"

# ---- COLUMN GROUPS -----------------------------------------------------------
NUM_COLS <- c("RelSpeed", "SpinRate", "SpinAxis", "InducedVertBreak", "HorzBreak", "Extension",
              "RelHeight", "RelSide", "VertRelAngle", "HorzRelAngle", "VertApprAngle", "HorzApprAngle",
              "SpeedDrop", "PlateLocSide", "PlateLocHeight",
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

# ---- COUNT FILTER + STRIKE-BY-COUNT TABLE ------------------------------------
COUNT_LEVELS <- paste0(rep(0:3, each = 3), "-", rep(0:2, times = 4))   # 0-0 ... 3-2
COUNT_GROUPS <- list(
  "First pitch"   = "0-0",
  "Pitcher ahead" = c("0-1", "0-2", "1-2"),
  "Hitter ahead"  = c("1-0", "2-0", "2-1", "3-0", "3-1"),
  "Two strikes"   = c("0-2", "1-2", "2-2", "3-2")
)

count_choices <- function() {
  grp <- setNames(
    paste0("grp:", names(COUNT_GROUPS)),
    paste0(names(COUNT_GROUPS), " (", vapply(COUNT_GROUPS, paste, character(1), collapse = ", "), ")"))
  list(
    "All counts"                  = "All",
    "Count groups"                = grp,
    "Exact count (balls-strikes)" = setNames(paste0("cnt:", COUNT_LEVELS), COUNT_LEVELS))
}

# cs can hold several choices (count groups and/or exact counts); none = all counts
apply_count_filter <- function(d, cs) {
  if (is.null(cs) || length(cs) == 0 || "All" %in% cs) return(d)
  keep <- unlist(lapply(cs, function(x)
    if (startsWith(x, "grp:")) COUNT_GROUPS[[sub("^grp:", "", x)]] else sub("^cnt:", "", x)))
  filter(d, CountLabel %in% keep)
}

# ---- MULTI-SELECT DROPDOWNS: leave empty to mean "all" ------------------------
multi_select <- function(id, label, choices, all_label = "All", selected = NULL) {
  selectizeInput(id, label, choices = choices, selected = selected, multiple = TRUE,
                 options = list(placeholder = all_label, plugins = list("remove_button")))
}
no_pick  <- function(x) is.null(x) || length(x) == 0
one_pick <- function(x) length(x) == 1
pitcher_by <- function(sel) if (one_pick(sel)) "TaggedPitchType" else c("Pitcher", "TaggedPitchType")

# Strike % (and number of pitches) for each pitcher / pitch type in each count.
# Strike = called strike + swing and miss + foul + ball in play (same as the Arsenal table).
strike_by_count <- function(d) {
  d <- d |> filter(!is.na(CountLabel), !is.na(TaggedPitchType))
  per_count <- d |>
    group_by(Pitcher, Pitch = TaggedPitchType, Count = CountLabel) |>
    summarise(n = n(), k = sum(PitchCall %in% STRIKE_CALLS), .groups = "drop")
  overall <- d |>
    group_by(Pitcher, Pitch = TaggedPitchType) |>
    summarise(Count = "All", n = n(), k = sum(PitchCall %in% STRIKE_CALLS), .groups = "drop")
  w <- bind_rows(per_count, overall) |>
    mutate(cell = paste0(round(k / n * 100), "% (", n, ")")) |>
    select(Pitcher, Pitch, Count, cell) |>
    pivot_wider(names_from = Count, values_from = cell, values_fill = "-")
  for (cc in setdiff(COUNT_LEVELS, names(w))) w[[cc]] <- "-"
  w |>
    select(Pitcher, Pitch, `All counts` = All, all_of(COUNT_LEVELS)) |>
    arrange(Pitcher, Pitch)
}

# ---- PITCH CALLING (predictability) -------------------------------------------
IGNORE_PITCH_TYPES <- c("Undefined", "Other")

# 0 = every pitch type equally likely, 100 = always the same pitch.
# Based on entropy, scaled to the number of pitch types (k) that pitcher throws.
pred_score <- function(counts, k) {
  counts <- counts[counts > 0]
  if (k < 2 || sum(counts) == 0) return(NA_real_)
  p <- counts / sum(counts)
  max(0, min(100, 100 * (1 - (-sum(p * log2(p))) / log2(k))))
}

# Pitch mix (% of pitches) for each pitcher in each situation, with the most-used
# pitch and a predictability score. `by` picks the situation:
#   group / count / prev_type / prev_result / side
# Every pitcher also gets an "All pitches" baseline row to compare against.
calling_table <- function(d, by = "group", min_n = 10) {
  d <- d |>
    arrange(Date, Time) |>
    group_by(PA_ID) |>
    mutate(PrevType = lag(TaggedPitchType), PrevCall = lag(PitchCall)) |>
    ungroup() |>
    mutate(
      PrevType = if_else(PrevType %in% IGNORE_PITCH_TYPES, NA_character_, PrevType),
      PrevResult = case_when(
        PrevCall %in% c("BallCalled", "BallinDirt")     ~ "ball",
        PrevCall == "StrikeCalled"                      ~ "called strike",
        PrevCall == "StrikeSwinging"                    ~ "swing and miss",
        str_detect(coalesce(PrevCall, ""), "^FoulBall") ~ "foul",
        TRUE                                            ~ NA_character_)) |>
    filter(!is.na(TaggedPitchType), !TaggedPitchType %in% IGNORE_PITCH_TYPES)

  if (by == "group") {
    lv <- paste0(names(COUNT_GROUPS), " (",
                 vapply(COUNT_GROUPS, paste, character(1), collapse = ", "), ")")
    rows <- map_dfr(seq_along(COUNT_GROUPS), function(i) {
      d |> filter(CountLabel %in% COUNT_GROUPS[[i]]) |> mutate(Situation = lv[i])
    })
  } else if (by == "count") {
    lv   <- COUNT_LEVELS
    rows <- d |> filter(!is.na(CountLabel)) |> mutate(Situation = CountLabel)
  } else if (by == "prev_type") {
    lv   <- paste("After", sort(unique(na.omit(d$PrevType))))
    rows <- d |> filter(!is.na(PrevType)) |> mutate(Situation = paste("After", PrevType))
  } else if (by == "prev_result") {
    lv   <- paste("After", c("ball", "called strike", "swing and miss", "foul"))
    rows <- d |> filter(!is.na(PrevResult)) |> mutate(Situation = paste("After", PrevResult))
  } else {
    lv   <- c("vs left-handed hitters", "vs right-handed hitters")
    rows <- d |>
      filter(BatterSide %in% c("Left", "Right")) |>
      mutate(Situation = if_else(BatterSide == "Left", lv[1], lv[2]))
  }

  rows <- bind_rows(mutate(d, Situation = "All pitches"), rows) |>
    mutate(Situation = factor(Situation, levels = c("All pitches", lv)))

  type_order <- rows |>
    filter(Situation == "All pitches") |>
    count(TaggedPitchType, sort = TRUE) |>
    pull(TaggedPitchType)
  k_tbl <- d |> group_by(Pitcher) |> summarise(k = n_distinct(TaggedPitchType), .groups = "drop")

  wide <- rows |>
    count(Pitcher, Situation, TaggedPitchType) |>
    group_by(Pitcher, Situation) |>
    mutate(Pitches = sum(n), pct = n / Pitches * 100) |>
    ungroup() |>
    select(-n) |>
    pivot_wider(names_from = TaggedPitchType, values_from = pct, values_fill = 0)

  types <- intersect(type_order, names(wide))
  m <- as.matrix(wide[types])
  wide <- wide |>
    mutate(
      `Top pitch`    = types[max.col(m, ties.method = "first")],
      `Top %`        = apply(m, 1, max),
      Predictability = vapply(seq_len(n()), function(i) {
        pred_score(m[i, ] * Pitches[i] / 100, k_tbl$k[match(Pitcher[i], k_tbl$Pitcher)])
      }, numeric(1)))

  hidden <- sum(wide$Pitches < min_n)
  out <- wide |>
    filter(Pitches >= min_n) |>
    arrange(Pitcher, Situation) |>
    mutate(Situation = as.character(Situation),
           across(all_of(types), ~ round(.x)),
           `Top %` = round(`Top %`),
           Predictability = round(Predictability)) |>
    rename_with(~ paste0(.x, " %"), all_of(types)) |>
    select(Pitcher, Situation, Pitches, all_of(paste0(types, " %")),
           `Top pitch`, `Top %`, Predictability)

  list(data = out, type_cols = paste0(types, " %"), hidden = hidden)
}

# ---- PITCH TYPE PROFILE (metric ranges for each tagged pitch) -----------------
# Spin axis / tilt is a circle, so its average and range wrap around the clock.
circ_mean <- function(deg) {
  r <- deg * pi / 180
  (atan2(mean(sin(r)), mean(cos(r))) * 180 / pi) %% 360
}

# TrackMan Tilt is clock text such as "7:15". Turn it into degrees (12:00 = 0, 3:00 = 90)
tilt_to_deg <- function(x) {
  p <- stringr::str_match(as.character(x), "^\\s*(\\d{1,2}):(\\d{2})")
  mins <- (as.numeric(p[, 2]) %% 12) * 60 + as.numeric(p[, 3])
  mins / 720 * 360
}
deg_to_clock <- function(deg) {
  m <- round((deg %% 360) / 360 * 720) %% 720
  h <- m %/% 60
  h <- ifelse(h == 0, 12, h)
  sprintf("%d:%02d", h, m %% 60)
}

# Two-line cell: average on top (bold), "low - high" underneath
metric_cell <- function(x, digits = 1, circular = FALSE, range_mode = "full", clock = FALSE) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return("-")
  probs <- if (identical(range_mode, "middle80")) c(0.1, 0.9) else c(0, 1)
  if (circular) {
    mu  <- circ_mean(x)
    dev <- ((x - mu + 180) %% 360) - 180      # distance from the average, -180 to 180
    q   <- quantile(dev, probs, names = FALSE)
    avg <- mu
    lo  <- (mu + q[1]) %% 360
    hi  <- (mu + q[2]) %% 360
  } else {
    avg <- mean(x)
    q   <- quantile(x, probs, names = FALSE)
    lo  <- q[1]
    hi  <- q[2]
  }
  f <- if (clock) deg_to_clock else function(v) formatC(v, format = "f", digits = digits, big.mark = ",")
  paste0("<span class='pt-avg'>", f(avg), "</span><br><span class='pt-rng'>",
         f(lo), " &ndash; ", f(hi), "</span>")
}

pitch_type_profile <- function(d, by = "TaggedPitchType", range_mode = "full") {
  out <- d |>
    filter(!is.na(TaggedPitchType), TaggedPitchType != "Undefined") |>
    group_by(across(all_of(by))) |>
    summarise(
      Pitches        = n(),
      Speed          = metric_cell(RelSpeed, 1, FALSE, range_mode),
      Spin           = metric_cell(SpinRate, 0, FALSE, range_mode),
      Tilt           = metric_cell(tilt_to_deg(Tilt), 0, TRUE, range_mode, clock = TRUE),
      IVB            = metric_cell(InducedVertBreak, 1, FALSE, range_mode),
      HB             = metric_cell(HorzBreak, 1, FALSE, range_mode),
      RelSide        = metric_cell(RelSide, 2, FALSE, range_mode),
      RelHeight      = metric_cell(RelHeight, 2, FALSE, range_mode),
      VRelAngle      = metric_cell(VertRelAngle, 1, FALSE, range_mode),
      HRelAngle      = metric_cell(HorzRelAngle, 1, FALSE, range_mode),
      VApprAngle     = metric_cell(VertApprAngle, 1, FALSE, range_mode),
      HApprAngle     = metric_cell(HorzApprAngle, 1, FALSE, range_mode),
      SpeedDrop      = metric_cell(SpeedDrop, 1, FALSE, range_mode),
      .groups = "drop")
  out <- if ("Pitcher" %in% names(out)) arrange(out, Pitcher, desc(Pitches)) else arrange(out, desc(Pitches))
  rename(out, Pitch = TaggedPitchType)
}

# Print-friendly table: grouped headers, two-line cells, every row on one page
ptype_table <- function(tbl) {
  has_p <- "Pitcher" %in% names(tbl)
  th2 <- function(...) htmltools::tags$th(...)
  head1 <- htmltools::tags$tr(
    if (has_p) th2(rowspan = 2, "Pitcher"),
    th2(rowspan = 2, "Pitch"), th2(rowspan = 2, "Pitches"),
    th2(colspan = 5, class = "pt-grp", "Speed, spin and movement"),
    th2(colspan = 4, class = "pt-grp", "Release point and angle"),
    th2(colspan = 3, class = "pt-grp", "Approach to plate"))
  head2 <- htmltools::tags$tr(lapply(
    c("Speed (mph)", "Spin (rpm)", "Tilt (clock)", "Induced vert. break (in)", "Horiz. break (in)",
      "Side (ft)", "Height (ft)", "Vert. angle (deg)", "Horiz. angle (deg)",
      "Vert. angle (deg)", "Horiz. angle (deg)", "Speed drop (mph)"), htmltools::tags$th))
  container <- htmltools::tags$table(class = "display pt-table",
                                     htmltools::tags$thead(head1, head2))
  datatable(tbl, container = container, rownames = FALSE, escape = FALSE, class = "stripe pt-dt",
            options = list(paging = FALSE, searching = FALSE, info = FALSE, ordering = FALSE,
                           scrollX = TRUE, dom = "t",
                           columnDefs = list(list(className = "dt-center",
                                                  targets = (if (has_p) 2 else 1):(ncol(tbl) - 1)))))
}

# UI block, reused by the Pitching tab ("pt") and the Scouting tab ("st")
ptype_ui <- function(prefix, follows) {
  tagList(
    div(class = "pt-printtitle", "Pitch type profile"),
    div(class = "no-print",
      helpText(paste0(
        "Each row is a tagged pitch type. Every cell shows the average in bold with the range underneath, ",
        "so you can check which pitch type a combination of numbers fits. Tilt is the spin direction as a clock ",
        "face and wraps around 12:00, so 11:30 - 12:30 is a narrow range. Release side is negative toward the ",
        "first-base side of the rubber and positive toward third (catcher's view). Approach angles are negative ",
        "when the pitch is dropping. The same pitch name can look different for different pitchers, so compare ",
        "within one pitcher. Where two pitch types have overlapping ranges, the metrics alone cannot tell them apart. ",
        follows)),
      radioButtons(paste0(prefix, "_range"), "Range",
                   choices = c("Full range (min - max)" = "full",
                               "Middle 80% (ignores outliers)" = "middle80"),
                   inline = TRUE),
      tags$button(type = "button", class = "btn btn-sm btn-outline-secondary mb-2",
                  onclick = "window.print()", "Print this table")),
    DTOutput(paste0(prefix, "_tbl"))
  )
}

# ---- DATA LOADING ------------------------------------------------------------
load_data <- function(dir = DATA_DIR) {
  files <- list.files(dir, pattern = "\\.csv$", full.names = TRUE, ignore.case = TRUE)
  files <- files[file.size(files) > 0]
  if (length(files) == 0) return(NULL)

  # Read everything as text first so files with different guessed types
  # (e.g. an all-NA column) can still be stacked, then convert.
  raw <- map_dfr(files, function(f) {
    read_csv(f, col_types = cols(.default = col_character()), progress = FALSE)
  })
  if (nrow(raw) == 0 || !"PitchUID" %in% names(raw)) return(NULL)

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
      CountLabel = if_else(is.na(Balls) | is.na(Strikes), NA_character_,
                           paste0(Balls, "-", Strikes)),
      count_state = case_when(
        Balls == 0 & Strikes == 0 ~ "First pitch",
        Strikes == 2              ~ "Two strikes",
        Balls > Strikes           ~ "Hitter ahead",
        Strikes > Balls           ~ "Pitcher ahead",
        TRUE                      ~ "Even")
    )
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

# Teal / bronze family used to color pitch types on the pitching charts
PITCH_COLS <- c(ccu_teal, ccu_bronze, ccu_black, "#33A1A3", "#D6B99F",
                "#6B4A2F", "#7A7A7A", "#00A3A6")
pitch_scale_color <- function() scale_color_manual(values = rep(PITCH_COLS, length.out = 24))
pitch_scale_fill  <- function() scale_fill_manual(values = rep(PITCH_COLS, length.out = 24))

# box = FALSE leaves the strike-zone rectangle out (the interactive chart draws it
# as a plotly shape instead, because a ggplot rectangle turns into a polygon that
# blocks hover and clicks on the dots inside it).
zone_layers <- function(box = TRUE) {
  c(
    if (box) list(annotate("rect", xmin = ZONE_L, xmax = ZONE_R, ymin = ZONE_B, ymax = ZONE_T,
                           fill = ccu_teal, alpha = 0.06, color = ccu_teal, linewidth = 1.1)),
    list(coord_equal(xlim = c(-2.2, 2.2), ylim = c(0, 5.2)))
  )
}

pitch_hover <- function(d) {
  paste0("<b>", d$TaggedPitchType, "</b>",
         "<br>Speed: ", fmt(d$RelSpeed), " mph",
         "<br>Spin: ", fmt(d$SpinRate, 0), " rpm",
         "<br>Horizontal break: ", fmt(d$HorzBreak), " in",
         "<br>Induced vertical break: ", fmt(d$InducedVertBreak), " in")
}

# Shared click-details card (pitch type, speed, spin, horizontal + induced vertical break)
pitch_detail_card <- function(b) {
  row <- function(label, value) {
    tags$tr(tags$th(label, style = "width: 45%; font-weight: 600;"), tags$td(value))
  }
  card(
    card_header(paste0(b$TaggedPitchType, " - ", b$Pitcher, " vs ", b$Batter)),
    tags$table(
      class = "table table-sm",
      tags$tbody(
        row("Pitch type", as.character(b$TaggedPitchType)),
        row("Pitch speed", paste0(fmt(b$RelSpeed), " mph")),
        row("Spin rate", paste0(fmt(b$SpinRate, 0), " rpm")),
        row("Horizontal break", paste0(fmt(b$HorzBreak), " in")),
        row("Induced vertical break", paste0(fmt(b$InducedVertBreak), " in")),
        row("Game / count", paste0(b$Session, " | ", b$Balls, "-", b$Strikes)),
        row("Result", ifelse(b$PlayResult %in% c("Undefined", NA), b$PitchCall, b$PlayResult)),
        row("Exit velo", ifelse(is.na(b$ExitSpeed), "-", paste0(fmt(b$ExitSpeed), " mph")))
      )
    )
  )
}

# Find the clicked pitch in `d` (matched by PitchUID; nearest dot as a fallback)
clicked_row <- function(ev, d) {
  if (is.null(ev) || nrow(ev) == 0 || nrow(d) == 0) return(NULL)
  if ("key" %in% names(ev) && !is.na(ev$key[1])) {
    hit <- d[d$PitchUID == as.character(ev$key[1]), ]
  } else {
    hit <- d[which.min((plate_x(d$PlateLocSide) - ev$x[1])^2 + (d$PlateLocHeight - ev$y[1])^2), ]
  }
  if (nrow(hit) == 0) NULL else hit[1, ]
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

# ---- INTERACTIVE STRIKE ZONE (Pitching tab) ----------------------------------
zone_levels <- function(hard, mid) {
  c(paste0("In play: EV ", hard, "+"),
    paste0("In play: EV ", mid, "-", hard),
    paste0("In play: EV under ", mid),
    "In play: no exit velo",
    "Whiff", "Called strike", "Ball", "Foul")
}
zone_colors <- function(hard, mid) {
  setNames(c("red", "orange", "#E6C200", "#9467bd",
             "#2ca02c", "blue", "black", "#9E9E9E"),
           zone_levels(hard, mid))
}

zone_prep <- function(d, hard = 70, mid = 60) {
  lv <- zone_levels(hard, mid)
  d |>
    filter(!is.na(PlateLocSide), !is.na(PlateLocHeight)) |>
    mutate(
      ZoneGroup = factor(case_when(
        PitchCall == "InPlay" & is.na(ExitSpeed)  ~ lv[4],
        PitchCall == "InPlay" & ExitSpeed >= hard ~ lv[1],
        PitchCall == "InPlay" & ExitSpeed >= mid  ~ lv[2],
        PitchCall == "InPlay"                     ~ lv[3],
        PitchCall == "StrikeSwinging"             ~ lv[5],
        PitchCall == "StrikeCalled"               ~ lv[6],
        PitchCall %in% c("BallCalled", "BallinDirt", "HitByPitch") ~ lv[7],
        str_detect(PitchCall, "^FoulBall")        ~ lv[8],
        TRUE                                      ~ NA_character_),
        levels = lv),
      HoverText = paste0(
        "<b>", TaggedPitchType, "</b> - ", ZoneGroup,
        "<br>Count: ", coalesce(CountLabel, "-"),
        "<br>Speed: ", fmt(RelSpeed), " mph",
        "<br>Spin: ", fmt(SpinRate, 0), " rpm",
        "<br>Horizontal break: ", fmt(HorzBreak), " in",
        "<br>Induced vertical break: ", fmt(InducedVertBreak), " in")
    ) |>
    filter(!is.na(ZoneGroup))
}

# key = PitchUID is what lets a click be matched back to its pitch
zone_ggplot <- function(df, hard = 70, mid = 60) {
  ggplot(df, aes(plate_x(PlateLocSide), PlateLocHeight, color = ZoneGroup,
                 text = HoverText, key = PitchUID)) +
    geom_path(data = data.frame(bx = c(ZONE_L, ZONE_R, ZONE_R, ZONE_L, ZONE_L),
                                by = c(ZONE_B, ZONE_B, ZONE_T, ZONE_T, ZONE_B)),
              aes(bx, by), inherit.aes = FALSE, color = ccu_teal, linewidth = 1.1) +
    geom_point(size = 3.5, alpha = 0.85) +
    scale_color_manual(values = zone_colors(hard, mid), drop = FALSE, name = NULL) +
    zone_layers(box = FALSE) +
    labs(x = PLATE_LABEL, y = "Height (ft)") +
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

# ---- QUADRANTS: balls in play by pitch location ------------------------------
# The strike zone and everything around it is split into four quadrants by a
# horizontal and a vertical line through the middle of the zone. Quadrants are
# "as drawn" (left/right follows the chart view; see FLIP_PLATE at the top).
QUAD_X      <- (ZONE_L + ZONE_R) / 2
QUAD_Y      <- (ZONE_B + ZONE_T) / 2
QUAD_LEVELS <- c("Upper left", "Upper right", "Lower left", "Lower right")
BB_TYPES    <- c("Ground ball", "Line drive", "Fly ball", "Pop up", "Bunt")
balltype_palette <- c("Ground ball" = ccu_bronze, "Line drive" = ccu_teal,
                      "Fly ball" = "#4575b4", "Pop up" = ccu_gray, "Bunt" = "#444444")

# Balls in play only. Reuses spray_prep() so every dot lands where it does on the spray chart.
quad_prep <- function(d, hard_min = 70) {
  d <- d |> filter(!is.na(PlateLocSide), !is.na(PlateLocHeight))
  spray_prep(d, include_fouls = FALSE, hard_min = hard_min) |>
    mutate(
      PlotX    = plate_x(PlateLocSide),
      Quadrant = factor(paste(if_else(PlateLocHeight >= QUAD_Y, "Upper", "Lower"),
                              if_else(PlotX < QUAD_X, "left", "right")),
                        levels = QUAD_LEVELS),
      BallType = factor(case_when(
        TaggedHitType == "GroundBall" ~ "Ground ball",
        TaggedHitType == "LineDrive"  ~ "Line drive",
        TaggedHitType == "FlyBall"    ~ "Fly ball",
        TaggedHitType == "Popup"      ~ "Pop up",
        TaggedHitType == "Bunt"       ~ "Bunt",
        is.na(Angle)                  ~ NA_character_,
        Angle < 10                    ~ "Ground ball",
        Angle < 25                    ~ "Line drive",
        Angle < 50                    ~ "Fly ball",
        TRUE                          ~ "Pop up"),
        levels = BB_TYPES),
      FieldSide = if_else(EndX < 0, "Left side", "Right side"),
      QuadHover = paste0(
        "<b>", ResultLabel, "</b> - ", BallType, " to the ", tolower(FieldSide),
        "<br>Exit velo: ", fmt(ExitSpeed), " mph | Launch angle: ", fmt(Angle), "\u00b0",
        ifelse(Tracked,
               paste0("<br>Distance: ", fmt(Distance, 0), " ft | Hang time: ", fmt(HangTime, 2), " s"),
               ""),
        "<br>", Batter, " vs ", Pitcher, " | ", format(Date, "%b %d"),
        "<br>Pitch: ", TaggedPitchType, " ", fmt(RelSpeed), " mph | ", Quadrant)
    ) |>
    filter(!is.na(BallType))
}

# Dots by pitch location, with the zone box and the two quadrant lines
quad_ggplot <- function(df, color_by = "Result") {
  by_result <- !identical(color_by, "Batted ball type")
  df$ColorGroup <- if (by_result) df$ResultGroup else df$BallType
  pal <- if (by_result) result_palette else balltype_palette
  zone <- data.frame(zx = c(ZONE_L, ZONE_R, ZONE_R, ZONE_L, ZONE_L),
                     zy = c(ZONE_B, ZONE_B, ZONE_T, ZONE_T, ZONE_B))
  vln  <- data.frame(vx = c(QUAD_X, QUAD_X), vy = c(0, 5.2))
  hln  <- data.frame(hx = c(-2.2, 2.2),      hy = c(QUAD_Y, QUAD_Y))
  ggplot(df, aes(PlotX, PlateLocHeight, color = ColorGroup, text = QuadHover, key = PitchUID)) +
    geom_path(data = zone, aes(zx, zy), inherit.aes = FALSE, color = "black", linewidth = 1) +
    geom_path(data = vln, aes(vx, vy), inherit.aes = FALSE, color = "black",
              linewidth = 0.8, linetype = "dashed") +
    geom_path(data = hln, aes(hx, hy), inherit.aes = FALSE, color = "black",
              linewidth = 0.8, linetype = "dashed") +
    geom_point(size = 4, alpha = 0.9) +
    scale_color_manual(values = pal, name = NULL) +
    zone_layers(box = FALSE) +
    labs(x = PLATE_LABEL, y = "Height (ft)") +
    theme_sb()
}

# Corner labels with the number of balls in play in each quadrant
quad_annotations <- function(df) {
  n  <- vapply(QUAD_LEVELS, function(q) sum(df$Quadrant == q), integer(1))
  mk <- function(q, x, y, xa, ya) {
    list(x = x, y = y, xref = "x", yref = "y", showarrow = FALSE,
         xanchor = xa, yanchor = ya, align = xa,
         text = paste0("<b>", q, "</b><br>", n[[q]], " in play"),
         font = list(color = "#666666", size = 13))
  }
  list(mk("Upper left",  -2.15, 5.1, "left",  "top"),
       mk("Upper right",  2.15, 5.1, "right", "top"),
       mk("Lower left",  -2.15, 0.1, "left",  "bottom"),
       mk("Lower right",  2.15, 0.1, "right", "bottom"))
}

# Number of balls in play in each quadrant by batted-ball type and side of the field
quad_table <- function(df) {
  one_row <- function(q) {
    x <- if (q == "All quadrants") df else filter(df, Quadrant == q)
    r <- tibble(Quadrant = q, `Balls in play` = nrow(x))
    for (bt in c("Ground ball", "Line drive", "Fly ball")) {
      for (side in c("Left", "Right")) {
        r[[paste(side, tolower(bt))]] <- nrow(filter(x, BallType == bt, FieldSide == paste(side, "side")))
      }
    }
    r[["Pop up / bunt"]] <- nrow(filter(x, BallType %in% c("Pop up", "Bunt")))
    r
  }
  map_dfr(c(QUAD_LEVELS, "All quadrants"), one_row)
}

# UI block, reused by the Pitching tab ("pq") and the Hitting tab ("hq")
quadrant_ui <- function(prefix, intro) {
  id <- function(x) paste0(prefix, "_", x)
  tagList(
    helpText(intro),
    radioButtons(id("color"), "Color by", choices = c("Result", "Batted ball type"), inline = TRUE),
    plotlyOutput(id("plot"), height = 650),
    uiOutput(id("note")),
    uiOutput(id("detail")),
    tags$h6("Balls in play by quadrant", style = "margin-top: 16px; font-weight: 600;"),
    helpText("Left and right side of the field come from the spray chart."),
    DTOutput(id("table"))
  )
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
    if (HAS_CSS) tags$link(rel = "stylesheet", type = "text/css", href = "assets/styles.css")
    else tags$style(HTML(FALLBACK_CSS)),
    tags$style(HTML(PRINT_CSS))
  ),
  sidebar = sidebar(
    width = 300,
    uiOutput("session_ui"),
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
      col_widths = c(6, 3, 3),
      uiOutput("pit_type_ui"),
      multi_select("pit_count", "Count", count_choices()[-1], "All counts"),
      multi_select("pit_side", "Batter side", c("Left", "Right"), "Both sides")
    ),
    card(card_header("Arsenal"), DTOutput("pit_table")),
    navset_card_tab(
      nav_panel("Location", plotOutput("pit_loc", height = 480)),
      nav_panel("Movement", plotOutput("pit_mov", height = 480)),
      nav_panel("Velocity", plotOutput("pit_velo", height = 480)),
      nav_panel(
        "Strike zone",
        plotlyOutput("pit_zone", height = 650),
        uiOutput("pit_zone_note"),
        uiOutput("pit_zone_detail")
      ),
      nav_panel(
        "Quadrants",
        quadrant_ui("pq", paste0(
          "Balls in play against our pitchers, placed by where the pitch was located. The dashed ",
          "lines split the strike zone into four quadrants. Hover a dot to see what it did on the ",
          "spray chart: result, exit velo, launch angle, batted-ball type and side of the field. ",
          "Follows the Pitcher, Game, At-bat, Pitch types, Count and Batter side filters."))
      ),
      nav_panel(
        "Strike % by count",
        helpText(paste0(
          "Strike % with the number of pitches in parentheses. Strike = called strike, swing and miss, ",
          "foul, or ball in play. Follows the Pitcher, Game, At-bat, Pitch type and Batter side filters; ",
          "the Count filter does not apply here because every count is shown. ",
          "Counts with only a few pitches swing a lot, so read the (n) too.")),
        DTOutput("pit_count_tbl")
      ),
      nav_panel(
        "Pitch calling",
        layout_columns(
          col_widths = c(5, 3),
          selectInput("calling_by", "Break down by",
                      choices = c("Count group" = "group", "Exact count" = "count",
                                  "Previous pitch" = "prev_type",
                                  "Previous pitch result" = "prev_result",
                                  "Batter side" = "side")),
          numericInput("calling_min", "Min pitches per row", value = 10, min = 1, max = 200)
        ),
        helpText(paste0(
          "Each cell is the % of that pitcher's pitches thrown in that situation; darker = thrown ",
          "more often. Top % is the share of the most-used pitch. Predictability runs 0 to 100: ",
          "0 means every pitch type is equally likely, 100 means always the same pitch (scaled to the ",
          "number of pitch types that pitcher throws). Compare each row to the All pitches baseline: ",
          "a situation that is much more lopsided than the baseline is a tendency hitters could sit on. ",
          "Follows the Pitcher, Game and Batter side filters. Rows under the minimum are hidden because ",
          "small samples look predictable by luck. Undefined/Other pitch types are ignored, and count ",
          "groups overlap (0-2 and 1-2 are in both Pitcher ahead and Two strikes).")),
        DTOutput("pit_calling_tbl"),
        uiOutput("pit_calling_note")
      ),
      nav_panel(
        "Pitch type",
        ptype_ui("pt", "Follows the same filters as the Arsenal table.")
      )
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
      multi_select("hit_hand", "Pitcher throws", c("Left", "Right"), "Both hands")
    ),
    div(class = "text-muted", textOutput("hit_lb_note")),
    navset_card_tab(
      title = "Leaderboard (follows Game / At-bat)",
      nav_panel("Results", DTOutput("hit_results")),
      nav_panel("Contact & discipline", DTOutput("hit_quality"))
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
      nav_panel(
        "Quadrants",
        quadrant_ui("hq", paste0(
          "Balls in play by our hitters, placed by where the pitch was located. The dashed lines ",
          "split the strike zone into four quadrants. Hover a dot to see what it did on the spray ",
          "chart: result, exit velo, launch angle, batted-ball type and side of the field. ",
          "Follows the Hitter, Game, At-bat and Pitcher throws filters."))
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
          nav_panel("By pitch type seen", DTOutput("sc_hit_bytype"))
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
          nav_panel("Pitch type", ptype_ui("st", "Follows the Opponent and Pitcher selections."))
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
      f <- list.files(DATA_DIR, pattern = "\\.csv$", full.names = TRUE, ignore.case = TRUE)
      paste(f, file.size(f), file.mtime(f), collapse = "|")
    },
    valueFunc = function() load_data(DATA_DIR)
  )

  all_data <- reactive({
    d <- raw()
    validate(need(!is.null(d) && nrow(d) > 0,
                  "No data found. Put your CSV exports in the data/ folder."))
    d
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
    multi_select("pit_player", "Pitcher", p, "All pitchers")
  })

  output$pit_type_ui <- renderUI({
    d <- my_pitching()
    if (!no_pick(input$pit_player)) d <- filter(d, Pitcher %in% input$pit_player)
    t <- sort(unique(d$TaggedPitchType))
    selectizeInput("pit_type", "Pitch types", choices = t, selected = t, multiple = TRUE)
  })

  # Game dropdown (only games the chosen pitcher appeared in)
  output$pit_game_ui <- renderUI({
    d <- my_pitching()
    if (!no_pick(input$pit_player)) d <- filter(d, Pitcher %in% input$pit_player)
    g <- d |> distinct(Date, Session) |> arrange(Date) |> pull(Session)
    multi_select("pit_game", "Game", g, "All games")
  })

  # At-bat dropdown (only when a single pitcher is chosen)
  output$pit_pa_ui <- renderUI({
    if (!one_pick(input$pit_player)) {
      return(helpText("Pick one pitcher to choose at-bats."))
    }
    d <- my_pitching() |> filter(Pitcher == input$pit_player)
    if (!no_pick(input$pit_game)) d <- filter(d, Session %in% input$pit_game)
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
    multi_select("pit_pa", "At-bat", setNames(pa$PA_ID, labels), "All at-bats")
  })

  # Pitching filters except the count (the strike-by-count table uses this directly)
  pit_base <- reactive({
    req(input$pit_type)
    d <- my_pitching() |> filter(TaggedPitchType %in% input$pit_type)
    if (!no_pick(input$pit_player)) d <- filter(d, Pitcher %in% input$pit_player)
    if (!no_pick(input$pit_side))   d <- filter(d, BatterSide %in% input$pit_side)
    if (!no_pick(input$pit_game))   d <- filter(d, Session %in% input$pit_game)
    if (one_pick(input$pit_player) && !no_pick(input$pit_pa)) d <- filter(d, PA_ID %in% input$pit_pa)
    d
  })

  # The arsenal table and all pitching charts use this: pitcher + game + at-bat + count
  pit_d <- reactive(apply_count_filter(pit_base(), input$pit_count))

  output$pit_count_tbl <- renderDT({
    d <- pit_base(); need_rows(d)
    show_table(strike_by_count(d), page = 25)
  })

  # ---- Pitch calling: ignores the pitch type, at-bat and count filters ----------
  pit_calling_base <- reactive({
    d <- my_pitching()
    if (!no_pick(input$pit_player)) d <- filter(d, Pitcher %in% input$pit_player)
    if (!no_pick(input$pit_side))   d <- filter(d, BatterSide %in% input$pit_side)
    if (!no_pick(input$pit_game))   d <- filter(d, Session %in% input$pit_game)
    d
  })

  calling_min <- reactive({
    m <- input$calling_min
    if (is.null(m) || is.na(m) || m < 1) 10 else m
  })

  pit_calling_res <- reactive({
    d <- pit_calling_base(); need_rows(d)
    calling_table(d, input$calling_by, calling_min())
  })

  output$pit_calling_tbl <- renderDT({
    res <- pit_calling_res()
    need_rows(res$data, "No rows have enough pitches. Lower 'Min pitches per row'.")
    brks   <- seq(10, 90, by = 10)
    brks_p <- seq(10, 70, by = 10)
    teal   <- colorRampPalette(c(ccu_white, ccu_teal))(length(brks) + 1)
    bronze <- colorRampPalette(c(ccu_white, ccu_bronze))(length(brks_p) + 1)
    show_table(res$data, page = 25) |>
      formatStyle(res$type_cols,
                  backgroundColor = styleInterval(brks, teal),
                  color = styleInterval(55, c(ccu_black, ccu_white))) |>
      formatStyle("Predictability",
                  backgroundColor = styleInterval(brks_p, bronze),
                  color = styleInterval(45, c(ccu_black, ccu_white)),
                  fontWeight = "bold")
  })

  output$pit_calling_note <- renderUI({
    res <- pit_calling_res()
    if (res$hidden > 0) {
      tags$p(class = "text-muted", style = "margin-top: 10px;",
             sprintf("%s row(s) hidden because they have fewer than %s pitches.",
                     res$hidden, calling_min()))
    }
  })

  # ---- Pitch type profile (Pitching tab: our pitchers) -------------------------
  output$pt_tbl <- renderDT({
    d <- pit_d(); need_rows(d)
    by <- pitcher_by(input$pit_player)
    tbl <- pitch_type_profile(d, by, input$pt_range)
    need_rows(tbl, "No tagged pitches for this selection.")
    ptype_table(tbl)
  })

  output$pit_table <- renderDT({
    d <- pit_d(); need_rows(d)
    by <- pitcher_by(input$pit_player)
    show_table(arsenal_display(arsenal(d, by)))
  })
  output$pit_loc  <- renderPlot({ d <- pit_d(); need_rows(d); plot_location(d) })
  output$pit_mov  <- renderPlot({ d <- pit_d(); need_rows(d); plot_movement(d) })
  output$pit_velo <- renderPlot({ d <- pit_d(); need_rows(d); plot_velo(d) })

  # ---- Interactive strike zone (follows pitcher / game / at-bat / pitch type) ----
  zone_hard <- reactive(hard_hit())
  zone_mid  <- reactive(min(60, zone_hard()))

  pit_zone_df <- reactive({
    d <- pit_d(); need_rows(d)
    df <- zone_prep(d, zone_hard(), zone_mid())
    need_rows(df, "No tracked pitch locations for this selection.")
    df
  })

  output$pit_zone <- renderPlotly({
    df <- pit_zone_df()
    pl <- ggplotly(zone_ggplot(df, zone_hard(), zone_mid()), tooltip = "text", source = "pit_zone")
    outline <- which(vapply(pl$x$data, function(tr) {
      identical(tr$mode, "lines") && length(tr$x) == 5
    }, logical(1)))
    if (length(outline) > 0) pl <- style(pl, hoverinfo = "none", traces = outline)
    pl |>
      event_register("plotly_click") |>
      layout(autosize = TRUE) |>
      config(responsive = TRUE)
  })

  output$pit_zone_note <- renderUI({
    df <- pit_zone_df()
    tags$p(class = "text-muted", style = "margin-top: 10px;",
           sprintf(paste0("%d pitches shown. Red/orange/yellow are balls in play by exit velo ",
                          "(cutoffs: %s and %s mph; red follows the sidebar hard-hit threshold). ",
                          "Purple = in play with no exit velo tracked."),
                   nrow(df), zone_hard(), zone_mid()))
  })

  output$pit_zone_detail <- renderUI({
    b <- clicked_row(event_data("plotly_click", source = "pit_zone"), pit_zone_df())
    if (is.null(b)) return(NULL)
    pitch_detail_card(b)
  })

  # ===========================================================================
  # HITTING
  # ===========================================================================
  my_hitting <- reactive(dat() |> filter(BatterTeam == MY_TEAM))

  output$hit_player_ui <- renderUI({
    b <- sort(unique(my_hitting()$Batter))
    multi_select("hit_player", "Hitter (for charts)", b, "Whole team")
  })

  hit_d <- reactive({
    d <- my_hitting()
    if (!no_pick(input$hit_hand)) d <- filter(d, PitcherThrows %in% input$hit_hand)
    d
  })

  # Game dropdown (only games the chosen hitter appeared in)
  output$hit_game_ui <- renderUI({
    d <- my_hitting()
    if (!no_pick(input$hit_player)) d <- filter(d, Batter %in% input$hit_player)
    g <- d |> distinct(Date, Session) |> arrange(Date) |> pull(Session)
    multi_select("hit_game", "Game", g, "All games")
  })

  # At-bat dropdown (only when a single hitter is chosen)
  output$hit_pa_ui <- renderUI({
    if (!one_pick(input$hit_player)) {
      return(helpText("Pick one hitter to choose at-bats."))
    }
    d <- my_hitting() |> filter(Batter == input$hit_player)
    if (!no_pick(input$hit_game)) d <- filter(d, Session %in% input$hit_game)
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
    multi_select("hit_pa", "At-bat", setNames(pa$PA_ID, labels), "All at-bats")
  })

  # Game + at-bat filter shared by the leaderboard tables AND the charts.
  # (The at-bat only applies once a single hitter is chosen.)
  hit_gp <- reactive({
    d <- hit_d()
    if (!no_pick(input$hit_game)) d <- filter(d, Session %in% input$hit_game)
    if (one_pick(input$hit_player) && !no_pick(input$hit_pa)) d <- filter(d, PA_ID %in% input$hit_pa)
    d
  })

  # The charts also narrow to the chosen hitter
  hit_sel <- reactive({
    d <- hit_gp()
    if (!no_pick(input$hit_player)) d <- filter(d, Batter %in% input$hit_player)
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
    multi_select("dev_player", "Player (pick one or several)", p, "Pick a player", selected = p[1])
  })

  dev_pit <- reactive({
    req(input$dev_player)
    my_pitching() |> filter(Pitcher %in% input$dev_player)
  })
  dev_hit <- reactive({
    req(input$dev_player)
    my_hitting() |> filter(Batter %in% input$dev_player)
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
    s <- arsenal(d, c("Date", "TaggedPitchType"))
    m <- input$dev_pit_metric
    ggplot(s, aes(Date, .data[[m]], color = TaggedPitchType, group = TaggedPitchType)) +
      geom_line(linewidth = 1) +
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
    s <- hit_summary(d, "Date", hard_hit())
    tm <- hit_summary(my_hitting(), "Date", hard_hit())
    ggplot(s, aes(Date, .data[[m]])) +
      geom_line(data = tm, color = "grey55", linetype = "dashed", linewidth = 1) +
      geom_point(data = tm, color = "grey55", size = 2) +
      geom_line(color = ccu_teal, linewidth = 1.2) +
      geom_point(aes(size = Pitches), color = ccu_teal) +
      scale_x_date(breaks = unique(s$Date), date_labels = "%b %d") +
      scale_size_continuous(range = c(2, 7)) +
      labs(x = NULL, y = names(HIT_METRICS)[HIT_METRICS == m], size = "Pitches seen") +
      theme_sb()
  })

  output$dev_pit_tbl <- renderDT({
    d <- dev_pit(); need_rows(d, "This player has no pitching data in the selected sessions.")
    show_table(arsenal_display(arsenal(d, c("Date", "TaggedPitchType"))))
  })
  output$dev_hit_tbl <- renderDT({
    d <- dev_hit(); need_rows(d, "This player has no hitting data in the selected sessions.")
    h <- hit_summary(d, "Date", hard_hit())
    show_table(left_join(hit_results_display(h, "Date"),
                         hit_quality_display(h, "Date") |> select(-any_of("Bats")),
                         by = "Date"))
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
    multi_select("sc_team", "Opponent", teams, "All opponents", selected = teams[1])
  })

  sc_teams <- reactive({
    d <- dat()
    if (no_pick(input$sc_team)) setdiff(unique(c(d$PitcherTeam, d$BatterTeam)), MY_TEAM) else input$sc_team
  })
  sc_hit  <- reactive(dat() |> filter(BatterTeam  %in% sc_teams()))
  sc_pit  <- reactive(dat() |> filter(PitcherTeam %in% sc_teams()))

  # ---- opponent hitters ----
  output$sc_hit_tbl <- renderDT({
    d <- sc_hit(); need_rows(d, "No opponent hitters in the selected sessions.")
    h <- hit_summary(d, "Batter", hard_hit())
    show_table(left_join(hit_results_display(h),
                         hit_quality_display(h) |> select(-any_of("Bats")),
                         by = "Batter"))
  })

  output$sc_hit_player_ui <- renderUI({
    b <- sort(unique(sc_hit()$Batter))
    multi_select("sc_hit_player", "Hitter", b, "All opponent hitters")
  })

  sc_hit_sel <- reactive({
    d <- sc_hit()
    if (!no_pick(input$sc_hit_player)) d <- filter(d, Batter %in% input$sc_hit_player)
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
    d <- sc_pit(); need_rows(d, "No opponent pitchers in the selected sessions.")
    show_table(arsenal_display(arsenal(d, c("Pitcher", "TaggedPitchType"))))
  })

  output$sc_pit_player_ui <- renderUI({
    p <- sort(unique(sc_pit()$Pitcher))
    multi_select("sc_pit_player", "Pitcher", p, "All opponent pitchers")
  })

  sc_pit_sel <- reactive({
    d <- sc_pit()
    if (!no_pick(input$sc_pit_player)) d <- filter(d, Pitcher %in% input$sc_pit_player)
    d
  })

  output$sc_pit_loc <- renderPlot({ d <- sc_pit_sel(); need_rows(d); plot_location(d) })
  output$sc_pit_mov <- renderPlot({ d <- sc_pit_sel(); need_rows(d); plot_movement(d) })
  # ---- Pitch type profile (Scouting tab: opponent pitchers) ---------------------
  output$st_tbl <- renderDT({
    d <- sc_pit_sel(); need_rows(d)
    by <- pitcher_by(input$sc_pit_player)
    tbl <- pitch_type_profile(d, by, input$st_range)
    need_rows(tbl, "No tagged pitches for this selection.")
    ptype_table(tbl)
  })

  output$sc_pit_count <- renderDT({
    d <- sc_pit_sel(); need_rows(d)
    d |>
      count(count_state, TaggedPitchType) |>
      group_by(count_state) |>
      mutate(pct = n / sum(n) * 100) |>
      ungroup() |>
      select(-n) |>
      pivot_wider(names_from = TaggedPitchType, values_from = pct, values_fill = 0) |>
      rename(Count = count_state) |>
      show_table()
  })

  # ===========================================================================
  # QUADRANTS (Pitching tab = "pq", Hitting tab = "hq")
  # ===========================================================================
  register_quadrants <- function(prefix, data_r) {
    id <- function(x) paste0(prefix, "_", x)

    quad_df <- reactive({
      d <- data_r(); need_rows(d)
      df <- quad_prep(d, hard_hit())
      need_rows(df, paste0("No balls in play with a tracked exit velo, direction and pitch ",
                           "location for this selection."))
      df
    })

    output[[id("plot")]] <- renderPlotly({
      df <- quad_df()
      pl <- ggplotly(quad_ggplot(df, input[[id("color")]]), tooltip = "text", source = prefix)
      line_traces <- which(vapply(pl$x$data, function(tr) identical(tr$mode, "lines"), logical(1)))
      if (length(line_traces) > 0) pl <- style(pl, hoverinfo = "none", traces = line_traces)
      ann <- c(pl$x$layout$annotations, quad_annotations(df))
      pl |>
        event_register("plotly_click") |>
        layout(autosize = TRUE, annotations = ann) |>
        config(responsive = TRUE)
    })

    output[[id("note")]] <- renderUI({
      df <- quad_df()
      total <- sum(data_r()$PitchCall == "InPlay", na.rm = TRUE)
      tags$p(class = "text-muted", style = "margin-top: 10px;",
             sprintf(paste0("%s of %s balls in play shown. The rest are missing a tracked exit velo, ",
                            "direction or pitch location."), nrow(df), total))
    })

    output[[id("detail")]] <- renderUI({
      b <- clicked_row(event_data("plotly_click", source = prefix), quad_df())
      if (is.null(b)) return(NULL)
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
              row("Result", b$ResultLabel),
              row("Exit velo", paste0(fmt(b$ExitSpeed), " mph")),
              row("Launch angle", paste0(fmt(b$Angle), "\u00b0")),
              row("Batted ball", paste0(b$BallType, " to the ", tolower(b$FieldSide))),
              row("Distance / hang time", ifelse(b$Tracked,
                                                 paste0(fmt(b$Distance, 0), " ft / ", fmt(b$HangTime, 2), " s"),
                                                 "not tracked far enough")),
              row("Pitch", paste0(b$TaggedPitchType, " | ", fmt(b$RelSpeed), " mph")),
              row("Pitch location", paste0(b$Quadrant, " (", fmt(b$PlotX, 2), " ft from center, ",
                                           fmt(b$PlateLocHeight, 2), " ft high)")),
              row("Pitcher / batter", paste0(b$Pitcher, " vs ", b$Batter)),
              row("Game / count", paste0(b$Session, " | ", b$CountLabel))
            )
          ),
          plotOutput(id("mini"), height = 320)
        )
      )
    })

    # Where that ball went on the spray chart
    output[[id("mini")]] <- renderPlot({
      b <- clicked_row(event_data("plotly_click", source = prefix), quad_df()); req(b)
      spray_ggplot(b, by_result = TRUE, show_paths = TRUE) +
        labs(title = NULL) + theme(legend.position = "none")
    })

    output[[id("table")]] <- renderDT({
      datatable(quad_table(quad_df()), rownames = FALSE,
                options = list(dom = "t", scrollX = TRUE, pageLength = 10))
    })
  }

  register_quadrants("pq", pit_d)     # our pitchers (Pitching tab filters)
  register_quadrants("hq", hit_sel)   # our hitters (Hitting tab filters)
}

shinyApp(ui, server)
