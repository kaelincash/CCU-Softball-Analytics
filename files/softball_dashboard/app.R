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
#                      "readr", "stringr", "purrr"))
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

# ---- SETTINGS (edit these) ---------------------------------------------------
MY_TEAM  <- "COA_CAR_SB"   # exactly as it appears in PitcherTeam / BatterTeam
DATA_DIR <- "data"

# Strike zone in feet (catcher's view). Width = 17 in plate. Height is a
# generic softball zone - adjust to taste.
ZONE_L <- -0.708; ZONE_R <- 0.708
ZONE_B <-  1.5;   ZONE_T <-  3.5

# ---- COLUMN GROUPS -----------------------------------------------------------
NUM_COLS <- c("RelSpeed", "SpinRate", "InducedVertBreak", "HorzBreak", "Extension",
              "RelHeight", "RelSide", "PlateLocSide", "PlateLocHeight",
              "ExitSpeed", "Angle", "Direction", "Bearing", "Distance", "HangTime",
              "Balls", "Strikes", "Inning", "PAofInning", "PitchNo")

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
theme_sb <- function() theme_minimal(base_size = 14) + theme(legend.position = "bottom")

zone_layers <- function() {
  list(
    annotate("rect", xmin = ZONE_L, xmax = ZONE_R, ymin = ZONE_B, ymax = ZONE_T,
             fill = NA, color = "black", linewidth = 0.8),
    coord_equal(xlim = c(-2.2, 2.2), ylim = c(0, 5.2))
  )
}

plot_location <- function(d) {
  ggplot(d, aes(PlateLocSide, PlateLocHeight, color = TaggedPitchType)) +
    geom_point(size = 3, alpha = 0.8) +
    zone_layers() +
    labs(x = "Horizontal location (ft, catcher's view)", y = "Height (ft)", color = NULL) +
    theme_sb()
}

plot_movement <- function(d) {
  ggplot(d, aes(HorzBreak, InducedVertBreak, color = TaggedPitchType)) +
    geom_hline(yintercept = 0, color = "grey70") +
    geom_vline(xintercept = 0, color = "grey70") +
    geom_point(size = 3, alpha = 0.8) +
    labs(x = "Horizontal break (in)", y = "Induced vertical break (in)", color = NULL) +
    theme_sb()
}

plot_velo <- function(d) {
  ggplot(d, aes(TaggedPitchType, RelSpeed, fill = TaggedPitchType)) +
    geom_boxplot(alpha = 0.5, outlier.shape = NA, show.legend = FALSE) +
    geom_jitter(width = 0.15, alpha = 0.5, size = 1.5, show.legend = FALSE) +
    labs(x = NULL, y = "Release speed (mph)") +
    theme_sb()
}

plot_swing_map <- function(d) {
  d <- d |>
    mutate(Outcome = case_when(
      whiff                        ~ "Whiff",
      swing                        ~ "Swing - contact",
      PitchCall == "StrikeCalled"  ~ "Called strike",
      TRUE                         ~ "Take (ball)"))
  ggplot(d, aes(PlateLocSide, PlateLocHeight, color = Outcome)) +
    geom_point(size = 3, alpha = 0.8) +
    scale_color_manual(values = c("Whiff" = "#d73027", "Swing - contact" = "#4575b4",
                                  "Called strike" = "#fdae61", "Take (ball)" = "grey60")) +
    zone_layers() +
    labs(x = "Horizontal location (ft, catcher's view)", y = "Height (ft)", color = NULL) +
    theme_sb()
}

plot_spray <- function(d) {
  d <- d |>
    filter(bbe, !is.na(Bearing), !is.na(Distance)) |>
    mutate(x = Distance * sin(Bearing * pi / 180),
           y = Distance * cos(Bearing * pi / 180))
  need_rows(d, "No tracked batted balls for this selection.")

  th  <- seq(-45, 45, length.out = 80) * pi / 180
  arc <- data.frame(x = 200 * sin(th), y = 200 * cos(th))
  dia <- data.frame(x = c(0, 42.4, 0, -42.4, 0), y = c(0, 42.4, 84.9, 42.4, 0))
  foul <- data.frame(xend = c(-141.4, 141.4), yend = c(141.4, 141.4))

  ggplot() +
    geom_path(data = arc, aes(x, y), color = "grey50") +
    geom_segment(data = foul, aes(x = 0, y = 0, xend = xend, yend = yend), color = "grey50") +
    geom_path(data = dia, aes(x, y), color = "grey50") +
    geom_point(data = d, aes(x, y, color = PlayResult), size = 3.5, alpha = 0.85) +
    coord_equal(xlim = c(-230, 230), ylim = c(-10, 250)) +
    labs(x = NULL, y = NULL, color = NULL,
         caption = "Landing location from Bearing + Distance (assumes + bearing = toward right field)") +
    theme_sb() +
    theme(axis.text = element_blank(), panel.grid = element_blank())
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
  title = "Softball Analytics",
  theme = bs_theme(bootswatch = "flatly"),
  fillable = FALSE,
  sidebar = sidebar(
    width = 300,
    uiOutput("session_ui"),
    numericInput("hard_hit", "Hard-hit threshold (mph)", value = 60, min = 30, max = 100),
    helpText("Drop new CSV exports into the data/ folder - the app refreshes on its own.")
  ),

  # ---- PITCHING --------------------------------------------------------------
  nav_panel(
    "Pitching",
    layout_columns(
      col_widths = c(4, 5, 3),
      uiOutput("pit_player_ui"),
      uiOutput("pit_type_ui"),
      selectInput("pit_side", "Batter side", c("All", "Left", "Right"))
    ),
    card(card_header("Arsenal"), DTOutput("pit_table")),
    navset_card_tab(
      nav_panel("Location", plotOutput("pit_loc", height = 480)),
      nav_panel("Movement", plotOutput("pit_mov", height = 480)),
      nav_panel("Velocity", plotOutput("pit_velo", height = 480))
    )
  ),

  # ---- HITTING ---------------------------------------------------------------
  nav_panel(
    "Hitting",
    layout_columns(
      col_widths = c(6, 6),
      uiOutput("hit_player_ui"),
      selectInput("hit_hand", "Pitcher throws", c("All", "Left", "Right"))
    ),
    navset_card_tab(
      title = "Team leaderboard",
      nav_panel("Results", DTOutput("hit_results")),
      nav_panel("Contact & discipline", DTOutput("hit_quality"))
    ),
    navset_card_tab(
      title = "Selected hitter (or whole team)",
      nav_panel("Spray chart", plotOutput("hit_spray", height = 480)),
      nav_panel("Exit velo vs launch angle", plotOutput("hit_evla", height = 480)),
      nav_panel("Swing decisions", plotOutput("hit_swing", height = 480))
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
          nav_panel("Spray chart", plotOutput("sc_hit_spray", height = 480)),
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
          nav_panel("Pitch mix by count", DTOutput("sc_pit_count"))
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
    selectInput("pit_player", "Pitcher", c("All pitchers" = "All", p))
  })

  output$pit_type_ui <- renderUI({
    req(input$pit_player)
    d <- my_pitching()
    if (input$pit_player != "All") d <- filter(d, Pitcher == input$pit_player)
    t <- sort(unique(d$TaggedPitchType))
    selectizeInput("pit_type", "Pitch types", choices = t, selected = t, multiple = TRUE)
  })

  pit_d <- reactive({
    req(input$pit_player, input$pit_type)
    d <- my_pitching() |> filter(TaggedPitchType %in% input$pit_type)
    if (input$pit_player != "All") d <- filter(d, Pitcher == input$pit_player)
    if (input$pit_side != "All")   d <- filter(d, BatterSide == input$pit_side)
    d
  })

  output$pit_table <- renderDT({
    d <- pit_d(); need_rows(d)
    by <- if (input$pit_player == "All") c("Pitcher", "TaggedPitchType") else "TaggedPitchType"
    show_table(arsenal_display(arsenal(d, by)))
  })
  output$pit_loc  <- renderPlot({ d <- pit_d(); need_rows(d); plot_location(d) })
  output$pit_mov  <- renderPlot({ d <- pit_d(); need_rows(d); plot_movement(d) })
  output$pit_velo <- renderPlot({ d <- pit_d(); need_rows(d); plot_velo(d) })

  # ===========================================================================
  # HITTING
  # ===========================================================================
  my_hitting <- reactive(dat() |> filter(BatterTeam == MY_TEAM))

  output$hit_player_ui <- renderUI({
    b <- sort(unique(my_hitting()$Batter))
    selectInput("hit_player", "Hitter (for charts)", c("Whole team" = "All", b))
  })

  hit_d <- reactive({
    d <- my_hitting()
    if (input$hit_hand != "All") d <- filter(d, PitcherThrows == input$hit_hand)
    d
  })

  hit_sel <- reactive({
    req(input$hit_player)
    d <- hit_d()
    if (input$hit_player != "All") d <- filter(d, Batter == input$hit_player)
    d
  })

  hit_tbl <- reactive({
    d <- hit_d(); need_rows(d)
    hit_summary(d, "Batter", hard_hit())
  })

  output$hit_results <- renderDT(show_table(hit_results_display(hit_tbl())))
  output$hit_quality <- renderDT(show_table(hit_quality_display(hit_tbl())))

  output$hit_spray <- renderPlot({ d <- hit_sel(); need_rows(d); plot_spray(d) })
  output$hit_evla  <- renderPlot({ d <- hit_sel(); need_rows(d); plot_ev_la(d, hard_hit()) })
  output$hit_swing <- renderPlot({ d <- hit_sel(); need_rows(d); plot_swing_map(d) })

  # ===========================================================================
  # PLAYER DEVELOPMENT
  # ===========================================================================
  output$dev_player_ui <- renderUI({
    d <- dat()
    p <- sort(unique(c(d$Pitcher[d$PitcherTeam == MY_TEAM], d$Batter[d$BatterTeam == MY_TEAM])))
    selectInput("dev_player", "Player", p)
  })

  dev_pit <- reactive({
    req(input$dev_player)
    my_pitching() |> filter(Pitcher == input$dev_player)
  })
  dev_hit <- reactive({
    req(input$dev_player)
    my_hitting() |> filter(Batter == input$dev_player)
  })

  output$dev_boxes <- renderUI({
    p <- dev_pit(); h <- dev_hit()
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box("Top pitch speed (mph)", fmt(smax(p$RelSpeed))),
      value_box("Pitches thrown", nrow(p)),
      value_box("Top exit velo (mph)", fmt(smax(h$ExitSpeed[h$bbe]))),
      value_box("Longest tracked batted ball (ft)", fmt(smax(h$Distance[h$bbe]), 0))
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
      geom_line(color = "#2c7fb8", linewidth = 1.2) +
      geom_point(aes(size = Pitches), color = "#2c7fb8") +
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
    selectInput("sc_team", "Opponent", teams)
  })

  sc_hit  <- reactive({ req(input$sc_team); dat() |> filter(BatterTeam  == input$sc_team) })
  sc_pit  <- reactive({ req(input$sc_team); dat() |> filter(PitcherTeam == input$sc_team) })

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
    selectInput("sc_hit_player", "Hitter", c("All opponent hitters" = "All", b))
  })

  sc_hit_sel <- reactive({
    req(input$sc_hit_player)
    d <- sc_hit()
    if (input$sc_hit_player != "All") d <- filter(d, Batter == input$sc_hit_player)
    d
  })

  output$sc_hit_swing <- renderPlot({ d <- sc_hit_sel(); need_rows(d); plot_swing_map(d) })
  output$sc_hit_spray <- renderPlot({ d <- sc_hit_sel(); need_rows(d); plot_spray(d) })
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
    selectInput("sc_pit_player", "Pitcher", c("All opponent pitchers" = "All", p))
  })

  sc_pit_sel <- reactive({
    req(input$sc_pit_player)
    d <- sc_pit()
    if (input$sc_pit_player != "All") d <- filter(d, Pitcher == input$sc_pit_player)
    d
  })

  output$sc_pit_loc <- renderPlot({ d <- sc_pit_sel(); need_rows(d); plot_location(d) })
  output$sc_pit_mov <- renderPlot({ d <- sc_pit_sel(); need_rows(d); plot_movement(d) })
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
}

shinyApp(ui, server)
