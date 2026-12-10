# CCU Softball Analytics

An interactive R Shiny dashboard developed to support Coastal Carolina University Softball through TrackMan data analysis, performance evaluation, scouting, and player development.

## Features

- **Pitching Analytics:** Pitch velocity, spin rate, movement, strike percentage, pitch predictability, and interactive strike-zone visualizations.
- **Hitting Analytics:** Exit velocity, launch angle, contact quality, performance by count, and interactive spray charts.
- **Player Development:** Individual and team performance tracking.
- **Scouting:** Opponent pitching and hitting tendencies.
- **Interactive Filtering:** Select multiple players, games, and pitch types.
- **Automatic Data Detection:** Recognizes new TrackMan CSV files.

## Technologies

- R and RStudio
- R Shiny
- Plotly
- ggplot2
- dplyr
- HTML and CSS
- GitHub

## Running the Application

Clone this repository and open the project in RStudio.

Install the required packages:

```r
source("setup.R")
```

Launch the application:

```r
shiny::runApp(".")
```

## Project Structure

- `app.R` — Main application
- `www/` — Stylesheets and visual assets
- `data/` — Local TrackMan data
- `setup.R` — Package installation
- `.github/` — Automated code checks

## Collaboration

Authorized contributors are encouraged to develop new features, improve statistical analyses, and maintain the application through GitHub branches and pull requests.

## Data Privacy

TrackMan data and individual player performance information are intended for authorized personnel only. Sensitive data should not be committed to this repository.

## Project Mission

Provide Coastal Carolina University Softball with accessible, data-driven insights that support coaching decisions, competitive preparation, and athlete development while establishing a sustainable analytics platform for future student managers.

## Authors and Contributors

- Ian Pete — Developer and Data Analyst
- Additional authorized contributors
