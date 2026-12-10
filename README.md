# CCU Softball Analytics

Private collaborative R Shiny dashboard for pitching, hitting, player development and scouting. The app and CSS are preserved from the latest supplied app (8).R and styles (1).css files.

## Local setup
1. Clone the repository in RStudio (File > New Project > Version Control > Git).
2. Open the RStudio project and run `source("setup.R")` in the console.
3. Place authorized TrackMan CSV exports in `data/`, or set `TRACKMAN_DATA_DIR` in your local `.Renviron` to an approved data directory and restart R.
4. Run `shiny::runApp(".")`. Optional: place an authorized logo at `www/ccu-logo.png`.
5. To lock dependencies, the maintainer should run `renv::init(bare = TRUE)` and `renv::snapshot(type = "explicit")` after testing. Commit the generated renv files and lockfile. Other developers then use `renv::restore()`. No lockfile is supplied because package versions have not been verified.

## Collaboration
Use a private organization-owned repository where possible. Invite collaborators in Settings. Pull main, create a feature branch, make and test changes, commit and push, then open a pull request. Review before merging. The included GitHub Actions workflow checks R syntax only, not application behavior. Enable branch protection if supported.

## Publishing
Connect the private repository to Posit Connect Cloud (https://connect.posit.cloud/) using an authorized account. Select the repository, main branch and app.R at the repository root. Configure automatic publishing if available. Verify the hosting plan supports private authenticated apps before deploying any real data. A private repository does not make the hosted app private.

The current app reads CSV files from a local directory. GitHub does not supply the ignored data files to the hosted app. For production, arrange approved persistent storage accessible to the host, or adapt the loader to an approved database/cloud API. Configure credentials through host secrets, never Git. Do not assume a local path on your laptop exists on the host.

## Before launch
- Confirm university authorization for data hosting, access and branding.
- Verify all filters, plots, tables and data refresh using authorized data.
- Confirm only intended viewers can access the published application.
- Keep ownership and deployment credentials with the team, not a departing student.

## Source status
The latest uploaded app (8).R and styles (1).css are included unchanged, renamed to app.R and www/styles.css. No live R runtime test or hosting deployment was performed when assembling this package.
