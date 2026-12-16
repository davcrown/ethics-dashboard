# Rice University (RUPD) Safety Analytics

An R Shiny dashboard that turns the Rice University Police Department's [daily crime log](https://rupdadmin.rice.edu/crimelog/unskinned/) into campus-wide patterns, from 2015 to today. It began as a DSCI 303 project.

**[Open the live dashboard](https://dacrown.shinyapps.io/ethicsdashboard/)**

## What it shows

| Tab | Contents |
| --- | --- |
| **Overview** | Headline numbers, the change from the same season last year, charges by type and place, and case outcomes |
| **Map** | Reported charges across campus, colored by kind of location |
| **Trends** | Charges by week or month, by hour of day, and across semesters |
| **About** | Limitations, data sources, and how much of each semester the data covers |

Filters for semester, location group and charge group sit in a sidebar that folds away.

## Data and privacy

The crime log is public, but a searchable archive of it could help someone work out who was involved in a case. So:

- **The dashboard shows totals only.** It has no list or search of cases, hides counts and selections smaller than 5, and counts sexual offenses and harassment, stalking & hate charges only in campus-wide totals. The rules are in [`R/privacy.R`](R/privacy.R).
- **This repository has no case data.** `data/` holds only map coordinates. The scripts below rebuild the rest from public sources. Please don't commit the results.

The log itself only goes back about two months. The dashboard's data combines:

- the live log, collected regularly since Fall 2026
- copies saved by the [Internet Archive](https://web.archive.org/web/*/rupdadmin.rice.edu/crimelog/unskinned/), which recover most semesters since Spring 2015
- records collected by hand from March 1 to April 28, 2026

## Run it locally

You need R and Python 3.9 or newer. The Python script uses no extra packages.

1. Install the R packages:

   ```r
   install.packages(c("shiny", "shinythemes", "leaflet", "plotly", "ggplot2", "dplyr", "tidyr",
                      "stringr", "readr", "lubridate", "DT", "htmltools"))
   ```

2. Build the data. This downloads about 90 archived copies of the log, with a pause between each, so it takes about 15 minutes:

   ```bash
   python update_data.py --backfill
   ```

3. Start the app:

   ```r
   shiny::runApp()
   ```

A rebuilt copy won't match the live dashboard exactly, because it lacks the hand-collected records and anything that left the log before it was archived.

## Keep the data current

Run this at least every few weeks, before cases scroll off the live log:

```bash
python update_data.py            # add the latest cases
python update_data.py --deploy   # ...and redeploy to shinyapps.io
```

On Windows, `schedule_update.ps1` runs it every Monday. Add `-Deploy` to also redeploy, or `-Remove` to stop:

```powershell
powershell -ExecutionPolicy Bypass -File schedule_update.ps1
```

`--deploy` needs the `rsconnect` R package, already connected to your own shinyapps.io account.

If the log is down or its layout changes, the data is left alone and the reason is written to `records/update.log`. New charge or location names that need adding to `R/lookups.R` or `data/location_coords.csv` are listed when the app starts.

## How it's organized

| Path | Purpose |
| --- | --- |
| `app.R` | Starts the app |
| `R/data.R`, `R/lookups.R` | Load and clean the data; group charges, locations and dispositions |
| `R/privacy.R` | Rules for small counts and sensitive charges |
| `R/ui.R`, `R/server.R` | Layout and filters |
| `R/overview.R`, `R/charts.R`, `R/map.R`, `R/tables.R`, `R/notices.R` | What each tab shows |
| `data/location_coords.csv` | Map coordinates |
| `update_data.py` | Collects the log and writes the data files |
| `test_update_data.py` | Tests, using made-up cases: `python -m unittest` |
| `schedule_update.ps1` | Weekly updates on Windows |

Building the data adds these files, which git ignores:

- `data/`: the CSVs that the app reads, one per semester plus coverage and source lists
- `records/`: the master database (`crimelog.sqlite`), which also tracks how each record changed, plus saved log pages and the run log

## Limitations

This dashboard is for awareness, not prediction.

- Counts are small, and incidents are often reported well after they happen.
- Some semesters have gaps where no copy of the log was saved. 2016 is missing entirely.
- Outcomes of older cases may have changed since they were archived.
- The charge and location groups were made for this dashboard and are not official RUPD categories.

This is an independent project, not an official Rice University or RUPD product.

## License and credits

Code is licensed under [Apache 2.0](LICENSE). Map coordinates and map tiles come from [OpenStreetMap](https://www.openstreetmap.org/copyright) contributors (ODbL).

Questions or concerns: dac15@rice.edu
