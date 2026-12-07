# Setworks Shiny app (v0.2)

Interactive app for making pairwise, chord and waterfall setworks from your
own CSV or the example data. Live at
<https://aosavi-setworks.share.connect.posit.cloud/>. Changes are listed in
[NEWS.md](NEWS.md).

## Run locally

```r
install.packages(c("shiny", "bslib", "dplyr", "readr", "ggplot2", "ggraph", "tidygraph"))
shiny::runApp()   # from this folder
```

## Files

| Path                 | Purpose |
|----------------------|---------|
| `app.R`              | UI and server |
| `R/pairwise_setwork.R`, `R/chord_setwork.R`, `R/waterfall_setwork.R` | Setwork plotting functions (auto-sourced by Shiny) |
| `data/barista.csv`   | Example incidence matrix (coffee drinks × ingredients) |
| `manifest.json`      | R version and package versions for Posit Connect Cloud |
| `NEWS.md`            | Changelog |

## Deploy (Posit Connect Cloud)

Connect Cloud builds the app from GitHub and reads `manifest.json` next to
`app.R`. To regenerate it after changing packages or files, run this from
this folder:

```r
rsconnect::writeManifest(appPrimaryDoc = "app.R")
```

Then open `manifest.json` and set `"platform"` to `"4.6.0"` if your local R is
newer. Connect Cloud supports R 4.0.0 to 4.6.0.
