
# Shiny Describer (Bundled)

A self-contained Shiny app that ships with a CSV in `data/` so it can run on GitHub/Posit Connect/any server without requiring an upload.

## Run locally
```r
install.packages(c("shiny","readr","dplyr","tidyr","purrr","stringr","tibble","DT","ggplot2"))
shiny::runApp("app.R")
```

## Use bundled vs. uploaded data
- By default the app loads `data/anthro1_v2_20Jun2020.csv` (toggle **Use bundled data**).
- Untick to upload another CSV at runtime.

## Repo layout
```
shiny_describer/
  app.R
  data/
    anthro1_v2_20Jun2020.csv
  README.md
```

> If the dataset is large, consider Git LFS; if private, keep the repo private.
