# NHL Game Score Projection

MDA9159A regression project: can a player's previous three seasons predict his
Game Score per game next season?

## Data

- Player season summaries: [MoneyPuck.com](https://moneypuck.com)
- Final standings: NHL API (fetched by `R/01_get_standings.R`)

## Run order

The report was rebuilt with R 4.6.1 and Pandoc 3.10. The historical
`renv.lock` omits three packages used in later notebooks. Install the
required packages in R before running the reproduction script:

```r
install.packages(c("tidyverse", "car", "broom", "here", "knitr", "MASS",
                   "gridExtra", "lmtest", "sandwich", "rmarkdown"))
```

Use a working copy with Pandoc available. From the project root, run:

```text
Rscript --vanilla report/reproduce.R
```

This uses the checked-in raw data, runs data scripts 02--04, and renders
`explore.Rmd` and notebooks 02--06 in order. It regenerates the model log,
training and pooled model files, the lag-weighting plot, and the session
record in `output/session-info.txt`. The analysis knits go in
`output/knits/`.

Run `R/01_get_standings.R` separately to refresh the standings snapshot.
Compile the report from `report/` with `latexmk -pdf report.tex`.
