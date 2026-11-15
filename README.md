# NHL Game Score Projection

MDA9159A regression project: can a player's previous three seasons predict his
Game Score per game next season?

## Data

- Player season summaries: [MoneyPuck.com](https://moneypuck.com)
- Final standings: NHL API (fetched by `R/01_get_standings.R`)

## Run order

After cloning, run `renv::restore()` to install the package versions in `renv.lock`. Then:

1. `R/01_get_standings.R`
2. `R/02_build_dataset.R`
3. `R/03_select_features.R`
4. `R/04_pass2_features.R`
5. `analysis/explore.Rmd`
6. `analysis/02_modelling.Rmd`
7. `analysis/03_pass2.Rmd`
