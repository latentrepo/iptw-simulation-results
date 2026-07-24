# iptw-sim-results
This repository contains the simulation results in a Shiny app. To see the app, please visit the following link: 

## Rebuilding the app

1. Place the per repetition result files in `data-raw` (`models_small.csv.gz`, `cors_small.csv.gz`, `energy_small.csv.gz`).
2. Run the full build:

   ```
   Rscript R/make_app.R
   ```

   This precomputes the summary tables, prerenders the zip plot images, exports the app with shinylive and rebuilds the static page. Everything lands in `docs`.
3. Preview locally with `python3 -m http.server -d docs 8000` and commit `docs` when happy.

Scenario choices in both layers are derived from the data, so new scenarios or methods appear without code changes. New methods do need a check of the prerendered plots since facet layouts grow with the method count.

## Hosting

GitHub Pages, Settings then Pages, deploy from branch, `main` and `/docs`. 
