# 00_run_all.R
# Runs every script in order, from the raw data to the final forecast.
# Then render report_ouma.qmd to produce the PDF.

scripts <- c(
  "R/01_clean_target.R",
  "R/02_clean_predictors.R",
  "R/03_build_snowpack.R",
  "R/04_build_model_data.R",
  "R/05_explore.R",
  "R/06_models.R",
  "R/07_cross_validation.R",
  "R/08_forecast_tests.R",
  "R/09_final_forecast.R"
)

for (s in scripts) {
  message("Running ", s)
  source(s, local = new.env())
}
message("Done. Now render report_ouma.qmd.")