### ============================================================================
### Run the full BirdInequity pipeline on the simulated demo dataset
### Usage : from the repository root, run  Rscript demo/run_demo.R
###         (or open the repository folder in RStudio and source this file)
### Output: demo/output/ (figures, model caches and statistics tables) and
###         demo/data/RouteMetrics_2025*.csv (route-level metrics)
### NOTE  : the demo data are simulated; the numbers have no biological meaning.
### ============================================================================

if (!file.exists("demo/run_demo.R"))
  stop("Please run this script from the repository root (the BirdInequity folder).")

Sys.setenv(
  BIRDINEQUITY_DATA_DIR  = "demo/data",
  BIRDINEQUITY_ELTON_DIR = "demo/data",
  BIRDINEQUITY_OUT_DIR   = "demo/output"
)

# Start from a clean output folder so that no cached models are reused
unlink("demo/output", recursive = TRUE)
dir.create("demo/output/figures", recursive = TRUE, showWarnings = FALSE)

scripts <- c("data_preparation.R", "figure_1.R", "figure_2.R",
             "figure_3.R", "figure_4.R")

t_start <- Sys.time()
for (s in scripts) {
  message("\n========== Running ", s, " ==========")
  t0 <- Sys.time()
  source(s, local = new.env())
  message(sprintf("Finished %s in %.1f s", s,
                  as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}
message(sprintf("\nDemo finished in %.1f minutes. Output written to demo/output/",
                as.numeric(difftime(Sys.time(), t_start, units = "mins"))))
