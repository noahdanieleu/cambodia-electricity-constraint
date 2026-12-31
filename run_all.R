# =============================================================================
# run_all.R: reproduce every number and figure in the memo
#
# Open cambodia-electricity-constraint.Rproj (or set the working directory to
# this folder) and run:  source("run_all.R")
# Each script prints a "Memo checks" block comparing its results with the memo.
# Scripts whose restricted data are missing (see README) are skipped.
# =============================================================================

pkgs <- c("tidyverse", "scales", "ggrepel", "here", "readxl", "httr", "jsonlite", "haven")
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing)

scripts <- c("01_tariffs_peers.R", "02_supply_bottleneck.R", "03_electricity_intensity.R",
             "04_generators_wbes.R", "05_finance.R", "06_peer_selection_world.R", "07_peer_basket_intensity.R")

for (s in scripts) {
  cat("\n##########", s, "##########\n")
  tryCatch(source(here::here("R", s)),
           error = function(e) message("Skipped ", s, ": ", conditionMessage(e)))
}
