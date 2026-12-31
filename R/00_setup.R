# =============================================================================
# 00_setup.R: shared paths, packages, theme and helpers
# Sourced at the top of every script. Paths are relative to the project root
# (open cambodia-electricity-constraint.Rproj, or set the working directory
# to the repository folder).
# =============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(scales)
  library(ggrepel)
  library(here)
})

# --- Paths -------------------------------------------------------------------
raw_dir        <- here("data", "raw")
restricted_dir <- here("data", "restricted")   # not on GitHub (licence), see README
fig_dir        <- here("output", "figures")
tab_dir        <- here("output", "tables")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tab_dir, recursive = TRUE, showWarnings = FALSE)

# --- Peer group (selected by Ward clustering in the underlying diagnostic) ---
peers <- c("KHM", "VNM", "LAO", "MMR", "THA", "BGD", "LKA")
peer_labels <- c(KHM = "Cambodia", VNM = "Vietnam", LAO = "Laos",
                 MMR = "Myanmar", THA = "Thailand", BGD = "Bangladesh",
                 LKA = "Sri Lanka")
peer_colors <- c(Cambodia = "#E00025", Vietnam = "#E8722A", Thailand = "#000080",
                 Laos = "#40E0D0", Myanmar = "#90EE90", Bangladesh = "#006400",
                 `Sri Lanka` = "#6B8E23", Morocco = "#8E6BBF")

# --- Theme -------------------------------------------------------------------
th <- theme_minimal(base_size = 12) +
  theme(plot.title    = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(size = 10, colour = "grey40"),
        plot.caption  = element_text(size = 8, colour = "grey50"),
        legend.position  = "bottom",
        panel.grid.minor = element_blank())

# --- Helpers -----------------------------------------------------------------
save_fig <- function(p, name, w = 10, h = 5.5) {
  ggsave(file.path(fig_dir, paste0(name, ".png")), p,
         width = w, height = h, dpi = 300, bg = "white")
}

# Prints a memo number next to the value the script computes, so every claim
# in the memo can be checked against the code in one place.
check <- function(label, value, memo = NULL, digits = 2) {
  v <- if (is.numeric(value)) formatC(value, format = "f", digits = digits) else value
  cat(sprintf("  %-55s %10s%s\n", label, v,
              if (is.null(memo)) "" else paste0("   (memo: ", memo, ")")))
}

require_file <- function(path, how) {
  if (!file.exists(path)) {
    stop("Missing file: ", path, "\n  ", how, call. = FALSE)
  }
  path
}
