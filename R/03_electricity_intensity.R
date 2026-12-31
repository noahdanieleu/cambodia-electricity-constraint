# =============================================================================
# 03_electricity_intensity.R: product-level electricity intensity
#
#   1. Electricity intensity of each US industry from the BEA 2017 Use table
#      (electricity inputs / total intermediate inputs, relative to the
#      economy-wide average  ->  1 = average)
#   2. Map industries (NAICS 3-digit) to HS4 products via the Census
#      HS10-NAICS export concordance
#   3. Merge with Atlas HS92 4-digit trade data for Cambodia (Atlas API)
#   4. Figures + memo numbers: export basket 0.46 vs Strategic Bets 0.87
#
# This implements the measure described in the PP413 final report. 
# The report's figures were 0.595 and 0.782; the
# difference comes from the aggregation level (electronics at NAICS 334
# rather than semiconductors alone) and revised Atlas data. See README.
# =============================================================================

source(here::here("R", "00_setup.R"))
library(readxl)
library(httr)
library(jsonlite)

bea_file   <- require_file(file.path(raw_dir, "bea", "IOUse_After_Redefinitions_PRO_2017_Detail.xlsx"),
                           "Download AllTablesIO.zip from https://apps.bea.gov/industry/iTables%20Static%20Files/AllTablesIO.zip")
conc_file  <- require_file(file.path(raw_dir, "census", "exp-code.txt"),
                           "Download the 2017 export concordance from https://www.census.gov/foreign-trade/reference/codes/index.html")
atlas_file <- file.path(raw_dir, "atlas", "khm_hs92_4digit_2000_2024.csv")   # created from the API if missing
bets_file  <- require_file(file.path(raw_dir, "atlas", "cambodia_strategic_bets_balanced.csv"),
                           "Export from atlas.hks.harvard.edu: Cambodia > Growth Opportunities > Strategic Bets, Balanced Portfolio")
out_dir    <- file.path(fig_dir, "03_intensity")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

ELEC_CODE <- "221100"   # BEA detail commodity: electric power generation, transmission & distribution

# -----------------------------------------------------------------------------
# 1. ELECTRICITY INTENSITY BY INDUSTRY (BEA Use table)
# -----------------------------------------------------------------------------
sheets <- excel_sheets(bea_file)
bea_sheet <- if ("2017" %in% sheets) "2017" else sheets[1]
cat("Reading BEA sheet:", bea_sheet, "\n")
raw <- read_excel(bea_file, sheet = bea_sheet, col_names = FALSE, .name_repair = "minimal")

# Locate the header row (first column says "Code") instead of hard-coding skip
hdr <- which(str_trim(as.character(raw[[1]])) == "Code")[1]
stopifnot(!is.na(hdr))
use <- raw[(hdr + 1):nrow(raw), ]
names(use) <- c("code", "desc", as.character(unlist(raw[hdr, -(1:2)])))

ind_cols <- setdiff(names(use), c("code", "desc"))
ind_cols <- ind_cols[str_detect(ind_cols, "^[0-9]")]   # industry columns only (drops T001, F010, ...)

to_num <- function(x) suppressWarnings(as.numeric(x)) %>% replace_na(0)

elec_row  <- use %>% filter(code == ELEC_CODE)
total_row <- use %>% filter(code == "T005")            # total intermediate inputs
stopifnot(nrow(elec_row) == 1, nrow(total_row) == 1)

intensity_ind <- tibble(
  bea_code = ind_cols,
  elec     = map_dbl(ind_cols, ~ to_num(elec_row[[.x]])),
  total    = map_dbl(ind_cols, ~ to_num(total_row[[.x]]))
) %>%
  mutate(naics3 = str_sub(bea_code, 1, 3)) %>%
  group_by(naics3) %>%
  summarise(elec = sum(elec), total = sum(total), .groups = "drop") %>%
  filter(total > 0) %>%
  mutate(elec_share = elec / total)

econ_avg <- sum(intensity_ind$elec) / sum(intensity_ind$total)
intensity_ind <- intensity_ind %>% mutate(elec_intensity = elec_share / econ_avg)

cat(sprintf("Economy-wide electricity share of intermediate inputs: %.2f%%\n", econ_avg * 100))
print(intensity_ind %>% arrange(desc(elec_intensity)) %>% head(10))

# -----------------------------------------------------------------------------
# 2. HS4 -> NAICS3 (Census export concordance, fixed-width file)
# -----------------------------------------------------------------------------
# Layout per Census EXP-STRU.TXT (2017): characters 1-10 = Schedule B code,
# 266-271 = NAICS. Some NAICS codes end in "X" (e.g. 11211X); the first
# three digits are always numeric, which is all we need.
conc_raw <- read_lines(conc_file, locale = locale(encoding = "latin1"))
conc <- tibble(
  hs10  = str_sub(conc_raw, 1, 10),
  naics = str_trim(str_sub(conc_raw, 266, 271))
) %>%
  filter(str_detect(hs10, "^[0-9]{10}$"), str_detect(naics, "^[0-9]{3}")) %>%
  mutate(hs4 = str_sub(hs10, 1, 4), naics3 = str_sub(naics, 1, 3))

# Each HS4 gets the NAICS3 that most of its HS10 lines map to
hs4_naics <- conc %>%
  count(hs4, naics3) %>%
  group_by(hs4) %>% slice_max(n, n = 1, with_ties = FALSE) %>% ungroup() %>%
  select(hs4, naics3)

hs4_intensity <- hs4_naics %>%
  inner_join(intensity_ind %>% select(naics3, elec_intensity), by = "naics3")

# -----------------------------------------------------------------------------
# 3. CAMBODIA EXPORTS (Atlas HS92 4-digit)
# -----------------------------------------------------------------------------
# Harvard Dataverse (the bulk downloads) is offline until ~4 Jan 2027, so the
# data come from the Atlas GraphQL API instead (no key; 120 requests/min).
# The result is cached to CSV, so the API is only called once.
atlas_query <- function(q) {
  r <- POST("https://atlas.hks.harvard.edu/api/graphql",
            body = toJSON(list(query = q), auto_unbox = TRUE),
            content_type_json(), timeout(120))
  stop_for_status(r)
  out <- fromJSON(content(r, as = "text", encoding = "UTF-8"))
  if (!is.null(out$errors)) stop(paste(out$errors$message, collapse = "\n"))
  out$data
}

if (!file.exists(atlas_file)) {
  # HS92 4-digit product IDs -> HS codes
  prods <- atlas_query('{ productHs92(productLevel: 4) { productId code nameEn } }')$productHs92
  # Cambodia = country ID 116 (UN M49)
  cpy <- atlas_query('{ countryProductYear(countryId: 116, productClass: HS92,
                         productLevel: 4, yearMin: 2000, yearMax: 2024) {
                         productId year exportValue } }')$countryProductYear
  cpy %>%
    left_join(prods, by = "productId") %>%
    transmute(hs4 = code, name = nameEn, year, export_value = exportValue) %>%
    write_csv(atlas_file)
}

khm <- read_csv(atlas_file, show_col_types = FALSE, col_types = cols(hs4 = "c")) %>%
  mutate(hs4 = str_pad(hs4, 4, pad = "0")) %>%
  filter(str_detect(hs4, "^[0-9]{4}$")) %>%
  select(hs4, year, export_value)

cat("Atlas years downloaded:", paste(range(khm$year), collapse = "-"), "\n")

# Atlas-style sectors from HS2 chapters (approximation of the Atlas colour groups)
sector_of <- function(hs4) {
  ch <- as.integer(str_sub(hs4, 1, 2))
  case_when(
    ch <= 24              ~ "Agriculture",
    ch <= 27              ~ "Minerals",
    ch <= 40              ~ "Chemicals",
    ch <= 43              ~ "Textiles",   # hides, leather goods (4202 trunks & cases)
    ch <= 49              ~ "Agriculture",# wood, paper
    ch <= 67              ~ "Textiles",
    ch <= 71              ~ "Stone",
    ch <= 83              ~ "Metals",
    ch == 85              ~ "Electronics",
    ch == 84 | ch == 90   ~ "Machinery",
    ch <= 89              ~ "Vehicles",
    TRUE                  ~ "Other"
  )
}

growth_contrib <- function(y0, y1) {
  khm %>%
    filter(year %in% c(y0, y1)) %>%
    pivot_wider(names_from = year, values_from = export_value, names_prefix = "x",
                values_fill = 0) %>%
    rename(x0 = paste0("x", y0), x1 = paste0("x", y1)) %>%
    mutate(contrib = (x1 - x0) / (sum(x1) - sum(x0)) * 100) %>%
    inner_join(hs4_intensity, by = "hs4") %>%
    mutate(sector = sector_of(hs4))
}

g_00_24 <- growth_contrib(2000, 2024)
g_14_24 <- growth_contrib(2014, 2024)

# Coverage check: share of 2024 exports that received an intensity value
cov <- sum(g_00_24$x1) / sum(khm$export_value[khm$year == 2024])
cat(sprintf("Matched share of 2024 export value: %.1f%%\n", cov * 100))

# -----------------------------------------------------------------------------
# 4. FIGURES
# -----------------------------------------------------------------------------
th <- theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        plot.caption = element_text(size = 8, colour = "grey50"),
        panel.grid.minor = element_blank())
src <- "Source: Atlas of Economic Complexity & BEA Input-Output Tables (2017)"

scatter_fig <- function(d, period) {
  ggplot(d, aes(elec_intensity, contrib, size = x1, colour = sector)) +
    geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
    geom_hline(yintercept = 0, colour = "grey60") +
    geom_point(alpha = 0.6) +
    scale_size_area(max_size = 10, guide = "none") +
    labs(title = "Contribution to Export Growth vs Electricity Intensity",
         x = "Electricity Intensity (1 = US economy average)",
         y = "Contribution to Total Export Growth (%)", colour = NULL,
         caption = paste0("Cambodia, ", period, ". Circle size = export value in 2024. ", src)) +
    th
}

p311 <- scatter_fig(g_00_24, "2000-2024")
pA2  <- scatter_fig(g_14_24, "2014-2024")

basket_mean <- with(g_00_24, weighted.mean(elec_intensity, x1))
p312 <- ggplot(g_00_24, aes(elec_intensity, weight = x1 / sum(x1))) +
  geom_density(fill = "#E00025", colour = "#B0001D", alpha = 0.55) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
  labs(title = "Distribution of Exports by Electricity Intensity",
       x = "Electricity Intensity", y = "Density (weighted by export value)",
       caption = paste0("Cambodia, 2024. Export-weighted mean = ", round(basket_mean, 3), ". ", src)) +
  th

# Strategic Bets products (balanced portfolio)
bets <- read_csv(bets_file, show_col_types = FALSE)
bets_col <- names(bets)[map_lgl(bets, ~ mean(str_detect(as.character(.x), "^[0-9]{3,4}$"), na.rm = TRUE) > 0.8)][1]
stopifnot(!is.na(bets_col))
bets <- bets %>%
  transmute(hs4 = str_pad(as.character(.data[[bets_col]]), 4, pad = "0")) %>%
  inner_join(hs4_intensity, by = "hs4")
bets_mean <- mean(bets$elec_intensity)

p51 <- ggplot(bets, aes(elec_intensity)) +
  geom_density(fill = "#3B3B98", colour = "#1E1E6E", alpha = 0.6) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
  labs(title = "Distribution of Potential Products by Electricity Intensity",
       x = "Electricity Intensity", y = "Density",
       caption = paste0("Strategic Bets, balanced portfolio (n = ", nrow(bets),
                        "). Mean = ", round(bets_mean, 3), ". ", src)) +
  th

cat("\n=== 03 Memo checks: electricity intensity ===\n")
check("Matched share of 2024 export value (%)", cov * 100, digits = 1)
check("Export-weighted mean intensity, 2024 basket", basket_mean, memo = "0.46")
check("Mean intensity, Strategic Bets products", bets_mean, memo = "0.87")
check("Ratio Strategic Bets / basket", bets_mean / basket_mean, memo = "almost twice")
gtf_share <- g_00_24 %>%
  filter(substr(hs4, 1, 2) %in% c("61", "62", "64") | hs4 == "4202") %>%
  summarise(contrib = sum(contrib)) %>% pull(contrib)
check("Garments, footwear, travel goods: share of export growth 2000-2024 (%)", gtf_share, memo = "48")
top <- g_00_24 %>% arrange(desc(contrib)) %>% select(hs4, contrib, elec_intensity) %>% head(8)
cat("  Largest contributions to export growth 2000-2024 (HS4, %, intensity):\n")
print(top, n = 8)


ggsave(file.path(out_dir, "fig_3_11_contribution_vs_intensity.png"), p311, width = 10, height = 6, dpi = 300, bg = "white")
ggsave(file.path(out_dir, "fig_3_12_export_density.png"),             p312, width = 9,  height = 5, dpi = 300, bg = "white")
ggsave(file.path(out_dir, "fig_A2_contribution_2014_2024.png"),       pA2,  width = 10, height = 6, dpi = 300, bg = "white")
ggsave(file.path(out_dir, "fig_5_1_strategic_bets_density.png"),      p51,  width = 9,  height = 5, dpi = 300, bg = "white")

# Save the measure itself
write_csv(intensity_ind, file.path(tab_dir, "03_elec_intensity_naics3.csv"))
write_csv(hs4_intensity, file.path(tab_dir, "03_elec_intensity_hs4.csv"))


# --- Figure 1 of the memo: both distributions with their means ----------------
fig1_data <- bind_rows(
  g_00_24 %>% transmute(elec_intensity, w = x1 / sum(x1), group = "2024 exports (export-weighted)"),
  bets    %>% transmute(elec_intensity, w = 1 / n(),      group = "Strategic Bets products")
)
means <- tibble(group = c("2024 exports (export-weighted)", "Strategic Bets products"),
                m = c(basket_mean, bets_mean))

fig1 <- ggplot(fig1_data, aes(elec_intensity, weight = w, fill = group, colour = group)) +
  geom_density(alpha = 0.4) +
  geom_vline(data = means, aes(xintercept = m, colour = group),
             linetype = "dashed", linewidth = 0.8, show.legend = FALSE) +
  geom_text(data = means, aes(x = m, y = Inf, label = sprintf("mean %.2f", m), colour = group),
            vjust = 1.3, hjust = -0.08, size = 3.5, inherit.aes = FALSE, show.legend = FALSE) +
  scale_fill_manual(values = c("#E00025", "#3B3B98")) +
  scale_colour_manual(values = c("#B0001D", "#1E1E6E")) +
  # extra headroom so the mean labels sit above both curves
  scale_y_continuous(expand = expansion(mult = c(0, 0.22))) +
  coord_cartesian(xlim = c(0, 3)) +
  labs(x = "Electricity intensity (1 = US economy average)", y = "Density",
       fill = NULL, colour = NULL) +
  th
# Legend inside the empty upper-right area, so no extra row is needed below the plot
# (ggplot2 >= 3.5 uses legend.position.inside; older versions take coordinates directly)
legend_inside <- if (utils::packageVersion("ggplot2") >= "3.5.0") {
  theme(legend.position = "inside", legend.position.inside = c(0.98, 0.95))
} else {
  theme(legend.position = c(0.98, 0.95))
}
fig1 <- fig1 + legend_inside +
  theme(legend.justification = c(1, 1),
        legend.background = element_rect(fill = "white", colour = NA),
        legend.key.size = unit(0.4, "cm"))

ggsave(file.path(out_dir, "fig1.pdf"), fig1, width = 7, height = 2.6)
ggsave(file.path(out_dir, "fig1.png"), fig1, width = 7, height = 2.6, dpi = 300, bg = "white")