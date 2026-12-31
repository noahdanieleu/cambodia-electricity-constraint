# =============================================================================
# 01_tariffs_peers.R: industrial electricity prices, Cambodia vs peers
#
# Memo: "EDC's standard industrial tariff at medium voltage is 13.7 cents/kWh
#        [...] 1.7 times Vietnam's 8.1 cents and above Thailand (10.8),
#        Morocco (10.8), Sri Lanka (12.8), Bangladesh (9.4) and Laos (8.8)."
#
# Sources: BloombergNEF Climatescope 2025 (peers); Cambodia corrected to the
# EDC administered MV tariffs reported by the Electricity Authority of
# Cambodia (EAC annual reports). Values typed in from the published sources.
# =============================================================================

source(here::here("R", "00_setup.R"))

# USD/MWh. Cambodia industrial/commercial = EDC administered MV tariffs (EAC);
# Cambodia residential/average and all peer values = Climatescope.
elec <- tribble(
  ~country,      ~year, ~industrial, ~commercial, ~average, ~residential,
  "Cambodia",    2019,  147.00, 159.00, 141.42, 118.27,
  "Cambodia",    2020,  137.00, 158.00, 140.54, 117.63,
  "Cambodia",    2021,  137.00, 158.00, 137.64, 117.91,
  "Cambodia",    2022,  137.00, 158.00, 137.47, 117.42,
  "Cambodia",    2023,  137.00, 158.00, 137.27, 116.80,
  "Cambodia",    2024,  137.00, 158.00, 148.99, 117.88,
  "Thailand",    2019,   98.21, 122.03, 114.39, 122.91,
  "Thailand",    2020,   96.75, 121.03, 113.23, 121.90,
  "Thailand",    2021,   93.55, 117.35, 109.70, 118.20,
  "Thailand",    2022,   98.66, 120.38, 113.40, 121.16,
  "Thailand",    2023,  115.97, 137.85, 128.86, 132.75,
  "Thailand",    2024,  107.98, 128.11, 118.75, 120.17,
  "Vietnam",     2019,   77.31, 118.43,  97.22,  95.93,
  "Vietnam",     2020,   77.34, 118.47,  97.26,  95.96,
  "Vietnam",     2021,   78.32, 119.96,  98.48,  97.17,
  "Vietnam",     2022,   76.66, 117.43,  96.40,  95.12,
  "Vietnam",     2023,   83.04, 128.50, 103.02,  97.52,
  "Vietnam",     2024,   81.37, 125.97, 100.98,  95.59,
  "Laos",        2019,   73.97, 116.30,  86.67,  69.75,
  "Laos",        2020,   61.95, 106.88,  77.03,  62.27,
  "Laos",        2021,   64.56, 105.23,  77.54,  62.84,
  "Laos",        2022,   63.34,  71.24,  59.20,  43.04,
  "Laos",        2023,   74.57,  77.95,  62.35,  34.53,
  "Laos",        2024,   88.05,  78.18,  65.82,  31.23,
  "Bangladesh",  2019,   95.46, 122.14,  93.81,  63.83,
  "Bangladesh",  2020,  101.54, 125.80,  99.18,  70.21,
  "Bangladesh",  2021,   98.92, 122.00,  97.83,  72.56,
  "Bangladesh",  2022,   90.01, 111.02,  89.02,  66.03,
  "Bangladesh",  2023,   89.68,  97.74,  83.94,  64.39,
  "Bangladesh",  2024,   94.30, 100.80,  95.51,  91.44,
  "Sri Lanka",   2019,   82.35, 116.50,  86.28,  59.97,
  "Sri Lanka",   2020,   80.07, 113.39,  84.35,  59.57,
  "Sri Lanka",   2021,   73.90, 119.48,  89.50,  75.11,
  "Sri Lanka",   2022,   63.32,  75.24,  64.36,  54.53,
  "Sri Lanka",   2023,  117.95, 141.98, 130.93, 132.85,
  "Sri Lanka",   2024,  128.07, 154.15, 142.15, 144.24,
  # Morocco: closest non-Asian peer in the global clustering (script 06);
  # Climatescope 2025, 2024 values only
  "Morocco",     2024,  107.81, 107.81, 111.16, 117.87
) %>%
  mutate(is_cambodia = country == "Cambodia")

write_csv(elec, file.path(tab_dir, "01_electricity_prices_peers.csv"))

ind_2024 <- elec %>% filter(year == 2024) %>%
  transmute(country, cents = industrial / 10)

cat("\n=== 01 Industrial tariffs, 2024 (US cents/kWh) ===\n")
for (i in seq_len(nrow(ind_2024))) check(ind_2024$country[i], ind_2024$cents[i], digits = 1)
khm <- ind_2024$cents[ind_2024$country == "Cambodia"]
vnm <- ind_2024$cents[ind_2024$country == "Vietnam"]
check("Cambodia / Vietnam", khm / vnm, memo = "1.7x", digits = 2)

# --- Figure: industrial prices over time -------------------------------------
p1 <- elec %>%
  ggplot(aes(year, industrial / 10, colour = country)) +
  geom_line(data = ~ filter(.x, !is_cambodia), linewidth = 0.7, alpha = 0.6) +
  geom_line(data = ~ filter(.x,  is_cambodia), linewidth = 1.4) +
  geom_point(size = 2) +
  scale_colour_manual(values = peer_colors) +
  scale_x_continuous(breaks = 2019:2024) +
  scale_y_continuous(labels = function(x) paste0(x, "\u00a2"), limits = c(0, 20)) +
  labs(title = "Industrial electricity prices, Cambodia vs peers (2019-2024)",
       subtitle = sprintf("Cambodia's 13.7\u00a2/kWh EDC tariff is %.1f\u00d7 Vietnam's in 2024", khm / vnm),
       x = NULL, y = "US cents / kWh", colour = NULL,
       caption = "Source: BloombergNEF Climatescope 2025; Cambodia: EDC administered MV tariff (EAC).") + th
save_fig(p1, "01_industrial_prices_peers")

# --- Figure: 2024 bar ---------------------------------------------------------
p2 <- ind_2024 %>%
  mutate(country = fct_reorder(country, cents)) %>%
  ggplot(aes(country, cents, fill = country == "Cambodia")) +
  geom_col(width = 0.65) +
  geom_text(aes(label = sprintf("%.1f\u00a2", cents)), hjust = -0.15, size = 3.5, fontface = "bold") +
  scale_fill_manual(values = c(`TRUE` = "#E00025", `FALSE` = "#264653"), guide = "none") +
  scale_y_continuous(limits = c(0, 16)) +
  coord_flip() +
  labs(title = "Industrial electricity prices, 2024", x = NULL, y = "US cents / kWh",
       caption = "Source: BloombergNEF Climatescope 2025; Cambodia: EDC tariff (EAC).") + th
save_fig(p2, "01_industrial_prices_2024", w = 8, h = 4.5)

# Note on Climatescope's own Cambodia figures (climatescope_electricity_prices_wide.csv):
# - 2019-2023: its "Industrial" price (158-159 $/MWh) equals EDC's commercial MV
#   tariff, and its "Commercial" price (137-147) equals EDC's industrial MV tariff.
#   The two labels appear to be swapped, so we use the EDC tariffs from the EAC
#   reports for both categories.
# - 2024: its "Industrial" price rises to 179 $/MWh (2.2x Vietnam) although EDC's
#   tariffs did not change; the source of this jump is undocumented.
# Either way, Climatescope's industrial figure is above EDC's 137 $/MWh, so the
# memo's 1.7x is conservative.