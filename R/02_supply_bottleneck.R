# =============================================================================
# 02_supply_bottleneck.R: Cambodia's electricity supply, imports and tariffs
#
# Memo claims produced here (see the MEMO CHECKS block at the end):
#   - industrial tariff 13.7 cents, frozen since 2020 (18.4 cents in 2016)
#   - supply nearly tripled from 2016 to 20 TWh in 2024
#   - Lao hydropower already uses the full 325 MW of the existing link (2024)
#   - coal supplies 51% of domestic generation (2024)
#   - tariff changes vs GDP growth: r = 0.25, p = 0.28
# Note: in 2024 the EAC reclassified the Lao plant's 2,855.69 GWh from imports
# to "EDC generation - Hydro Power Plant from Laos" (2024 report, Annex 2(b),
# p. 77). The import series below adds it back so the years are comparable.
#
# Original header:
# CAMBODIA ELECTRICITY SECTOR — Primary Data from EAC Annual Reports
# 
# v4: All corrections applied - LCOE chart, Don Sahong SPPA tariff revision,
#     ADB solar PPA benchmark, full residential IBT slabs, if_else→case_when.
#
# Source: EAC Annual Reports 2003–2024 + UN Comtrade (HS 2701/2716)
# https://eac.gov.kh/site/annualreport?lang=en
#
# TOPICS:
#   1. Import volumes by partner (+ Lao reclassification correction)
#   2. Domestic generation vs imports
#   3. Import by voltage level — HV vs MV (Annex 2a)
#   4. Import tariffs by partner (Section 4.2)
#   5. EDC consumer tariffs (Chapter 6)
#   6. Domestic generation by source (Annex 2b/2c)
#   7. Coal imports (UN Comtrade)
#   8. Effective dependency framework (three-tier)
#   9. Supply chain control breakdown (expanded with full EDC series)
#  10. Cross-border connection points (HV extracted + MV panel)
#  11. Transmission bottleneck & forced coal substitution (+ LCOE comparison)
# =============================================================================

source(here::here("R", "00_setup.R"))

# --- Paths ---
out_graphs <- file.path(fig_dir, "02_supply")
out_data   <- file.path(tab_dir, "02_supply")
dir.create(out_graphs, recursive = TRUE, showWarnings = FALSE)
dir.create(out_data, recursive = TRUE, showWarnings = FALSE)

# --- Theme & helpers ---
th <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(size = 10, colour = "grey40"),
        plot.caption = element_text(size = 8, colour = "grey50"),
        legend.position = "bottom", panel.grid.minor = element_blank())

cap <- "Source: EAC Annual Reports (2003–2024)"

peer_colors <- c(Cambodia = "#E00025", Vietnam = "#E8722A", Thailand = "#000080",
                 Laos = "#40E0D0", Myanmar = "#90EE90", Bangladesh = "#006400",
                 `Sri Lanka` = "#6B8E23")

partner_colours <- c("Thailand" = "#000080", "Vietnam" = "#E8722A", "Laos" = "#40E0D0")
source_colours  <- c("Coal" = "#264653", "Diesel/HFO" = "#6C584C", "Biomass" = "#A98467",
                     "Hydro" = "#40E0D0", "Solar" = "#E9C46A")

xr <- c(`2003`=3980, `2004`=4016, `2005`=4092, `2006`=4103, `2007`=4056,
        `2008`=4054, `2009`=4139, `2010`=4185, `2011`=4059, `2012`=4033,
        `2013`=4027, `2014`=4038, `2015`=4068, `2016`=4059, `2017`=4050,
        `2018`=4050, `2019`=4070, `2020`=4093, `2021`=4098, `2022`=4102,
        `2023`=4110, `2024`=4100)

# #############################################################################
# TOPIC 1: IMPORT VOLUMES BY PARTNER
#
# NOTE ON 2024 LAO RECLASSIFICATION:
# 2024 EAC report moved ~2,856 GWh from "imports" to "EDC generation"
# ("Buy from Laos" in Annex 2b, p.23). No dispatch control change — the
# contractual chain is: Don Sahong (Mega First) → EDL → EDL-T → EDC.
# Physical Laos flows grew: 2,559 → 2,872 GWh (+12%).
# We carry both official and corrected series.
# #############################################################################

cat("\n===== TOPIC 1: Import Volumes =====\n")

eac_imports <- tribble(
  ~year, ~thailand_gwh, ~vietnam_gwh, ~laos_gwh, ~generation_gwh, ~total_available_gwh,
  2007,     90.31,        77.11,        NA,       1349.32,         1516.73,
  2008,    274.11,       100.14,        NA,       1484.11,         1858.36,
  2009,    324.25,       518.15,        NA,       1234.59,         2077.00,
  2010,    385.28,      1162.03,       5.75,       968.36,         2515.67,
  2011,    430.79,      1392.40,       6.60,      1018.54,         2848.33,
  2012,    535.08,      1560.23,       9.01,      1423.10,         3527.42,
  2013,    579.60,      1691.31,      10.73,      1769.96,         4051.59,
  2014,    523.56,      1265.72,      13.77,      3058.36,         4861.41,
  2015,    307.39,      1200.39,      18.31,      4489.27,         6015.35,
  2016,    335.66,      1177.12,      37.41,      5482.96,         7033.15,
  2017,    290.93,      1094.66,      53.56,      6633.69,         8072.85,
  2018,    409.98,      1090.98,      65.55,      8172.27,         9738.78,
  2019,   1161.21,      1772.21,     129.23,      8675.24,        11737.90,
  2020,    809.78,      1247.02,    1762.84,      8581.11,        12400.75,
  2021,    283.55,       829.96,    2271.55,      9712.76,        13097.81,
  2022,    780.12,      1284.97,    2734.35,     10096.64,        14896.08,
  2023,    132.22,       682.29,    2558.68,     13614.04,        16987.23,
  2024,    731.01,       921.39,      16.59,     18336.33,        20005.32
) %>%
  mutate(
    total_import_gwh = rowSums(across(c(thailand_gwh, vietnam_gwh, laos_gwh)), na.rm = TRUE),
    import_share_pct = total_import_gwh / total_available_gwh * 100,
    laos_corrected_gwh = case_when(year == 2024 ~ laos_gwh + 2855.69, TRUE ~ laos_gwh),
    generation_corrected_gwh = case_when(year == 2024 ~ generation_gwh - 2855.69, TRUE ~ generation_gwh),
    total_import_corrected_gwh = rowSums(
      across(c(thailand_gwh, vietnam_gwh, laos_corrected_gwh)), na.rm = TRUE),
    import_share_corrected_pct = total_import_corrected_gwh / total_available_gwh * 100
  )

eac_long <- eac_imports %>%
  select(year, Thailand = thailand_gwh, Vietnam = vietnam_gwh, Laos = laos_gwh) %>%
  pivot_longer(-year, names_to = "partner", values_to = "gwh") %>%
  mutate(gwh = replace_na(gwh, 0),
         partner = factor(partner, levels = c("Thailand", "Vietnam", "Laos")))

eac_long_corrected <- eac_imports %>%
  select(year, Thailand = thailand_gwh, Vietnam = vietnam_gwh, Laos = laos_corrected_gwh) %>%
  pivot_longer(-year, names_to = "partner", values_to = "gwh") %>%
  mutate(gwh = replace_na(gwh, 0),
         partner = factor(partner, levels = c("Thailand", "Vietnam", "Laos")))

pT1_1 <- eac_long %>%
  ggplot(aes(year, gwh, fill = partner)) +
  geom_area(alpha = 0.85) +
  scale_fill_manual(values = partner_colours) +
  scale_x_continuous(breaks = seq(2007, 2024, 2)) +
  scale_y_continuous(labels = comma_format(suffix = " GWh")) +
  labs(title = "Electricity imports by source (2007–2024)",
       subtitle = "Vietnam dominated through 2019; Laos surged via 500kV (2020–23); collapsed 2024 (reclassified)",
       x = NULL, y = "GWh", fill = "Source", caption = cap) + th

pT1_2 <- eac_imports %>%
  select(year, `Official (EAC)` = import_share_pct,
         `Corrected (Laos reclass.)` = import_share_corrected_pct) %>%
  pivot_longer(-year, names_to = "series", values_to = "pct") %>%
  ggplot(aes(year, pct, colour = series, linetype = series)) +
  geom_line(linewidth = 1.1) + geom_point(size = 2) +
  scale_colour_manual(values = c("Official (EAC)" = "#E00025",
                                 "Corrected (Laos reclass.)" = "#264653")) +
  scale_linetype_manual(values = c("Official (EAC)" = "solid",
                                   "Corrected (Laos reclass.)" = "dashed")) +
  annotate("segment", x = 2023.5, xend = 2023.5, y = 0, yend = 65,
           colour = "grey70", linetype = "dotted") +
  annotate("text", x = 2023.7, y = 62, label = "Reclassification",
           size = 2.5, colour = "grey50", hjust = 0) +
  scale_x_continuous(breaks = seq(2007, 2024, 2)) +
  scale_y_continuous(labels = percent_format(scale = 1), limits = c(0, 70)) +
  labs(title = "Import dependence: official vs corrected (2007–2024)",
       subtitle = "Official 2024: 8% — corrected for Laos reclassification: 22%",
       x = NULL, y = "Import share of total supply",
       colour = NULL, linetype = NULL, caption = cap) + th

pT1_3 <- eac_long %>%
  group_by(year) %>% mutate(share = gwh / sum(gwh) * 100) %>% ungroup() %>%
  ggplot(aes(factor(year), share, fill = partner)) +
  geom_col(width = 0.75) +
  scale_fill_manual(values = partner_colours) +
  scale_y_continuous(labels = percent_format(scale = 1)) +
  labs(title = "Import source mix (2007–2024)",
       subtitle = "Vietnam → Laos rotation (2020–23); reversal in 2024 (reclassification)",
       x = NULL, y = "Share of imports", fill = "Source", caption = cap) +
  th + theme(panel.grid.major.x = element_blank(),
             axis.text.x = element_text(angle = 45, hjust = 1, size = 9))

pT1_4 <- eac_long_corrected %>%
  ggplot(aes(year, gwh, fill = partner)) +
  geom_area(alpha = 0.85) +
  scale_fill_manual(values = partner_colours) +
  scale_x_continuous(breaks = seq(2007, 2024, 2)) +
  scale_y_continuous(labels = comma_format(suffix = " GWh")) +
  labs(title = "Electricity imports by source, corrected (2007–2024)",
       subtitle = "Physical Laos flows grew: 2,559 GWh (2023) → 2,872 GWh (2024, +12%)",
       x = NULL, y = "GWh", fill = "Source",
       caption = paste(cap, "— 2024 corrected per Annex 2(b) 'Buy from Laos'")) + th

print(pT1_1); print(pT1_2); print(pT1_3); print(pT1_4)

# #############################################################################
# TOPIC 2: GENERATION VS IMPORTS
# #############################################################################

cat("\n===== TOPIC 2: Generation vs Imports =====\n")

gen_import <- eac_imports %>%
  select(year, `Domestic generation` = generation_gwh, `Imports` = total_import_gwh) %>%
  pivot_longer(-year, names_to = "source", values_to = "gwh") %>%
  mutate(source = factor(source, levels = c("Imports", "Domestic generation")))

pT2_1 <- gen_import %>%
  ggplot(aes(year, gwh / 1000, fill = source)) +
  geom_area(alpha = 0.8) +
  scale_fill_manual(values = c("Domestic generation" = "#264653", "Imports" = "#E00025")) +
  scale_x_continuous(breaks = seq(2007, 2024, 2)) +
  scale_y_continuous(labels = comma_format(suffix = " TWh")) +
  labs(title = "Total supply: domestic generation vs imports (2007–2024)",
       subtitle = "1.5 → 20 TWh; domestic capacity caught up — but 'domestic' includes imported coal",
       x = NULL, y = "TWh", fill = NULL, caption = cap) + th

pT2_2 <- eac_imports %>%
  mutate(gen_growth = (generation_gwh / lag(generation_gwh) - 1) * 100,
         supply_growth = (total_available_gwh / lag(total_available_gwh) - 1) * 100) %>%
  filter(!is.na(gen_growth)) %>%
  select(year, `Generation growth` = gen_growth, `Total supply growth` = supply_growth) %>%
  pivot_longer(-year, names_to = "metric", values_to = "pct") %>%
  ggplot(aes(year, pct, colour = metric)) +
  geom_line(linewidth = 0.9) + geom_point(size = 2) +
  geom_hline(yintercept = 0, colour = "grey70") +
  scale_colour_manual(values = c("Generation growth" = "#264653", "Total supply growth" = "#E00025")) +
  scale_x_continuous(breaks = seq(2008, 2024, 2)) +
  scale_y_continuous(labels = percent_format(scale = 1)) +
  labs(title = "Annual growth: domestic generation vs total supply (2008–2024)",
       x = NULL, y = "YoY growth (%)", colour = NULL, caption = cap) + th

print(pT2_1); print(pT2_2)

# #############################################################################
# TOPIC 3: IMPORT BY VOLTAGE LEVEL (HV vs MV)
# #############################################################################

cat("\n===== TOPIC 3: HV vs MV =====\n")

hv_mv <- tribble(
  ~year, ~vietnam_hv, ~vietnam_mv, ~thailand_hv, ~thailand_mv, ~laos_hv, ~laos_mv,
  2012,  1219.52,     340.71,       392.11,       142.97,       NA,        9.01,
  2013,  1329.12,     362.19,       416.97,       162.62,       NA,       10.73,
  2014,   878.53,     387.19,       350.07,       173.48,       NA,       13.77,
  2015,   803.51,     396.88,       138.64,       168.75,       NA,       18.31,
  2016,   737.13,     439.99,       146.89,       188.77,       NA,       37.41,
  2017,   709.51,     385.15,        86.80,       204.13,       NA,       53.56,
  2018,   727.74,     363.24,       211.75,       198.23,       NA,       65.55,
  2019,  1311.12,     461.09,       942.01,       219.21,      111.16,    18.07,
  2020,   895.90,     351.12,       610.10,       199.68,     1758.80,     4.05,
  2021,   575.84,     254.11,        77.34,       206.21,     2268.03,     3.52,
  2022,   962.12,     322.85,       566.53,       213.59,     2730.16,     4.19,
  2023,   380.97,     301.33,         7.02,       125.20,     2554.47,     4.21,
  2024,   586.41,     334.98,       602.82,       128.19,        7.55,     9.04
)

hv_mv_long <- hv_mv %>%
  pivot_longer(-year, names_to = "source_voltage", values_to = "gwh") %>%
  filter(!is.na(gwh)) %>%
  separate(source_voltage, into = c("partner", "voltage"), sep = "_") %>%
  mutate(partner = str_to_title(partner), voltage = toupper(voltage))

hv_mv_agg <- hv_mv_long %>%
  group_by(year, voltage) %>%
  summarise(gwh = sum(gwh, na.rm = TRUE), .groups = "drop")

pT3_1 <- hv_mv_agg %>%
  ggplot(aes(year, gwh, fill = voltage)) +
  geom_area(alpha = 0.8) +
  scale_fill_manual(values = c("HV" = "#264653", "MV" = "#E9C46A"),
                    labels = c("HV" = "High voltage (115–500kV)", "MV" = "Medium voltage (22–35kV)")) +
  scale_x_continuous(breaks = seq(2012, 2024, 2)) +
  scale_y_continuous(labels = comma_format(suffix = " GWh")) +
  labs(title = "Imports by voltage level (2012–2024)",
       subtitle = "MV border trade → HV grid interconnections; Laos 500kV dominates from 2020",
       x = NULL, y = "GWh", fill = NULL, caption = paste(cap, "— Annex 2(a)")) + th

hv_share <- hv_mv_agg %>%
  pivot_wider(names_from = voltage, values_from = gwh) %>%
  mutate(hv_share = HV / (HV + MV) * 100)

pT3_2 <- hv_share %>%
  ggplot(aes(year, hv_share)) +
  geom_line(colour = "#264653", linewidth = 1.2) +
  geom_point(colour = "#264653", size = 2.5) +
  geom_text(aes(label = paste0(round(hv_share, 0), "%")), vjust = -1, size = 2.8, fontface = "bold") +
  scale_x_continuous(breaks = seq(2012, 2024, 2)) +
  scale_y_continuous(labels = percent_format(scale = 1), limits = c(0, 100)) +
  labs(title = "HV share of imports (2012–2024)",
       subtitle = "Grid modernization: 74% → 96%",
       x = NULL, y = "HV share (%)", caption = paste(cap, "— Annex 2(a)")) + th

print(pT3_1); print(pT3_2)

# #############################################################################
# TOPIC 4: IMPORT TARIFFS
# #############################################################################

cat("\n===== TOPIC 4: Import Tariffs =====\n")

import_tariffs <- tribble(
  ~year, ~partner, ~voltage, ~cents_kwh, ~note,
  2003, "Vietnam", "MV", 6.90, "Fixed 6.9c (2003–mid 2012)",
  2004, "Vietnam", "MV", 6.90, "",
  2005, "Vietnam", "MV", 6.90, "",
  2006, "Vietnam", "MV", 6.90, "",
  2007, "Vietnam", "MV", 6.90, "",
  2008, "Vietnam", "MV", 6.90, "",
  2009, "Vietnam", "MV", 6.90, "",
  2009, "Vietnam", "HV", 6.22, "230kV Takeo avg",
  2010, "Vietnam", "MV", 6.90, "",
  2010, "Vietnam", "HV", 5.98, "230kV avg",
  2010, "Laos",    "MV", 7.02, "",
  2011, "Vietnam", "MV", 6.90, "",
  2011, "Vietnam", "HV", 6.01, "",
  2011, "Laos",    "MV", 7.02, "",
  2012, "Vietnam", "MV", 8.35, "Increased mid-2012",
  2012, "Laos",    "MV", 7.02, "",
  2013, "Vietnam", "MV", 9.21, "",
  2013, "Laos",    "MV", 7.02, "",
  2020, "Laos",    "HV", 7.30, "EDL→EDC resale price (Vientiane Times / Construction & Property News)",
  2025, "Laos",    "HV", 6.00, "Revised SPPA: 6.0¢ from Jan 2025, rising to 6.2¢ (Mega First/Bursa Malaysia, Dec 2024)"
)

pT4_1 <- import_tariffs %>%
  mutate(label = paste(partner, voltage)) %>%
  ggplot(aes(year, cents_kwh, colour = label, shape = label)) +
  geom_line(linewidth = 0.9) + geom_point(size = 3) +
  scale_colour_manual(values = c("Vietnam MV" = "#E8722A", "Vietnam HV" = "#D4A017",
                                 "Laos MV" = "#40E0D0", "Laos HV" = "#2A9D8F")) +
  scale_shape_manual(values = c("Vietnam MV" = 16, "Vietnam HV" = 17,
                                "Laos MV" = 15, "Laos HV" = 18)) +
  scale_x_continuous(breaks = seq(2003, 2025, 2)) +
  scale_y_continuous(limits = c(0, 12), labels = function(x) paste0(x, "¢")) +
  labs(title = "Import tariffs by partner and voltage (2003–2025)",
       subtitle = "Vietnam MV: 6.9¢ for a decade → 9.2¢; Laos HV: 7.3¢ (2020) → 6.0¢ (2025 SPPA revision)",
       x = NULL, y = "US cents / kWh", colour = NULL, shape = NULL,
       caption = paste(cap, "— Section 4.2; Laos HV from Vientiane Times + Mega First Bursa filings")) + th

print(pT4_1)



# #############################################################################
# TOPIC 5: CONSUMER TARIFFS
# #############################################################################

cat("\n===== TOPIC 5: Consumer Tariffs =====\n")

edc_tariffs <- tribble(
  ~year, ~res_low_riel, ~res_mid1_riel, ~res_mid2_riel, ~res_high_riel, ~ind_mv_usd, ~comm_mv_usd,
  ~ind_lv_riel, ~lifeline_riel, ~agri_night_riel,
  2003, 350, NA, NA, 650, NA, NA, 600, NA, NA,
  2004, 350, NA, NA, 650, NA, NA, 600, NA, NA,
  2005, 350, NA, NA, 650, NA, NA, 600, NA, NA,
  2006, 390, NA, NA, 720, NA, NA, NA, NA, NA,
  2007, 390, NA, NA, 720, NA, NA, NA, NA, NA,
  2008, 390, NA, NA, 720, NA, NA, NA, NA, NA,
  2009, 390, NA, NA, 720, NA, NA, NA, NA, NA,
  2010, 610, NA, NA, 720, NA, NA, NA, NA, NA,
  2011, 610, NA, NA, 720, NA, NA, NA, NA, NA,
  2012, 610, NA, NA, 720, NA, NA, NA, NA, NA,
  2013, 610, NA, NA, 720, NA, NA, NA, NA, NA,
  2014, 610, NA, NA, 720, NA, NA, NA, NA, NA,
  2015, 610, NA, NA, 720, NA, NA, NA, NA, NA,
  2016, 480, 480, 610, 780, 0.1840, 0.1840, 780, 480, 480,
  2017, 480, 480, 610, 770, 0.1790, NA, 770, 480, 480,
  2018, 480, 480, 610, 750, 0.1786, NA, 750, 480, 480,
  2019, 380, 480, 610, 740, 0.1470, 0.1590, 740, 380, 480,
  2020, 380, 480, 610, 730, 0.1370, 0.1580, 730, 380, 480,
  2021, 380, 480, 610, 730, 0.1370, 0.1580, 730, 380, 480,
  2022, 380, 480, 610, 730, 0.1370, 0.1580, 730, 380, 480,
  2023, 380, 480, 610, 730, 0.1370, 0.1580, 730, 380, 480,
  2024, 380, 480, 610, 730, 0.1370, 0.1580, 730, 380, 480
) %>%
  mutate(res_low_usd  = res_low_riel / xr[as.character(year)],
         res_high_usd = res_high_riel / xr[as.character(year)])

pT5_1 <- edc_tariffs %>%
  select(year,
         `≤10 kWh/month (lifeline)` = res_low_riel,
         `11–50 kWh/month` = res_mid1_riel,
         `51–200 kWh/month` = res_mid2_riel,
         `>200 kWh/month` = res_high_riel) %>%
  pivot_longer(-year, names_to = "slab", values_to = "riel") %>%
  filter(!is.na(riel)) %>%
  mutate(slab = factor(slab, levels = c(
    "≤10 kWh/month (lifeline)", "11–50 kWh/month",
    "51–200 kWh/month", ">200 kWh/month"
  ))) %>%
  ggplot(aes(year, riel, colour = slab)) +
  geom_step(linewidth = 1) + geom_point(size = 2) +
  scale_colour_manual(values = c(
    "≤10 kWh/month (lifeline)" = "#40E0D0",
    "11–50 kWh/month" = "#E9C46A",
    "51–200 kWh/month" = "#E8722A",
    ">200 kWh/month" = "#E00025"
  )) +
  scale_x_continuous(breaks = seq(2003, 2024, 3)) +
  scale_y_continuous(labels = comma_format(suffix = " R")) +
  labs(title = "EDC residential tariffs by consumption block (2003–2024, Riel/kWh)",
       subtitle = "IBT structure from 2016; lifeline cut to 380R (2019); all slabs frozen since 2020",
       x = NULL, y = "Riel / kWh", colour = NULL, caption = cap) + th

pT5_2 <- edc_tariffs %>%
  mutate(res_low_usd = res_low_riel / xr[as.character(year)],
         res_high_usd = res_high_riel / xr[as.character(year)]) %>%
  select(year, `Residential (≤10 kWh)` = res_low_usd, `Residential (>200 kWh)` = res_high_usd,
         `Industrial MV` = ind_mv_usd, `Commercial MV` = comm_mv_usd) %>%
  pivot_longer(-year, names_to = "cat", values_to = "usd") %>%
  filter(!is.na(usd)) %>%
  ggplot(aes(year, usd * 100, colour = cat)) +
  geom_step(linewidth = 0.9) + geom_point(size = 1.5) +
  scale_colour_manual(values = c("Industrial MV" = "#E00025", "Commercial MV" = "#000080",
                                 "Residential (≤10 kWh)" = "#40E0D0", "Residential (>200 kWh)" = "#E8722A")) +
  scale_x_continuous(breaks = seq(2003, 2024, 3)) +
  scale_y_continuous(labels = function(x) paste0(x, "¢")) +
  labs(title = "EDC tariffs by type (2003–2024, USD cents/kWh)",
       x = NULL, y = "US cents / kWh", colour = NULL,
       caption = paste0(cap, "\nNote: Industrial/commercial MV tariffs available from 2016 only. ",
                        "Pre-2016, EAC reports used a cost-pass-through formula\n",
                        "(avg. procurement cost + 2.0–3.6¢ markup) rather than fixed administered rates; ",
                        "the 2014 TOU midpoint was ~15–16¢.")) + th

# --- T5.3: Average residential cost curve by monthly consumption ---
# Shows how the IBT structure affects average cost at different usage levels

calc_avg_cost <- function(kwh, slabs, rates) {
  # slabs = upper bounds of each block (last is Inf)
  # rates = Riel/kWh for each block
  total_cost <- 0
  remaining <- kwh
  prev <- 0
  for (i in seq_along(slabs)) {
    block <- min(remaining, slabs[i] - prev)
    if (block <= 0) break
    total_cost <- total_cost + block * rates[i]
    remaining <- remaining - block
    prev <- slabs[i]
  }
  total_cost / kwh
}

kwh_seq <- seq(1, 600, by = 1)

avg_cost_2024 <- tibble(
  kwh = kwh_seq,
  avg_riel = map_dbl(kwh_seq, ~ calc_avg_cost(.x,
                                              slabs = c(10, 50, 200, Inf), rates = c(380, 480, 610, 730))),
  year = "2024"
)

avg_cost_2016 <- tibble(
  kwh = kwh_seq,
  avg_riel = map_dbl(kwh_seq, ~ calc_avg_cost(.x,
                                              slabs = c(10, 50, 200, Inf), rates = c(480, 480, 610, 780))),
  year = "2016"
)

avg_cost <- bind_rows(avg_cost_2024, avg_cost_2016) %>%
  mutate(avg_usd_cents = avg_riel / 4100 * 100)  # approx 2024 XR

# Typical consumption benchmarks
benchmarks <- tribble(
  ~label, ~kwh,
  "Fan + lights\n(~30 kWh)", 30,
  "Fridge + fan\n(~80 kWh)", 80,
  "AC household\n(~250 kWh)", 250,
  "Heavy AC\n(~450 kWh)", 450
)

pT5_3 <- avg_cost %>%
  ggplot(aes(kwh, avg_riel, colour = year)) +
  geom_line(linewidth = 1.1) +
  # Block boundary markers
  geom_vline(xintercept = c(10, 50, 200), linetype = "dotted", colour = "grey70", linewidth = 0.4) +
  annotate("text", x = c(10, 50, 200), y = 750,
           label = c("10", "50", "200"), size = 2.3, colour = "grey50") +
  # Benchmark annotations
  geom_point(data = benchmarks %>% mutate(
    avg_riel = map_dbl(kwh, ~ calc_avg_cost(.x,
                                            slabs = c(10, 50, 200, Inf), rates = c(380, 480, 610, 730))),
    year = "2024"),
    size = 3, shape = 21, fill = "white", colour = "#E00025") +
  geom_text_repel(data = benchmarks %>% mutate(
    avg_riel = map_dbl(kwh, ~ calc_avg_cost(.x,
                                            slabs = c(10, 50, 200, Inf), rates = c(380, 480, 610, 730))),
    year = "2024"),
    aes(label = label), size = 2.5, lineheight = 0.85, fontface = "bold",
    colour = "#E00025", nudge_y = 30, segment.size = 0.3,
    segment.colour = "grey60", seed = 42, show.legend = FALSE) +
  scale_colour_manual(values = c("2024" = "#E00025", "2016" = "#E8722A")) +
  scale_x_continuous(breaks = seq(0, 600, 100)) +
  scale_y_continuous(labels = comma_format(suffix = " R"), limits = c(350, 780)) +
  labs(title = "Average residential electricity cost by monthly consumption (Riel/kWh)",
       subtitle = paste0(
         "IBT structure means the poor pay ~380R; AC households converge toward 700R\n",
         "2019 lifeline cut (480→380R for ≤10 kWh) barely visible at higher consumption"
       ),
       x = "Monthly consumption (kWh)", y = "Average cost (Riel / kWh)",
       colour = "Tariff year", caption = cap) +
  th

print(pT5_1); print(pT5_2); print(pT5_3)

# --- T5.4: Movements in Movements — electricity tariff vs GDP growth ---
# GDP growth from WDI (wdi_ny_gdp_mktp_kd_zg)
gdp_growth <- tribble(
  ~year, ~gdp_growth,
  2003,  8.5, 2004, 10.3, 2005, 13.3, 2006, 10.8, 2007, 10.2,
  2008,  6.7, 2009,  0.1, 2010,  6.0, 2011,  7.1, 2012,  7.3,
  2013,  7.4, 2014,  7.1, 2015,  7.0, 2016,  6.9, 2017,  7.0,
  2018,  7.5, 2019,  7.1, 2020, -3.1, 2021,  3.0, 2022,  5.2,
  2023,  5.6, 2024,  5.3
)

# Extended industrial MV tariff series (estimated pre-2016)
# 2003–2005: Industrial LV = 600 Riel (~15¢); MV similar in diesel era
# 2006–2009: Tariff adjusted upward (diesel costs high, Vietnam imports beginning)
# 2010–2013: Vietnam 230kV + hydro → procurement costs falling; formula = avg cost + 2.0¢
# 2014–2015: EAC 2014 report TOU table: MV at grid substation 13.9¢/9.5¢ → weighted ~12.5¢;
#            sub-transmission 17.9¢/14.0¢ → ~16.5¢; system average ~15¢
# 2016+: Fixed administered rate from EAC reports
ind_tariff_extended <- tribble(
  ~year, ~ind_usd_cents, ~source,
  2003, 15.0, "Estimate: industrial LV = 600R (~15¢); MV similar (diesel era)",
  2004, 15.0, "Estimate",
  2005, 15.0, "Estimate",
  2006, 17.6, "Estimate: tariff adjusted upward (residential rose 390→720R)",
  2007, 17.6, "Estimate",
  2008, 17.6, "Estimate",
  2009, 17.6, "Estimate: diesel costs high; Vietnam HV just starting",
  2010, 15.0, "Estimate: Vietnam 230kV online, hydro ramp-up; formula = cost + 2.0¢",
  2011, 15.0, "Estimate",
  2012, 15.0, "Estimate",
  2013, 15.0, "Estimate: procurement cost ~12¢ + 2.0¢ MV markup + losses",
  2014, 15.0, "EAC 2014 TOU table: weighted avg across connection types",
  2015, 15.0, "Estimate: similar to 2014",
  2016, 18.4, "EAC report",
  2017, 17.9, "EAC report",
  2018, 17.86, "EAC report",
  2019, 14.7, "EAC report",
  2020, 13.7, "EAC report",
  2021, 13.7, "EAC report",
  2022, 13.7, "EAC report",
  2023, 13.7, "EAC report",
  2024, 13.7, "EAC report"
)

# Build panel with extended series
tariff_growth <- ind_tariff_extended %>%
  left_join(gdp_growth, by = "year") %>%
  left_join(
    edc_tariffs %>%
      mutate(res_high_usd_cents = res_high_riel / xr[as.character(year)] * 100) %>%
      select(year, res_high_usd_cents),
    by = "year"
  ) %>%
  mutate(
    d_ind_tariff = (ind_usd_cents / lag(ind_usd_cents) - 1) * 100,
    d_res_tariff = (res_high_usd_cents / lag(res_high_usd_cents) - 1) * 100,
    is_eac = str_detect(source, "EAC report")
  )

# T5.4a: Scatter — residential tariff change vs GDP growth (longest series)
t_growth_res <- tariff_growth %>% filter(!is.na(d_res_tariff), !is.na(gdp_growth))

if (nrow(t_growth_res) >= 5) {
  ct_res <- cor.test(t_growth_res$gdp_growth, t_growth_res$d_res_tariff)
  cl_res <- sprintf("r = %.2f, p = %.3f, n = %d", ct_res$estimate, ct_res$p.value, nrow(t_growth_res))
  
  pT5_4a <- ggplot(t_growth_res, aes(x = d_res_tariff, y = gdp_growth)) +
    geom_smooth(method = "lm", se = TRUE, colour = "grey70",
                fill = "grey90", alpha = 0.3, linetype = "dashed") +
    geom_point(colour = "#E00025", size = 3, alpha = 0.7) +
    geom_text_repel(aes(label = year), size = 3.5, colour = "#264653",
                    fontface = "bold", max.overlaps = 15, segment.color = "grey70",
                    seed = 42) +
    geom_vline(xintercept = 0, linetype = "dotted", colour = "grey50") +
    geom_hline(yintercept = 0, linetype = "dotted", colour = "grey50") +
    annotate("text", x = min(t_growth_res$d_res_tariff, na.rm = TRUE),
             y = max(t_growth_res$gdp_growth, na.rm = TRUE),
             label = cl_res, hjust = 0, vjust = 1, size = 4,
             fontface = "bold", colour = "#264653") +
    labs(title = "Movements in Movements: Residential Tariff Change vs GDP Growth",
         subtitle = "Negative slope = cheaper electricity → higher growth (constraint signal)",
         x = "YoY change in residential tariff (%, >200 kWh slab, USD)",
         y = "GDP growth (%)",
         caption = paste(cap, "+ WDI GDP growth")) + th
  
  print(pT5_4a)
}

# T5.4b: Dual-axis — extended industrial tariff + GDP growth
t_4b <- tariff_growth %>% filter(!is.na(gdp_growth))
ind_rng <- range(ind_tariff_extended$ind_usd_cents)
gr_rng  <- range(t_4b$gdp_growth)

pT5_4b <- ggplot(t_4b, aes(x = year)) +
  geom_line(aes(y = ind_usd_cents, colour = "Industrial MV tariff (¢/kWh)"),
            linewidth = 1.2) +
  geom_point(aes(y = ind_usd_cents, shape = is_eac), colour = "#E00025", size = 2.5) +
  geom_line(aes(y = scales::rescale(gdp_growth, to = ind_rng, from = gr_rng),
                colour = "GDP growth (%)"),
            linewidth = 1.1, linetype = "longdash") +
  scale_y_continuous(
    name = "Industrial MV tariff (US cents / kWh)",
    labels = function(x) paste0(x, "¢"),
    sec.axis = sec_axis(~ scales::rescale(., from = ind_rng, to = gr_rng),
                        name = "GDP growth (%)")
  ) +
  scale_colour_manual(values = c("Industrial MV tariff (¢/kWh)" = "#E00025",
                                 "GDP growth (%)" = "#264653")) +
  scale_shape_manual(values = c("TRUE" = 16, "FALSE" = 1),
                     labels = c("TRUE" = "EAC report", "FALSE" = "Estimated"),
                     name = "Tariff source") +
  scale_x_continuous(breaks = seq(2003, 2024, 3)) +
  labs(title = "Industrial Electricity Tariff and GDP Growth (2003–2024)",
       subtitle = paste0(
         "Open dots = estimated pre-2016 (cost-pass-through formula era); ",
         "filled = EAC administered rates\n",
         "Diesel era (~17.6¢) → hydro/coal era (~15¢) → 2019 cut (14.7¢) → frozen at 13.7¢"
       ),
       x = NULL, colour = NULL,
       caption = paste0(cap, " + WDI GDP growth. Pre-2016 industrial rates estimated from EAC tariff formulas and TOU tables.")) + th

print(pT5_4b)

# T5.4c: Scatter — industrial tariff change vs GDP growth (extended)
t_growth_ind <- tariff_growth %>% filter(!is.na(d_ind_tariff), !is.na(gdp_growth))

if (nrow(t_growth_ind) >= 5) {
  ct_ind <- cor.test(t_growth_ind$gdp_growth, t_growth_ind$d_ind_tariff)
  cl_ind <- sprintf("r = %.2f, p = %.3f, n = %d", ct_ind$estimate, ct_ind$p.value, nrow(t_growth_ind))
  
  pT5_4c <- ggplot(t_growth_ind, aes(x = d_ind_tariff, y = gdp_growth)) +
    geom_smooth(method = "lm", se = TRUE, colour = "grey70",
                fill = "grey90", alpha = 0.3, linetype = "dashed") +
    geom_point(aes(shape = is_eac), colour = "#E00025", size = 3, alpha = 0.7) +
    geom_text_repel(aes(label = year), size = 3.5, colour = "#264653",
                    fontface = "bold", max.overlaps = 15, segment.color = "grey70",
                    seed = 42) +
    geom_vline(xintercept = 0, linetype = "dotted", colour = "grey50") +
    geom_hline(yintercept = 0, linetype = "dotted", colour = "grey50") +
    scale_shape_manual(values = c("TRUE" = 16, "FALSE" = 1),
                       labels = c("TRUE" = "EAC report", "FALSE" = "Estimated"),
                       name = "Tariff source") +
    annotate("text", x = min(t_growth_ind$d_ind_tariff, na.rm = TRUE),
             y = max(t_growth_ind$gdp_growth, na.rm = TRUE),
             label = cl_ind, hjust = 0, vjust = 1, size = 4,
             fontface = "bold", colour = "#264653") +
    labs(title = "Movements in Movements: Industrial Tariff Change vs GDP Growth (2004–2024)",
         subtitle = "Open dots = estimated pre-2016 rates. Negative slope = constraint signal",
         x = "YoY change in industrial MV tariff (%)",
         y = "GDP growth (%)",
         caption = paste0(cap, " + WDI. Pre-2016 rates estimated from EAC tariff formulas.")) + th
  
  print(pT5_4c)
}

# #############################################################################
# TOPIC 6: GENERATION BY SOURCE
# #############################################################################

cat("\n===== TOPIC 6: Generation by Source =====\n")

gen_by_source <- tribble(
  ~year, ~hydro_gwh, ~diesel_hfo_gwh, ~coal_gwh, ~biomass_gwh, ~solar_gwh,
  2003,    40.51,       567.42,          NA,         NA,           NA,
  2004,    28.42,       648.84,          NA,         NA,           NA,
  2005,    43.54,       807.33,          NA,        0.12,          NA,
  2006,    50.61,      1034.82,          NA,        1.68,          NA,
  2007,    49.71,      1294.36,          NA,        5.25,          NA,
  2008,    46.28,      1409.94,        23.36,       4.53,          NA,
  2009,    47.43,      1152.65,        28.03,       6.49,          NA,
  2010,    31.73,       898.73,        32.08,       5.82,          NA,
  2011,    51.52,       908.61,        46.50,      11.91,          NA,
  2012,   517.37,       856.56,        37.42,      11.75,          NA,
  2013,  1015.54,       578.99,       168.75,       6.68,          NA,
  2014,  1851.60,       326.97,       863.02,      16.79,          NA,
  2015,  2159.64,       163.66,      2127.82,      38.15,          NA,
  2016,  2567.96,       478.33,      2394.22,      42.44,          NA,
  2017,  2711.14,       289.67,      3569.01,      59.24,        4.63,
  2018,  4737.01,       299.31,      3056.56,      63.63,       15.75,
  2019,  4025.34,       731.85,      3734.01,      90.69,       93.36,
  2020,  3860.03,       446.91,      3918.87,      65.54,      289.76,
  2021,  5043.94,       553.64,      3455.60,      49.63,      609.96,
  2022,  5898.32,       345.99,      3144.39,      12.42,      695.52,
  2023,  4840.10,        53.71,      7822.60,      74.63,      822.99,
  2024,  7227.83,       533.00,      9428.14,      77.35,     1070.02
) %>%
  mutate(total_gen = rowSums(across(c(hydro_gwh, diesel_hfo_gwh, coal_gwh, biomass_gwh, solar_gwh)), na.rm = TRUE))

gen_source_long <- gen_by_source %>%
  select(year, Hydro = hydro_gwh, `Diesel/HFO` = diesel_hfo_gwh,
         Coal = coal_gwh, Biomass = biomass_gwh, Solar = solar_gwh) %>%
  pivot_longer(-year, names_to = "source", values_to = "gwh") %>%
  mutate(gwh = replace_na(gwh, 0),
         source = factor(source, levels = c("Coal", "Diesel/HFO", "Biomass", "Hydro", "Solar")))

pT6_1 <- gen_source_long %>%
  ggplot(aes(year, gwh / 1000, fill = source)) +
  geom_area(alpha = 0.85) +
  scale_fill_manual(values = source_colours) +
  scale_x_continuous(breaks = seq(2003, 2024, 3)) +
  scale_y_continuous(labels = comma_format(suffix = " TWh")) +
  labs(title = "Domestic generation by source (2003–2024)",
       subtitle = "Coal: 0 → 9.4 TWh (51% in 2024); all coal is imported — 91% from Indonesia (2024)",
       x = NULL, y = "TWh", fill = "Source", caption = paste(cap, "— Annex 2(b/c); coal origin: UN Comtrade HS 2701")) + th

pT6_2 <- gen_source_long %>%
  group_by(year) %>% mutate(share = gwh / sum(gwh) * 100) %>% ungroup() %>%
  ggplot(aes(year, share, fill = source)) +
  geom_area(alpha = 0.85) +
  scale_fill_manual(values = source_colours) +
  scale_x_continuous(breaks = seq(2003, 2024, 3)) +
  scale_y_continuous(labels = percent_format(scale = 1)) +
  labs(title = "Generation mix (2003–2024)",
       subtitle = "Diesel → hydro+coal → coal dominant; 'domestic' coal = imported Indonesian coal",
       x = NULL, y = "Share", fill = "Source", caption = paste(cap, "— Annex 2(b/c)")) + th

pT6_3 <- gen_by_source %>%
  filter(year >= 2008) %>%
  select(year, Hydro = hydro_gwh, Coal = coal_gwh) %>%
  pivot_longer(-year, names_to = "source", values_to = "gwh") %>%
  mutate(gwh = replace_na(gwh, 0)) %>%
  ggplot(aes(year, gwh / 1000, colour = source)) +
  geom_line(linewidth = 1.2) + geom_point(size = 2) +
  scale_colour_manual(values = c("Hydro" = "#40E0D0", "Coal" = "#264653")) +
  scale_x_continuous(breaks = seq(2008, 2024, 2)) +
  scale_y_continuous(labels = comma_format(suffix = " TWh")) +
  labs(title = "Coal vs Hydro (2008–2024)",
       subtitle = "Coal overtook hydro in 2023; both depend on imports (coal from Indonesia, hydro from Laos)",
       x = NULL, y = "TWh", colour = NULL, caption = paste(cap, "— Annex 2(b/c)")) + th

installed_cap <- tribble(
  ~year, ~hydro_mw, ~coal_mw, ~solar_mw, ~diesel_mw,
  2003,    12.0,      NA,       NA,       175.0,
  2004,    13.0,      NA,       NA,       176.8,
  2005,    13.0,      NA,       NA,       200.3,
  2006,    13.0,      NA,       NA,       269.1,
  2007,    13.0,      NA,       NA,       283.6,
  2008,    13.4,      13.0,     NA,       353.1,
  2009,    13.4,      13.0,     NA,       327.7,
  2010,    13.4,      13.0,     NA,       335.3,
  2011,   207.1,      13.0,     NA,       342.5,
  2012,   225.4,      13.0,     NA,       321.0,
  2013,   413.6,      13.0,     NA,       319.6,
  2014,   929.4,     268.0,     NA,       291.3,
  2015,   929.7,     403.0,     NA,       304.6,
  2016,   929.7,     403.0,     NA,       343.6,
  2017,   979.7,     564.2,     10.0,     295.1,
  2018,  1329.7,     551.2,     10.0,     266.8,
  2019,  1329.7,     708.7,    105.3,     298.0,
  2020,  1329.7,     675.0,    296.8,     310.6,
  2021,  1329.7,     675.0,    356.8,     310.6,
  2022,  1331.7,    1045.0,    436.8,     324.0,
  2023,  1331.7,    1410.0,    436.8,     324.0,
  2024,  1796.4,    1335.0,    796.8,     324.0
)

cap_factors <- gen_by_source %>%
  filter(year >= 2012) %>%
  left_join(installed_cap, by = "year") %>%
  mutate(
    cf_hydro = hydro_gwh / (hydro_mw * 8.76) * 100,
    cf_coal  = replace_na(coal_gwh, 0) / (replace_na(coal_mw, 1) * 8.76) * 100,
    cf_solar = replace_na(solar_gwh, 0) / (replace_na(solar_mw, 1) * 8.76) * 100
  )

pT6_4 <- cap_factors %>%
  filter(year >= 2014) %>%
  select(year, Hydro = cf_hydro, Coal = cf_coal, Solar = cf_solar) %>%
  pivot_longer(-year, names_to = "source", values_to = "cf") %>%
  filter(is.finite(cf), cf > 0) %>%
  ggplot(aes(year, cf, colour = source)) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  scale_colour_manual(values = c("Hydro" = "#40E0D0", "Coal" = "#264653", "Solar" = "#E9C46A")) +
  scale_x_continuous(breaks = seq(2014, 2024, 2)) +
  scale_y_continuous(labels = percent_format(scale = 1), limits = c(0, 100)) +
  labs(title = "Capacity factor by source (2014–2024)",
       subtitle = "Coal 60–80%; hydro 23–51% (rainfall); solar 15–20%",
       x = NULL, y = "Capacity factor (%)", colour = NULL,
       caption = paste(cap, "— CF = GWh / (MW × 8,760h)")) + th

# --- T6.5: 2024 generation mix — vertical stacked bar ---
gen_2024 <- gen_by_source %>%
  filter(year == 2024) %>%
  select(hydro_gwh, coal_gwh, solar_gwh, diesel_hfo_gwh, biomass_gwh) %>%
  mutate(hydro_gwh = hydro_gwh - 2855.69) %>%
  pivot_longer(everything(), names_to = "source", values_to = "gwh") %>%
  mutate(
    source = recode(source,
                    hydro_gwh = "Hydro Power", coal_gwh = "Coal", solar_gwh = "Solar Power",
                    diesel_hfo_gwh = "Other", biomass_gwh = "Other")
  ) %>%
  group_by(source) %>%
  summarise(gwh = sum(gwh), .groups = "drop") %>%
  mutate(
    pct = gwh / sum(gwh) * 100,
    label = sprintf("%s (%.0f%%)", source, pct),
    source = fct_reorder(source, -gwh)
  )

total_gwh_2024 <- sum(gen_2024$gwh)

gen_2024 <- gen_2024 %>%
  arrange(source) %>%
  mutate(
    y_end   = cumsum(gwh),
    y_start = lag(y_end, default = 0),
    y_mid   = (y_start + y_end) / 2
  )

bar_fills_2024 <- c(
  "Coal" = "#264653", "Hydro Power" = "#40E0D0",
  "Solar Power" = "#E9C46A", "Other" = "#6C584C"
)
label_colours_2024 <- c(
  "Coal" = "white", "Hydro Power" = "white",
  "Solar Power" = "#264653", "Other" = "white"
)

pT6_5 <- ggplot(gen_2024, aes(x = 1, y = gwh, fill = source)) +
  geom_col(width = 0.6, colour = "white", linewidth = 0.8,
           position = position_stack(reverse = TRUE)) +
  geom_text(aes(x = 1, y = y_mid, label = label, colour = source),
            inherit.aes = FALSE,
            fontface = "bold", size = 4, show.legend = FALSE) +
  scale_fill_manual(values = bar_fills_2024) +
  scale_colour_manual(values = label_colours_2024) +
  scale_y_continuous(expand = c(0, 0), labels = comma_format(suffix = " GWh")) +
  coord_cartesian(xlim = c(0.5, 1.5), ylim = c(0, total_gwh_2024 + 200)) +
  labs(
    title = sprintf("Domestic generation by source, 2024 — %s GWh total",
                    format(round(total_gwh_2024, 0), big.mark = ",")),
    subtitle = "Corrected for Lao reclassification. Other = Fuel Oil + Biomass.",
    y = "GWh", x = NULL,
    caption = paste(cap, "— Annex 2(b/c). Other = Diesel/HFO + Biomass.")
  ) +
  th +
  theme(
    axis.text.x  = element_blank(),
    axis.ticks.x = element_blank(),
    panel.grid   = element_blank(),
    legend.position = "none",
    plot.caption = element_text(size = 8, colour = "grey50")
  )

print(pT6_1); print(pT6_2); print(pT6_3); print(pT6_4); print(pT6_5)

# #############################################################################
# TOPIC 7: COAL IMPORTS
# #############################################################################

cat("\n===== TOPIC 7: Coal Imports =====\n")

coal_path <- require_file(
  file.path(restricted_dir, "comtrade", "Coal_imports.csv"),
  "Download from UN Comtrade: reporter Cambodia, partner World + all, flow Import, HS 2701, 2014-2024 (see README).")
coal_raw <- read_csv(coal_path, show_col_types = FALSE)

coal_annual <- coal_raw %>%
  group_by(refYear) %>%
  summarise(coal_value_musd = sum(primaryValue, na.rm = TRUE) / 1e6,
            coal_qty_mt = sum(qty, na.rm = TRUE) / 1e9, .groups = "drop") %>%
  mutate(coal_price_per_ton = coal_value_musd / coal_qty_mt)

# Indonesia share of coal imports (from Comtrade HS 2701)
indo_coal <- tribble(
  ~year, ~indo_value_musd, ~indo_qty_mt,
  2014,  20.51,  0.246,
  2015,  57.03,  0.705,
  2016, 108.03,  1.596,
  2017, 191.93,  1.914,
  2018, 222.36,  1.945,
  2019, 364.00,  4.678,
  2020, 173.16,  2.936,
  2021, 187.81,  2.173,
  2022, 381.17,  2.185,
  2023, 476.45,  4.120,
  2024, 522.55,  5.455
)

coal_annual <- coal_annual %>%
  left_join(indo_coal, by = c("refYear" = "year")) %>%
  mutate(indo_share_value = indo_value_musd / coal_value_musd * 100,
         indo_share_qty   = indo_qty_mt / coal_qty_mt * 100)

comtrade_elec <- tribble(
  ~refYear, ~elec_value_musd,
  2019, 51, 2020, 279, 2021, 220, 2022, 333, 2023, 244, 2024, 344)

energy_bills <- coal_annual %>%
  left_join(comtrade_elec, by = "refYear") %>% filter(refYear >= 2014)

cap_ct <- "Source: UN Comtrade (HS 2701/2716)"

pT7_1 <- coal_annual %>%
  ggplot(aes(refYear, coal_value_musd)) +
  geom_col(fill = "#264653", width = 0.6) +
  geom_col(aes(y = indo_value_musd), fill = "#E8722A", width = 0.6, alpha = 0.7) +
  geom_text(aes(label = paste0("$", round(coal_value_musd, 0), "M")),
            vjust = -0.5, size = 3.3, fontface = "bold") +
  geom_text(aes(y = indo_value_musd / 2,
                label = paste0(round(indo_share_value, 0), "%\nIndo.")),
            size = 2.3, colour = "white", fontface = "bold", lineheight = 0.85) +
  scale_x_continuous(breaks = 2014:2024) +
  scale_y_continuous(labels = dollar_format(prefix = "$", suffix = "M"), limits = c(0, 650)) +
  labs(title = "Coal import bill (2014–2024)",
       subtitle = "$21M → $573M (27×); dark = total, orange = Indonesia (87–99% of supply)",
       x = NULL, y = "USD millions", caption = cap_ct) +
  th + theme(panel.grid.major.x = element_blank())

pT7_2 <- coal_annual %>%
  ggplot(aes(refYear)) +
  geom_col(aes(y = coal_qty_mt), fill = "#264653", alpha = 0.7, width = 0.5) +
  geom_line(aes(y = coal_price_per_ton / 100), colour = "#E00025", linewidth = 1.1) +
  geom_point(aes(y = coal_price_per_ton / 100), colour = "#E00025", size = 2.5) +
  scale_x_continuous(breaks = 2014:2024) +
  scale_y_continuous(name = "Million tonnes",
                     sec.axis = sec_axis(~ . * 100, name = "USD/tonne",
                                         labels = dollar_format(prefix = "$"))) +
  labs(title = "Coal volume and price (2014–2024)",
       subtitle = "5.8 Mt (2024); price spiked $176/t (2022, Russia-Ukraine)",
       x = NULL, caption = cap_ct) +
  th + theme(axis.title.y.right = element_text(colour = "#E00025"),
             axis.text.y.right = element_text(colour = "#E00025"))

pT7_3 <- energy_bills %>%
  filter(refYear >= 2019) %>%
  select(refYear, `Coal imports` = coal_value_musd, `Electricity imports` = elec_value_musd) %>%
  pivot_longer(-refYear, names_to = "type", values_to = "musd") %>%
  filter(!is.na(musd)) %>%
  ggplot(aes(factor(refYear), musd, fill = type)) +
  geom_col(position = "dodge", width = 0.65) +
  geom_text(aes(label = paste0("$", round(musd, 0), "M")),
            position = position_dodge(width = 0.65), vjust = -0.5, size = 2.8, fontface = "bold") +
  scale_fill_manual(values = c("Coal imports" = "#264653", "Electricity imports" = "#E00025")) +
  scale_y_continuous(labels = dollar_format(prefix = "$", suffix = "M"), limits = c(0, 650)) +
  labs(title = "Twin energy bills: coal vs electricity (2019–2024)",
       subtitle = "Coal ($573M) dwarfs electricity ($344M) — substitution shifted, not reduced, dependence",
       x = NULL, y = "USD millions", fill = NULL, caption = cap_ct) +
  th + theme(panel.grid.major.x = element_blank())

total_exposure <- energy_bills %>%
  filter(refYear >= 2019) %>%
  mutate(total = coal_value_musd + replace_na(elec_value_musd, 0))

pT7_4 <- total_exposure %>%
  select(refYear, Coal = coal_value_musd, Electricity = elec_value_musd) %>%
  mutate(Electricity = replace_na(Electricity, 0)) %>%
  pivot_longer(-refYear, names_to = "type", values_to = "musd") %>%
  mutate(type = factor(type, levels = c("Electricity", "Coal"))) %>%
  ggplot(aes(factor(refYear), musd, fill = type)) +
  geom_col(width = 0.6) +
  geom_text(data = total_exposure,
            aes(factor(refYear), total + 15, fill = NULL,
                label = paste0("$", round(total, 0), "M")),
            size = 3.3, fontface = "bold") +
  scale_fill_manual(values = c("Coal" = "#264653", "Electricity" = "#E00025")) +
  scale_y_continuous(labels = dollar_format(prefix = "$", suffix = "M"), limits = c(0, 1050)) +
  labs(title = "Total energy import bill (2019–2024)",
       subtitle = "$455M → $917M; electricity share fell but total costs kept rising",
       x = NULL, y = "USD millions", fill = NULL, caption = cap_ct) +
  th + theme(panel.grid.major.x = element_blank())

print(pT7_1); print(pT7_2); print(pT7_3); print(pT7_4)

# #############################################################################
# TOPIC 8: EFFECTIVE DEPENDENCY FRAMEWORK
# #############################################################################

cat("\n===== TOPIC 8: Three-Tier Dependency =====\n")

dependency <- eac_imports %>%
  left_join(gen_by_source %>% select(year, coal_gwh, diesel_hfo_gwh), by = "year") %>%
  mutate(
    tier1_pct = import_share_pct,
    tier2_pct = import_share_corrected_pct,
    imported_fuel_gwh = replace_na(coal_gwh, 0) + replace_na(diesel_hfo_gwh, 0),
    tier3_gwh = total_import_corrected_gwh + imported_fuel_gwh,
    tier3_pct = tier3_gwh / total_available_gwh * 100
  )

dep_colours <- c("Tier 1: Official EAC" = "#40E0D0",
                 "Tier 2: Corrected (Laos reclass.)" = "#E8722A",
                 "Tier 3: + imported fuel (coal/diesel)" = "#E00025")

pT8_1 <- dependency %>%
  filter(year >= 2012) %>%
  select(year, `Tier 1: Official EAC` = tier1_pct,
         `Tier 2: Corrected (Laos reclass.)` = tier2_pct,
         `Tier 3: + imported fuel (coal/diesel)` = tier3_pct) %>%
  pivot_longer(-year, names_to = "tier", values_to = "pct") %>%
  mutate(tier = factor(tier, levels = names(dep_colours))) %>%
  ggplot(aes(year, pct, colour = tier)) +
  geom_line(linewidth = 1.1) + geom_point(size = 2) +
  scale_colour_manual(values = dep_colours) +
  scale_x_continuous(breaks = seq(2012, 2024, 2)) +
  scale_y_continuous(labels = percent_format(scale = 1), limits = c(0, 100)) +
  labs(title = "Three tiers of energy import dependency (2012–2024)",
       subtitle = "Official 2024: 8% → corrected: 22% → including imported coal: 75%",
       x = NULL, y = "Foreign-input share (%)", colour = NULL,
       caption = paste(cap, "+ Comtrade")) +
  th + theme(legend.position = "right")

dep_stack_colours <- c("Domestic (hydro/solar/biomass)" = "#40E0D0",
                       "Coal generation (imported fuel)" = "#264653",
                       "Diesel/HFO (imported fuel)" = "#6C584C",
                       "Electricity imports" = "#E00025")

pT8_2 <- dependency %>%
  filter(year %in% 2019:2024) %>%
  mutate(
    domestic_clean = total_available_gwh - tier3_gwh,
    coal_gen = replace_na(coal_gwh, 0),
    diesel_gen = replace_na(diesel_hfo_gwh, 0),
    elec_imports = total_import_corrected_gwh
  ) %>%
  select(year, `Domestic (hydro/solar/biomass)` = domestic_clean,
         `Coal generation (imported fuel)` = coal_gen,
         `Diesel/HFO (imported fuel)` = diesel_gen,
         `Electricity imports` = elec_imports) %>%
  pivot_longer(-year, names_to = "source", values_to = "gwh") %>%
  mutate(source = factor(source, levels = rev(names(dep_stack_colours)))) %>%
  ggplot(aes(factor(year), gwh / 1000, fill = source)) +
  geom_col(width = 0.65) +
  scale_fill_manual(values = dep_stack_colours) +
  scale_y_continuous(labels = comma_format(suffix = " TWh")) +
  labs(title = "Supply by effective origin (2019–2024)",
       subtitle = "Foreign-input energy = 75% in 2024; 'domestic' coal burns imported Indonesian coal",
       x = NULL, y = "TWh", fill = NULL,
       caption = paste(cap, "— 2024 corrected for Laos reclassification")) +
  th + theme(panel.grid.major.x = element_blank())


# ─────────────────────────────────────────────────────────────────────────────
# INSERT AFTER pT8_2 — T8.3: Supply by effective origin (stacked area)
# ─────────────────────────────────────────────────────────────────────────────

dep_area <- eac_imports %>%
  filter(year >= 2007) %>%
  left_join(gen_by_source %>% select(year, coal_gwh, diesel_hfo_gwh), by = "year") %>%
  mutate(
    coal_gen      = replace_na(coal_gwh, 0),
    diesel_gen    = replace_na(diesel_hfo_gwh, 0),
    elec_imports  = total_import_corrected_gwh,
    domestic_clean = total_available_gwh - elec_imports - coal_gen - diesel_gen
  ) %>%
  select(year,
         `Domestic (hydro/solar/biomass)` = domestic_clean,
         `Coal generation (imported fuel)` = coal_gen,
         `Diesel/HFO (imported fuel)` = diesel_gen,
         `Electricity imports` = elec_imports) %>%
  pivot_longer(-year, names_to = "source", values_to = "gwh") %>%
  mutate(source = factor(source, levels = c(
    "Electricity imports", "Diesel/HFO (imported fuel)",
    "Coal generation (imported fuel)", "Domestic (hydro/solar/biomass)"
  )))

pT8_3 <- dep_area %>%
  ggplot(aes(year, gwh / 1000, fill = source)) +
  geom_area(alpha = 0.85) +
  scale_fill_manual(values = dep_stack_colours) +
  scale_x_continuous(breaks = seq(2007, 2024, 2)) +
  scale_y_continuous(labels = comma_format(suffix = " TWh")) +
  labs(title = "Supply by effective origin (2007–2024)",
       subtitle = paste0(
         "Foreign-input energy rose from ~60% (2007, diesel era) to 75% (2024, coal era)\n",
         "'Domestic' coal burns imported Indonesian coal — the composition of dependence shifted, not its level"
       ),
       x = NULL, y = "TWh", fill = NULL,
       caption = paste(cap, "— 2024 corrected for Laos reclassification + Comtrade")) +
  th

# UPDATE the print line for Topic 8:
print(pT8_1); print(pT8_2); print(pT8_3)

# #############################################################################
# TOPIC 9: SUPPLY CHAIN CONTROL (expanded EDC series)
# #############################################################################

cat("\n===== TOPIC 9: Supply Chain Control =====\n")

edc_own_gen <- tribble(
  ~year, ~edc_own_gwh, ~edc_cap_kw,
  2003,  165.29,        82732,
  2004,  273.30,        83900,
  2005,  233.45,        83860,
  2006,  208.87,        76860,
  2007,  171.89,        76860,
  2008,  160.01,        76860,
  2009,  100.03,        75060,
  2010,   46.69,        75730,
  2011,   63.18,        75730,
  2012,   76.90,        75730,
  2013,   47.67,        74190,
  2014,   34.71,        74190,
  2015,   16.82,       113050,
  2016,   84.18,       113050,
  2017,   43.70,       111730,
  2018,   67.71,       111730,
  2019,  231.31,       111730,   # NOTE: may include Lao PPA
  2020,  335.95,       514650,   # capacity jump = Lao PPA added
  2021,  521.99,       514650,
  2022,  305.86,       514650,
  2023,   55.86,       514650,
  2024,  423.57,       514650
)

pT9_1 <- edc_own_gen %>%
  left_join(eac_imports %>% select(year, total_available_gwh), by = "year") %>%
  mutate(edc_share = edc_own_gwh / total_available_gwh * 100) %>%
  ggplot(aes(year, edc_share)) +
  geom_line(colour = "#E00025", linewidth = 1.2) +
  geom_point(colour = "#E00025", size = 2.5) +
  geom_text(aes(label = paste0(round(edc_share, 1), "%")), vjust = -1.2, size = 2.5, fontface = "bold") +
  annotate("rect", xmin = 2019.5, xmax = 2024.5, ymin = 0, ymax = 25,
           fill = "orange", alpha = 0.1) +
  annotate("text", x = 2022, y = 24, size = 2.3, colour = "grey50",
           label = "Includes Lao PPA\nas 'EDC generation'") +
  scale_x_continuous(breaks = seq(2003, 2024, 3)) +
  scale_y_continuous(labels = percent_format(scale = 1), limits = c(0, 30)) +
  labs(title = "EDC's own generation share (2003–2024)",
       subtitle = paste0(
         "The only generation under Cambodian state control\n",
         "Fell from 24% (2003) to 0.3% (2023); 2020+ inflated by Lao PPA reclassification"
       ),
       x = NULL, y = "EDC share of total supply (%)",
       caption = paste(cap, "— Annex 2(b). 2020+ includes Lao PPA capacity.")) + th

control <- eac_imports %>%
  filter(year >= 2007) %>%
  left_join(gen_by_source %>% select(year, hydro_gwh, coal_gwh, solar_gwh,
                                     biomass_gwh, diesel_hfo_gwh), by = "year") %>%
  left_join(edc_own_gen %>% select(year, edc_own_gwh), by = "year") %>%
  mutate(
    elec_imports_corr = total_import_corrected_gwh,
    ipp_coal = replace_na(coal_gwh, 0),
    ipp_solar_bio = replace_na(solar_gwh, 0) + replace_na(biomass_gwh, 0),
    ipp_hydro = hydro_gwh,
    edc = edc_own_gwh
  ) %>%
  select(year, total_available_gwh,
         `EDC own generation` = edc,
         `Hydro IPPs (foreign-owned)` = ipp_hydro,
         `Solar & biomass` = ipp_solar_bio,
         `Coal IPPs (imported fuel)` = ipp_coal,
         `Electricity imports (corrected)` = elec_imports_corr) %>%
  pivot_longer(c(-year, -total_available_gwh), names_to = "category", values_to = "gwh") %>%
  mutate(category = factor(category, levels = c(
    "Electricity imports (corrected)", "Coal IPPs (imported fuel)",
    "Solar & biomass", "Hydro IPPs (foreign-owned)", "EDC own generation"
  )))

control_colours <- c(
  "EDC own generation" = "#E00025",
  "Hydro IPPs (foreign-owned)" = "#40E0D0",
  "Solar & biomass" = "#E9C46A",
  "Coal IPPs (imported fuel)" = "#264653",
  "Electricity imports (corrected)" = "#E8722A"
)

pT9_2 <- control %>%
  filter(year >= 2012) %>%
  ggplot(aes(factor(year), gwh / 1000, fill = category)) +
  geom_col(width = 0.65) +
  scale_fill_manual(values = control_colours) +
  scale_y_continuous(labels = comma_format(suffix = " TWh")) +
  labs(title = "Supply by institutional control (2012–2024)",
       subtitle = "EDC own: <1%; coal IPPs (Chinese, imported coal) = 47% of 2024 supply",
       x = NULL, y = "TWh", fill = NULL,
       caption = paste(cap, "— 2024 corrected for Laos reclass.")) +
  th + theme(panel.grid.major.x = element_blank(), legend.text = element_text(size = 8))

print(pT9_1); print(pT9_2)

# #############################################################################
# TOPIC 10: CROSS-BORDER CONNECTION POINTS
# #############################################################################

cat("\n===== TOPIC 10: Connection Points =====\n")

hv_connections_ts <- tribble(
  ~year, ~vietnam_hv, ~thailand_hv, ~laos_hv, ~vietnam_mv_edc, ~laos_mv,
  2012, 1219.52,  392.11,     NA,       39.9,    NA,
  2013, 1329.12,  416.97,     NA,       39.2,    NA,
  2014,  878.53,  350.07,     NA,       30.2,    NA,
  2015,  803.51,  138.64,     NA,       21.9,    NA,
  2016,  737.13,  146.89,     NA,      314.9,    NA,
  2017,  709.51,   86.80,     NA,      288.5,   53.6,
  2018,  727.74,  211.75,     NA,      274.2,   65.6,
  2019, 1311.12,  942.01,  111.16,     339.0,   18.1,
  2020,  895.90,  610.10, 1758.80,     224.3,    4.0,
  2021,  575.84,   77.34, 2268.03,     136.8,    3.5,
  2022,  962.12,  566.53, 2730.16,     222.0,    4.2,
  2023,  380.97,    7.02, 2554.47,     210.5,    4.2,
  2024,  586.41,  602.82,    7.55,     250.0,    9.0
)

commissioning <- tribble(
  ~interconnector, ~year, ~voltage_kv, ~country,
  "Vietnam 230kV (Takeo–PP)",     2009, 230, "Vietnam",
  "Thailand 115kV (BMC–BTB–SRP)", 2007, 115, "Thailand",
  "Laos 115kV (Preah Vihear)",    2016, 115, "Laos",
  "Laos 500kV (Stung Treng)",     2020, 500, "Laos"
)

mv_clusters <- tribble(
  ~cluster, ~country, ~gwh_2023, ~n_licensees,
  "Poipet/Malai",          "Thailand",  27.7,  6,
  "Pailin/Battambang",     "Thailand",  97.5,  3,
  "Svay Rieng/Bavet",      "Vietnam",   42.3,  2,
  "Prey Veng/Tbong Khmum", "Vietnam",   85.4,  5,
  "Takeo/Kampot",          "Vietnam",   57.2,  6,
  "Ratanakiri",            "Vietnam",  116.4,  1,
  "Stung Treng 22kV",      "Laos",       4.2,  1
)

pT10_1 <- hv_connections_ts %>%
  select(year, `Vietnam 230kV` = vietnam_hv, `Thailand 115kV` = thailand_hv,
         `Laos 500kV` = laos_hv) %>%
  pivot_longer(-year, names_to = "connection", values_to = "gwh") %>%
  filter(!is.na(gwh)) %>%
  ggplot(aes(year, gwh, colour = connection)) +
  geom_line(linewidth = 1.2) + geom_point(size = 2.5) +
  geom_vline(data = commissioning %>% filter(voltage_kv >= 230),
             aes(xintercept = year), linetype = "dotted", colour = "grey60") +
  scale_colour_manual(values = c("Vietnam 230kV" = "#E8722A",
                                 "Thailand 115kV" = "#000080",
                                 "Laos 500kV" = "#40E0D0")) +
  scale_x_continuous(breaks = seq(2012, 2024, 2)) +
  scale_y_continuous(labels = comma_format(suffix = " GWh")) +
  labs(title = "HV import volumes by connection point (2012–2024)",
       subtitle = paste0(
         "Laos 500kV (Don Sahong, 325MW) dominated 2020–23; collapsed in 2024 (reclassified)\n",
         "Dotted lines = commissioning dates (Vietnam 230kV: 2009; Laos 500kV: 2020)"
       ),
       x = NULL, y = "GWh", colour = NULL,
       caption = paste(cap, "— Annex 5(a), extracted from EDC row")) + th

all_conn_2023 <- bind_rows(
  hv_connections_ts %>%
    filter(year == 2023) %>%
    select(`Vietnam 230kV` = vietnam_hv, `Thailand 115kV` = thailand_hv,
           `Laos 500kV` = laos_hv) %>%
    pivot_longer(everything(), names_to = "name", values_to = "gwh") %>%
    filter(!is.na(gwh)) %>%
    mutate(type = "HV", country = c("Vietnam", "Thailand", "Laos")),
  mv_clusters %>%
    select(name = cluster, gwh = gwh_2023, country) %>%
    mutate(type = "MV")
) %>%
  mutate(name = fct_reorder(name, gwh))

conn_colours <- c("Laos" = "#40E0D0", "Vietnam" = "#E8722A", "Thailand" = "#000080")

pT10_2 <- all_conn_2023 %>%
  ggplot(aes(gwh, name, fill = country)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(round(gwh, 0), " GWh")),
            hjust = -0.1, size = 3, fontface = "bold") +
  facet_wrap(~ type, scales = "free_y", ncol = 1,
             labeller = labeller(type = c("HV" = "High Voltage (115–500kV)",
                                          "MV" = "Medium Voltage (22kV)"))) +
  scale_fill_manual(values = conn_colours) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.25))) +
  labs(title = "Import by connection point (2023)",
       subtitle = "Laos 500kV = 2,554 GWh — dwarfs all others; MV border trade = 430 GWh across 24 licensees",
       x = "GWh", y = NULL, fill = "Country",
       caption = paste(cap, "— Annex 5(a), Table 8, Section 4.2")) +
  th + theme(strip.text = element_text(face = "bold"))

mv_total <- hv_mv %>%
  mutate(mv = rowSums(across(c(vietnam_mv, thailand_mv, laos_mv)), na.rm = TRUE),
         hv = rowSums(across(c(vietnam_hv, thailand_hv, laos_hv)), na.rm = TRUE)) %>%
  select(year, `MV imports` = mv, `HV imports` = hv) %>%
  pivot_longer(-year, names_to = "type", values_to = "gwh")

pT10_3 <- mv_total %>%
  ggplot(aes(year, gwh, colour = type)) +
  geom_line(linewidth = 1.1) + geom_point(size = 2) +
  scale_colour_manual(values = c("HV imports" = "#264653", "MV imports" = "#E8722A")) +
  scale_x_continuous(breaks = seq(2012, 2024, 2)) +
  scale_y_continuous(labels = comma_format(suffix = " GWh")) +
  labs(title = "HV swings wildly; MV border trade is sticky (2012–2024)",
       subtitle = "MV: 400–700 GWh regardless; border areas physically depend on Vietnamese supply",
       x = NULL, y = "GWh", colour = NULL,
       caption = paste(cap, "— Annex 2(a)")) + th

don_sahong <- tribble(
  ~step, ~entity, ~role, ~nationality,
  1, "Don Sahong Power Co. (DSPC)", "Plant owner (325MW)", "Malaysian (Mega First, 95%)",
  2, "Electricité du Laos (EDL)", "PPA offtaker", "Lao state",
  3, "EDL-T (EDL + China Southern JV)", "500kV transmission", "Lao-Chinese JV",
  4, "Electricité du Cambodge (EDC)", "End buyer", "Cambodian state — NO direct PPA with plant"
)

print(pT10_1); print(pT10_2); print(pT10_3)

# #############################################################################
# TOPIC 11: TRANSMISSION BOTTLENECK & FORCED COAL SUBSTITUTION
# #############################################################################

cat("\n===== TOPIC 11: Transmission Bottleneck =====\n")

# --- T11.1: The gap — demand grew, imports didn't ---
bottleneck <- eac_imports %>%
  filter(year >= 2012) %>%
  left_join(gen_by_source %>% select(year, coal_gwh), by = "year") %>%
  mutate(
    coal_gwh = replace_na(coal_gwh, 0),
    non_coal_domestic = generation_corrected_gwh - coal_gwh,
    elec_imports = total_import_corrected_gwh
  ) %>%
  select(year, total_available_gwh,
         `Electricity imports` = elec_imports,
         `Coal generation (imported fuel)` = coal_gwh,
         `Other domestic (hydro/solar/bio/diesel)` = non_coal_domestic) %>%
  pivot_longer(-c(year, total_available_gwh), names_to = "source", values_to = "gwh") %>%
  mutate(source = factor(source, levels = c(
    "Other domestic (hydro/solar/bio/diesel)",
    "Coal generation (imported fuel)",
    "Electricity imports"
  )))

bottleneck_colours <- c(
  "Electricity imports" = "#E00025",
  "Coal generation (imported fuel)" = "#264653",
  "Other domestic (hydro/solar/bio/diesel)" = "#40E0D0"
)

pT11_1 <- bottleneck %>%
  ggplot(aes(year, gwh / 1000, fill = source)) +
  geom_area(alpha = 0.85) +
  annotate("curve", x = 2018, y = 9, xend = 2021, yend = 7.5,
           curvature = 0.3, arrow = arrow(length = unit(0.15, "cm")),
           colour = "white", linewidth = 0.6) +
  annotate("text", x = 2017.5, y = 9.5,
           label = "Coal fills the gap\n(imported Indonesian coal)",
           size = 2.8, colour = "#264653", fontface = "bold") +
  annotate("text", x = 2015.5, y = 17,
           label = "Imports plateau\n(transmission bottleneck)",
           size = 2.8, colour = "#E00025", fontface = "italic") +
  scale_fill_manual(values = bottleneck_colours) +
  scale_x_continuous(breaks = seq(2012, 2024, 2)) +
  scale_y_continuous(labels = comma_format(suffix = " TWh")) +
  labs(title = "The transmission bottleneck: imports plateau, coal fills the gap (2012–2024)",
       subtitle = paste0(
         "Electricity imports (red) stayed ~3–5 TWh — Laos 500kV maxed at 325MW\n",
         "Demand grew 3.5→20 TWh — the widening gap filled by coal burning imported Indonesian coal"
       ),
       x = NULL, y = "TWh", fill = NULL,
       caption = paste(cap, "— 2024 corrected for Laos reclassification")) +
  th

# --- T11.2: Import capacity vs actual imports ---
cap_timeline <- tibble(year = 2007:2026) %>%
  mutate(
    `MV border (all)` = 700,
    `Thailand 115kV` = if_else(year >= 2007, 950, 0),
    `Vietnam 230kV` = if_else(year >= 2009, 1500, 0),
    `Laos 500kV` = case_when(
      year >= 2024 ~ 2800,
      year >= 2020 ~ 2300,
      TRUE ~ 0
    )
  ) %>%
  pivot_longer(-year, names_to = "line", values_to = "max_gwh") %>%
  mutate(line = factor(line, levels = c(
    "Laos 500kV", "Vietnam 230kV", "Thailand 115kV", "MV border (all)"
  )))

cap_line_colours <- c(
  "MV border (all)" = "#A98467",
  "Thailand 115kV" = "#000080",
  "Vietnam 230kV" = "#E8722A",
  "Laos 500kV" = "#40E0D0"
)

pT11_2 <- cap_timeline %>%
  ggplot(aes(year, max_gwh / 1000, fill = line)) +
  geom_area(alpha = 0.5) +
  geom_line(data = eac_imports %>% filter(year >= 2007) %>%
              mutate(corr = total_import_corrected_gwh / 1000),
            aes(year, corr, fill = NULL),
            colour = "#E00025", linewidth = 1.3) +
  geom_point(data = eac_imports %>% filter(year >= 2007) %>%
               mutate(corr = total_import_corrected_gwh / 1000),
             aes(year, corr, fill = NULL),
             colour = "#E00025", size = 2) +
  annotate("text", x = 2013, y = 3.2, label = "Actual imports\n(corrected)",
           size = 3, colour = "#E00025", fontface = "bold") +
  scale_fill_manual(values = cap_line_colours) +
  scale_x_continuous(breaks = seq(2007, 2026, 2)) +
  scale_y_continuous(labels = comma_format(suffix = " TWh")) +
  labs(title = "Interconnector capacity envelope vs actual imports (2007–2026)",
       subtitle = paste0(
         "Shaded = estimated max capacity per interconnector (based on peak observed flows)\n",
         "Red line = actual imports — approaching the ceiling from 2019, constrained from 2020"
       ),
       x = NULL, y = "TWh", fill = "Interconnector",
       caption = paste(cap, "— Capacity envelopes estimated from peak annual flows per line")) +
  th + theme(legend.text = element_text(size = 8))

# --- T11.3: Cost of the bottleneck ---
cost_comparison <- gen_by_source %>%
  filter(year >= 2019) %>%
  select(year, coal_gwh) %>%
  mutate(coal_gwh = replace_na(coal_gwh, 0)) %>%
  left_join(coal_annual %>% select(refYear, coal_value_musd), by = c("year" = "refYear")) %>%
  mutate(
    hypothetical_laos_cost_musd = coal_gwh * 0.073,
    actual_coal_cost_musd = coal_value_musd,
    excess_cost_musd = actual_coal_cost_musd - hypothetical_laos_cost_musd
  )

pT11_3 <- cost_comparison %>%
  filter(year >= 2020) %>%
  select(year,
         `Actual coal import bill` = actual_coal_cost_musd,
         `Hypothetical Laos hydro cost\n(same GWh at 7.3¢/kWh)` = hypothetical_laos_cost_musd) %>%
  pivot_longer(-year, names_to = "scenario", values_to = "musd") %>%
  ggplot(aes(factor(year), musd, fill = scenario)) +
  geom_col(position = "dodge", width = 0.65) +
  geom_text(aes(label = paste0("$", round(musd, 0), "M")),
            position = position_dodge(width = 0.65), vjust = -0.5,
            size = 2.8, fontface = "bold") +
  scale_fill_manual(values = c(
    "Actual coal import bill" = "#264653",
    "Hypothetical Laos hydro cost\n(same GWh at 7.3¢/kWh)" = "#40E0D0"
  )) +
  scale_y_continuous(labels = dollar_format(prefix = "$", suffix = "M"), limits = c(0, 750)) +
  labs(title = "Coal fuel import bill vs hypothetical Laos hydro electricity cost (2020–2024)",
       subtitle = paste0(
         "Coal bill is CIF import value only (lower bound — excludes transport, handling, thermal losses)\n",
         "Hydro at 7.3¢/kWh (Don Sahong tariff). Coal also requires ~$1.4B in plant capex not counted here"
       ),
       x = NULL, y = "USD millions", fill = NULL,
       caption = paste("Coal bill: UN Comtrade HS 2701. Hydro cost: Don Sahong PPA tariff $0.073/kWh.")) +
  th + theme(panel.grid.major.x = element_blank(), legend.text = element_text(size = 8))

# --- T11.4: Infrastructure timeline ---
infra_timeline <- tribble(
  ~event, ~date, ~type, ~side,
  "Thailand 115kV\ncommissioned",       2007, "Completed",  1,
  "Vietnam 230kV\ncommissioned",        2009, "Completed", -1,
  "Laos 115kV\n(Preah Vihear)",         2016, "Completed",  1,
  "2,400MW deal\nsigned (EDC–EDL)",     2019, "Agreement", -1,
  "Don Sahong 500kV\nonline (260MW)",   2020, "Completed",  1,
  "PP–Laos 500kV\napproved ($330M)",    2020.3, "Approved", -1,
  "China exits\noverseas coal",         2021, "Shock",       1,
  "Prey Lang\ncontroversy",             2022, "Obstacle",   -1,
  "Don Sahong\n5th turbine (325MW)",    2024, "Completed",   1,
  "PP–Laos 500kV\nstill incomplete",    2025, "Delayed",    -1,
  "Lao coal plants\nstill unbuilt",     2025.3, "Delayed",   1
)

type_shapes  <- c("Completed" = 19, "Agreement" = 18, "Approved" = 17,
                  "Shock" = 4, "Obstacle" = 4, "Delayed" = 15)
type_colours <- c("Completed" = "#2E8B57", "Agreement" = "#DAA520",
                  "Approved" = "#66CDAA", "Shock" = "#E00025",
                  "Obstacle" = "#E00025", "Delayed" = "#6C584C")

pT11_4 <- infra_timeline %>%
  ggplot(aes(date, y = 0, colour = type, shape = type)) +
  geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.5) +
  # Stems
  geom_segment(aes(xend = date, yend = side * 0.12),
               colour = "grey70", linewidth = 0.3, show.legend = FALSE) +
  geom_point(size = 5) +
  # Labels alternating above / below
  geom_text_repel(aes(y = side * 0.12, label = event),
                  size = 2.8, lineheight = 0.85, fontface = "bold",
                  direction = "y",
                  nudge_y = infra_timeline$side * 0.3,
                  segment.colour = "grey60",
                  segment.size = 0.3,
                  segment.linetype = "dotted",
                  box.padding = 0.4,
                  point.padding = 0.2,
                  max.overlaps = 20,
                  min.segment.length = 0,
                  show.legend = FALSE,
                  seed = 42) +
  scale_colour_manual(values = type_colours) +
  scale_shape_manual(values = type_shapes) +
  scale_x_continuous(breaks = 2007:2025, limits = c(2005.5, 2026.5)) +
  scale_y_continuous(limits = c(-1.8, 1.8)) +
  guides(colour = guide_legend(override.aes = list(size = 4)),
         shape = guide_legend(override.aes = list(size = 4))) +
  labs(title = "Infrastructure timeline: the 2,400MW deal that can't be delivered",
       subtitle = paste0(
         "Deal signed 2019, transmission line approved 2020, supposed ready by 2024\n",
         "Five years later: line incomplete (Prey Lang), Lao coal plants unbuilt (China exit)"
       ),
       x = NULL, y = NULL, colour = NULL, shape = NULL,
       caption = "Sources: EAC reports, Khmer Times, Bangkok Post, Mongabay") +
  th + theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(),
             panel.grid.major.y = element_blank(),
             panel.grid.major.x = element_line(colour = "grey90"),
             axis.text.x = element_text(size = 8),
             legend.position = "bottom",
             legend.key.size = unit(0.5, "cm"))

# --- T11.5: LCOE comparison ---
coal_fuel_lcoe <- cost_comparison %>%
  filter(year >= 2020) %>%
  mutate(fuel_only_cents = actual_coal_cost_musd / coal_gwh * 100) %>%
  summarise(fuel_min = min(fuel_only_cents, na.rm = TRUE),
            fuel_max = max(fuel_only_cents, na.rm = TRUE),
            fuel_mid = median(fuel_only_cents, na.rm = TRUE))

lcoe_data <- tribble(
  ~source, ~low, ~mid, ~high, ~type,
  "Solar (ADB PPA 3.9¢ + IRENA SE Asia)",      3.9,  4.8,  6.5, "Domestic renewable",
  "Laos hydro (7.3¢ → 6.0¢ revised 2025)",     6.0,  6.7,  7.3, "Import (electricity)",
  "Vietnam MV import (2013 tariff)",            9.2,  9.2,  9.2, "Import (electricity)",
  "Coal — fuel only (Comtrade, lower bound)",
  coal_fuel_lcoe$fuel_min, coal_fuel_lcoe$fuel_mid, coal_fuel_lcoe$fuel_max, "Domestic fossil",
  "Coal — full LCOE (incl. capex + O&M)",       8.5,  9.8, 11.5, "Domestic fossil",
  "Diesel/HFO backup (EDC peakers)",           18.0, 22.0, 28.0, "Domestic fossil",
  "EDC industrial retail tariff (2024)",        13.7, 13.7, 13.7, "End-user price"
) %>%
  mutate(source = fct_reorder(source, mid),
         is_range = low != high)

lcoe_colours <- c(
  "Domestic renewable" = "#E9C46A",
  "Import (electricity)" = "#40E0D0",
  "Domestic fossil" = "#264653",
  "End-user price" = "#E00025"
)

pT11_5 <- lcoe_data %>%
  ggplot(aes(y = source, colour = type)) +
  # Range bar for items with a range
  geom_segment(data = . %>% filter(is_range),
               aes(x = low, xend = high, yend = source),
               linewidth = 6, alpha = 0.4, lineend = "round") +
  # Endpoint caps
  geom_point(data = . %>% filter(is_range),
             aes(x = low), size = 3) +
  geom_point(data = . %>% filter(is_range),
             aes(x = high), size = 3) +
  # Single point for fixed tariffs
  geom_point(data = . %>% filter(!is_range),
             aes(x = mid), size = 4) +
  # Labels
  geom_text(aes(x = high + 0.4,
                label = if_else(is_range,
                                paste0(round(low, 1), "–", round(high, 1), "¢"),
                                paste0(round(mid, 1), "¢"))),
            hjust = 0, size = 3.2, fontface = "bold", show.legend = FALSE) +
  scale_colour_manual(values = lcoe_colours) +
  scale_x_continuous(limits = c(0, 32),
                     labels = function(x) paste0(x, "¢"),
                     breaks = seq(0, 30, 5)) +
  geom_vline(xintercept = 13.7, linetype = "dotted", colour = "#E00025", alpha = 0.4) +
  annotate("text", x = 14.2, y = 0.7, label = "Industrial\nretail", size = 2.3,
           colour = "#E00025", hjust = 0, lineheight = 0.85) +
  labs(title = "Effective cost per kWh by supply option (2020–2024 estimates)",
       subtitle = paste0(
         "Solar is cheapest but lacks storage; Laos hydro import undercuts coal\n",
         "Coal wasn't the cheapest option — it was the fastest to deploy at scale"
       ),
       x = "US cents / kWh", y = NULL, colour = NULL,
       caption = paste0(
         "Coal fuel-only = Comtrade CIF import bill ÷ generation (LOWER BOUND: excludes port-to-plant transport, handling, thermal losses).\n",
         "Full coal LCOE: $1,500/kW capex, 25yr, 70% CF, 8% WACC + fuel + O&M. ",
         "Solar: ADB Solar Park PPA (3.877¢) + IRENA 2024. ",
         "Laos: Mega First SPPA Dec 2024 (6.0¢)."
       )) +
  th + theme(legend.position = "right",
             panel.grid.major.y = element_blank(),
             axis.text.y = element_text(size = 9))

print(pT11_1); print(pT11_2); print(pT11_3); print(pT11_4); print(pT11_5)


# #############################################################################
# SAVE ALL — PNG + CSV
# #############################################################################

cat("\n===== SAVING =====\n")

all_figs <- list(
  list(p = pT1_1,  f = "T1_1_imports_by_partner",              w = 10, h = 5.5),
  list(p = pT1_2,  f = "T1_2_import_share_corrected",          w = 10, h = 5.5),
  list(p = pT1_3,  f = "T1_3_partner_mix",                     w = 10, h = 5.5),
  list(p = pT1_4,  f = "T1_4_imports_corrected",               w = 10, h = 5.5),
  list(p = pT2_1,  f = "T2_1_generation_vs_imports",           w = 10, h = 5.5),
  list(p = pT2_2,  f = "T2_2_growth_rates",                    w = 10, h = 5),
  list(p = pT3_1,  f = "T3_1_hv_mv_imports",                   w = 10, h = 5.5),
  list(p = pT3_2,  f = "T3_2_hv_share",                        w = 9,  h = 5),
  list(p = pT4_1,  f = "T4_1_import_tariffs",                  w = 9,  h = 5),
  list(p = pT5_1,  f = "T5_1_residential_tariffs_riel",        w = 10, h = 5.5),
  list(p = pT5_2,  f = "T5_2_all_tariffs_usd",                 w = 10, h = 5.5),
  list(p = pT5_3,  f = "T5_3_avg_cost_by_consumption",         w = 10, h = 6),
  list(p = pT5_4a, f = "T5_4a_tariff_change_vs_gdp_growth",    w = 10, h = 6),
  list(p = pT5_4b, f = "T5_4b_ind_tariff_gdp_timeseries",      w = 10, h = 6),
  list(p = pT5_4c, f = "T5_4c_ind_tariff_change_vs_gdp",       w = 10, h = 6),
  list(p = pT6_1,  f = "T6_1_generation_by_source",            w = 10, h = 5.5),
  list(p = pT6_2,  f = "T6_2_generation_mix_share",            w = 10, h = 5.5),
  list(p = pT6_3,  f = "T6_3_coal_vs_hydro",                   w = 10, h = 5.5),
  list(p = pT6_4,  f = "T6_4_capacity_factor",                 w = 10, h = 5.5),
  list(p = pT6_5,  f = "T6_5_generation_2024_bar",             w = 6,  h = 7),
  list(p = pT7_1,  f = "T7_1_coal_import_bill",                w = 9,  h = 5),
  list(p = pT7_2,  f = "T7_2_coal_volume_price",               w = 10, h = 5.5),
  list(p = pT7_3,  f = "T7_3_coal_vs_elec_bill",               w = 10, h = 5.5),
  list(p = pT7_4,  f = "T7_4_total_energy_exposure",           w = 10, h = 5.5),
  list(p = pT8_1,  f = "T8_1_three_tier_dependency",           w = 10, h = 6),
  list(p = pT8_2,  f = "T8_2_supply_by_effective_origin",      w = 10, h = 5.5),
  list(p = pT8_3,  f = "T8_3_supply_by_effective_origin_area", w = 10, h = 6),
  list(p = pT9_1,  f = "T9_1_edc_own_share",                   w = 10, h = 5.5),
  list(p = pT9_2,  f = "T9_2_supply_chain_control",            w = 10, h = 6),
  list(p = pT10_1, f = "T10_1_hv_connections_timeseries",      w = 10, h = 5.5),
  list(p = pT10_2, f = "T10_2_connection_points_2023",         w = 10, h = 7),
  list(p = pT10_3, f = "T10_3_hv_vs_mv_stickiness",           w = 10, h = 5.5),
  list(p = pT11_1, f = "T11_1_bottleneck_gap",                 w = 10, h = 6),
  list(p = pT11_2, f = "T11_2_capacity_vs_actual",             w = 10, h = 6),
  list(p = pT11_3, f = "T11_3_cost_of_bottleneck",             w = 10, h = 6),
  list(p = pT11_4, f = "T11_4_infrastructure_timeline",        w = 12, h = 5),
  list(p = pT11_5, f = "T11_5_lcoe_comparison",                w = 11, h = 5)
)

# --- PNG ---
walk(all_figs, ~ {
  ggsave(file.path(out_graphs, paste0(.x$f, ".png")), .x$p,
         width = .x$w, height = .x$h, dpi = 300, bg = "white")
  cat("  PNG:", .x$f, "\n")
})

# --- Export data (unchanged) ---
write_csv(eac_imports, file.path(out_data, "T1_eac_imports_2007_2024.csv"))
write_csv(hv_mv, file.path(out_data, "T3_hv_mv_imports_2012_2024.csv"))
write_csv(import_tariffs, file.path(out_data, "T4_import_tariffs.csv"))
write_csv(edc_tariffs, file.path(out_data, "T5_edc_consumer_tariffs.csv"))
write_csv(tariff_growth, file.path(out_data, "T5_tariff_vs_gdp_growth.csv"))
write_csv(ind_tariff_extended, file.path(out_data, "T5_industrial_tariff_extended.csv"))
write_csv(gen_by_source, file.path(out_data, "T6_generation_by_source_2003_2024.csv"))
write_csv(installed_cap, file.path(out_data, "T6_installed_capacity_by_type.csv"))
write_csv(coal_annual, file.path(out_data, "T7_coal_imports_2014_2024.csv"))
write_csv(energy_bills, file.path(out_data, "T7_energy_import_bills.csv"))
write_csv(dependency, file.path(out_data, "T8_effective_dependency.csv"))
write_csv(edc_own_gen, file.path(out_data, "T9_edc_own_generation_2003_2024.csv"))
write_csv(hv_connections_ts, file.path(out_data, "T10_hv_connections_timeseries.csv"))
write_csv(mv_clusters, file.path(out_data, "T10_mv_clusters_2023.csv"))
write_csv(commissioning, file.path(out_data, "T10_commissioning_dates.csv"))
write_csv(don_sahong, file.path(out_data, "T10_don_sahong_chain.csv"))
write_csv(cost_comparison, file.path(out_data, "T11_cost_of_bottleneck.csv"))
write_csv(lcoe_data, file.path(out_data, "T11_lcoe_comparison.csv"))

message("\n=== DONE: 37 figures + 18 CSVs ===")


# #############################################################################
# MEMO CHECKS
# #############################################################################
cat("\n=== 02 Memo checks: supply and tariffs ===\n")
check("Industrial MV tariff 2020-2024 (cents/kWh)",
      paste(unique(ind_tariff_extended$ind_usd_cents[ind_tariff_extended$year >= 2020]), collapse = "/"),
      memo = "13.7, frozen since 2020")
laos_2024 <- eac_imports$laos_corrected_gwh[eac_imports$year == 2024]
check("Laos imports 2024, corrected (GWh)", laos_2024, digits = 0)
check("Use of the 325 MW Laos link 2024 (%): 2,855.69 GWh / (325 MW x 8,784 h)",
      2855.69 / (325 * 8.784) * 100, memo = "full", digits = 0)
check("Industrial MV tariff 2016 (cents/kWh)",
      ind_tariff_extended$ind_usd_cents[ind_tariff_extended$year == 2016], memo = "18.4")
tot <- function(y) eac_imports$total_available_gwh[eac_imports$year == y]
check("Total supply 2024 / 2016", tot(2024) / tot(2016), memo = "nearly three times", digits = 2)
check("Total supply 2024 (TWh)", eac_imports$total_available_gwh[eac_imports$year == 2024] / 1000, memo = "20", digits = 1)
imp <- eac_imports %>% filter(year >= 2019)
check("Imports 2019-2024, corrected: min-max (TWh)",
      sprintf("%.1f-%.1f", min(imp$total_import_corrected_gwh) / 1000, max(imp$total_import_corrected_gwh) / 1000),
      memo = "not in memo (team report: 3-5)")
g24 <- gen_by_source %>% filter(year == 2024)
check("Coal share of domestic generation 2024 (%)", g24$coal_gwh / g24$total_gen * 100, digits = 0)
check("Coal share of total supply 2024 (%): 9,428.14 / 20,005.32", 9428.14 / tot(2024) * 100, memo = "47", digits = 0)
check("Imported power share of total supply 2024 (%): (1,668.98 + 2,855.69) / 20,005.32",
      (1668.98 + 2855.69) / tot(2024) * 100, memo = "23", digits = 0)
check("Industrial tariff change vs GDP growth", cl_ind, memo = "r = 0.25, p = 0.28")
check("Residential tariff change vs GDP growth", cl_res)
