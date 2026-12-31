# =============================================================================
# 07_peer_basket_intensity.R: do countries with dearer power export less
# electricity-intensive baskets? (exploratory, not yet in the memo)
#
# For Cambodia and its peers, compute the export-weighted mean electricity
# intensity of the 2024 export basket (same HS4 intensities as script 03) and
# compare it with the 2024 industrial electricity price (script 01 / memo).
#
# Expectation: a negative relationship. Caveats: with seven countries this is
# an illustration, not a test; income level and resource endowments (e.g. cheap
# hydropower attracting smelters) affect both prices and baskets.
#
# Requires: script 03 has been run (output/tables/03_elec_intensity_hs4.csv).
# =============================================================================

source(here::here("R", "00_setup.R"))
library(httr)
library(jsonlite)

int_file <- require_file(file.path(tab_dir, "03_elec_intensity_hs4.csv"),
                         "Run 03_electricity_intensity.R first.")
hs4_intensity <- read_csv(int_file, show_col_types = FALSE, col_types = cols(hs4 = "c")) %>%
  mutate(hs4 = str_pad(hs4, 4, pad = "0"))

# --- 2024 industrial electricity prices (USD/MWh), as in the memo -------------
# Cambodia: EDC MV industrial tariff (EAC); others: Climatescope (script 01)
prices <- tribble(
  ~iso3, ~country,     ~m49, ~ind_price,
  "KHM", "Cambodia",    116, 137.00,
  "VNM", "Vietnam",     704,  81.37,
  "THA", "Thailand",    764, 107.98,
  "LAO", "Laos",        418,  88.05,
  "BGD", "Bangladesh",   50,  94.30,
  "LKA", "Sri Lanka",   144, 128.07,
  "MAR", "Morocco",     504, 107.81
)

# --- Atlas exports, HS92 4-digit, 2024 (cached) -------------------------------
atlas_query <- function(q) {
  r <- POST("https://atlas.hks.harvard.edu/api/graphql",
            body = toJSON(list(query = q), auto_unbox = TRUE),
            content_type_json(), timeout(120))
  stop_for_status(r)
  out <- fromJSON(content(r, as = "text", encoding = "UTF-8"))
  if (!is.null(out$errors)) stop(paste(out$errors$message, collapse = "\n"))
  out$data
}

peer_file <- file.path(raw_dir, "atlas", "peers_hs92_4digit_2024.csv")
if (!file.exists(peer_file)) {
  prods <- atlas_query('{ productHs92(productLevel: 4) { productId code } }')$productHs92
  peer_exports <- map_dfr(prices$m49, function(id) {
    Sys.sleep(1)                                   # stay well below the rate limit
    atlas_query(sprintf('{ countryProductYear(countryId: %d, productClass: HS92,
                           productLevel: 4, yearMin: 2024, yearMax: 2024) {
                           productId year exportValue } }', id))$countryProductYear %>%
      mutate(m49 = id)
  }) %>%
    left_join(prods, by = "productId") %>%
    transmute(m49, hs4 = code, export_value = exportValue)
  write_csv(peer_exports, peer_file)
}

peer_exports <- read_csv(peer_file, show_col_types = FALSE, col_types = cols(hs4 = "c")) %>%
  mutate(hs4 = str_pad(hs4, 4, pad = "0")) %>%
  filter(str_detect(hs4, "^[0-9]{4}$"),
         hs4 != "2716")       # electricity itself (large for Laos) is not a manufactured export

# --- Export-weighted mean intensity per country -------------------------------
basket <- peer_exports %>%
  inner_join(hs4_intensity %>% select(hs4, elec_intensity), by = "hs4") %>%
  group_by(m49) %>%
  summarise(basket_intensity = weighted.mean(elec_intensity, export_value),
            share_matched    = sum(export_value), .groups = "drop") %>%
  left_join(peer_exports %>% group_by(m49) %>% summarise(total = sum(export_value)), by = "m49") %>%
  mutate(share_matched = share_matched / total * 100) %>%
  select(-total) %>%
  right_join(prices, by = "m49")

cat("\n=== 07 Export-basket electricity intensity vs industrial price, 2024 ===\n")
print(basket %>% arrange(ind_price) %>%
        mutate(across(c(basket_intensity, share_matched), ~ round(.x, 2))), width = Inf)

ct <- cor.test(basket$ind_price, basket$basket_intensity)
cat(sprintf("\nCorrelation price vs basket intensity: r = %.2f, p = %.2f (n = %d)\n",
            ct$estimate, ct$p.value, nrow(basket)))
ct_ex <- with(filter(basket, iso3 != "KHM"), cor.test(ind_price, basket_intensity))
cat(sprintf("Without Cambodia:                      r = %.2f, p = %.2f\n",
            ct_ex$estimate, ct_ex$p.value))

write_csv(basket, file.path(tab_dir, "07_peer_basket_intensity.csv"))

# --- Figure -------------------------------------------------------------------
p <- ggplot(basket, aes(ind_price / 10, basket_intensity)) +
  geom_smooth(method = "lm", se = FALSE, colour = "grey60", linewidth = 0.6, linetype = "dashed") +
  geom_point(aes(colour = country), size = 3) +
  geom_text_repel(aes(label = country, colour = country), size = 3.5, show.legend = FALSE) +
  scale_colour_manual(values = peer_colors, guide = "none") +
  labs(x = "Industrial electricity price, 2024 (US cents/kWh)",
       y = "Electricity intensity of exports\n(export-weighted, 1 = US average)",
       title = "Dearer power, less electricity-intensive exports?",
       caption = "Sources: Atlas of Economic Complexity; BEA 2017 Use Table; Climatescope; EAC. HS 2716 (electricity) excluded.") +
  theme_minimal(base_size = 11)
save_fig(p, "07_peer_basket_intensity", w = 6.5, h = 4.5)
