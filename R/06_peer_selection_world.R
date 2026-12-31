# =============================================================================
# 06_peer_selection_world.R: which countries outside Asia resemble Cambodia?
#
# HOW THE PEERS WERE SELECTED
# The team report (Appendix, p. 60; PS2, pp. 1-4) selected peers by
# hierarchical clustering (Ward's linkage) on standardised country indicators,
# in five progressively richer sets:
#   Y1  core: GDP per capita (PPP, log), population (log), working-age share,
#       exports (% of GDP)
#   Y2  Y1 + economic structure: rural population share, industry employment,
#       manufacturing value added, Economic Complexity Index
#   Y3  Y2 + political system: Polity2 score, French colonial origin
#   Y4  Y3 + geography: land area (log), arable land, natural resource rents
#   Y5  Y4 + FDI, energy use, secondary and tertiary enrolment, Complexity
#       Outlook Index
# Robustness came from varying the variable set, the period (2010-19, 2017-21,
# 2022) and the number of clusters, and keeping the countries that repeatedly
# share Cambodia's cluster.
#
# The selection was restricted to East Asia & Pacific and South Asia, so that
# peers share Cambodia's regional trade, labour-market and political context.
# Within that region the clustering reliably groups Cambodia with Bangladesh,
# Laos, Myanmar, Sri Lanka and Vietnam. Thailand was added on qualitative
# grounds (neighbour, shared tourism networks, cited as a peer by the IMF and
# World Bank). Vietnam and Thailand serve as aspirational peers: richer, more
# complex economies Cambodia aims to follow. Final peers: Bangladesh, Laos,
# Myanmar, Sri Lanka, Thailand and Vietnam.
#
# WHAT THIS SCRIPT ADDS
# It reruns the global variant (all regions, 2010-19 means; section 1.4 of the
# team's Stata do-file) to find the closest peers outside Asia, as a check that
# the electricity price comparison does not hinge on the regional choice.
#
# Results (December 2026):
#   - Only Sri Lanka shares Cambodia's cluster in all six specifications.
#     Bangladesh appears in 2, Vietnam and Thailand in 1 each, and Laos in
#     none (its data are complete, so it is genuinely in another cluster).
#     Myanmar drops out because it lacks data on exports as a share of GDP.
#     This is why the team restricted the selection to the region.
#   - Outside Asia, Eswatini appears in all six specifications, and Morocco,
#     Egypt and Guatemala in five. Morocco is used in the memo: it is a
#     manufacturing exporter, has comparable Climatescope price data, and is
#     a country the Growth Lab works on.
#
# Method notes: hclust(method = "ward.D2") on Euclidean distances implements
# Ward's criterion as in Stata's "cluster ward". Countries with any missing
# variable in a set are dropped, as in Stata. Asia here includes East, South
# and Central Asia.
#
# Data: data/restricted/Course_Database_Newest.dta (course database, not public)
# =============================================================================

source(here::here("R", "00_setup.R"))
library(haven)

db_path <- require_file(file.path(restricted_dir, "Course_Database_Newest.dta"),
                        "Course database from the LSE PP413 course (see README)")

vars <- c("wdi_ny_gdp_pcap_pp_kd", "wdi_sp_pop_totl", "wdi_sp_pop_1564_to_zs",
          "wdi_ne_exp_gnfs_zs", "wdi_sp_rur_totl_zs", "wdi_sl_ind_empl_zs",
          "wdi_nv_ind_manf_zs", "atl_sitc_eci", "qog_p_polity2", "qog_ht_colonial",
          "wdi_ag_lnd_totl_k2", "wdi_ag_lnd_arbl_zs", "wdi_ny_gdp_totl_rt_zs",
          "atl_sitc_coi", "wdi_bx_klt_dinv_wd_gd_zs", "wdi_eg_use_pcap_kg_oe",
          "wdi_se_sec_enrr", "wdi_se_ter_enrr")

db <- read_dta(db_path, col_select = any_of(c("countrycodeiso", "year", vars))) %>%
  zap_labels() %>%
  filter(year >= 2010, year <= 2019) %>%
  group_by(countrycode = countrycodeiso) %>%
  summarise(across(all_of(vars), ~ mean(.x, na.rm = TRUE)), .groups = "drop") %>%
  mutate(across(all_of(vars), ~ ifelse(is.nan(.x), NA, .x)),
         ln_gdppc = log(wdi_ny_gdp_pcap_pp_kd),
         ln_pop   = log(wdi_sp_pop_totl),
         ln_land  = log(wdi_ag_lnd_totl_k2),
         french_colony = as.numeric(round(qog_ht_colonial) == 6))

# Standardise over all countries with data, as egen std() does in Stata
z <- function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
db <- db %>% mutate(across(c(ln_gdppc, ln_pop, wdi_sp_pop_1564_to_zs, wdi_ne_exp_gnfs_zs,
                             wdi_sp_rur_totl_zs, wdi_sl_ind_empl_zs, wdi_nv_ind_manf_zs,
                             atl_sitc_eci, qog_p_polity2, ln_land, wdi_ag_lnd_arbl_zs,
                             wdi_ny_gdp_totl_rt_zs, atl_sitc_coi, wdi_bx_klt_dinv_wd_gd_zs,
                             wdi_eg_use_pcap_kg_oe, wdi_se_sec_enrr, wdi_se_ter_enrr),
                           z, .names = "z_{.col}"))

Y2 <- c("z_ln_gdppc", "z_ln_pop", "z_wdi_sp_pop_1564_to_zs", "z_wdi_ne_exp_gnfs_zs",
        "z_wdi_sp_rur_totl_zs", "z_wdi_sl_ind_empl_zs", "z_wdi_nv_ind_manf_zs", "z_atl_sitc_eci")
Y5 <- c(Y2, "z_qog_p_polity2", "french_colony", "z_ln_land", "z_wdi_ag_lnd_arbl_zs",
        "z_wdi_ny_gdp_totl_rt_zs", "z_atl_sitc_coi", "z_wdi_bx_klt_dinv_wd_gd_zs",
        "z_wdi_eg_use_pcap_kg_oe", "z_wdi_se_sec_enrr", "z_wdi_se_ter_enrr")

# East Asia, South Asia and Central Asia (marked separately from the rest of the world)
asia <- c("KHM", "VNM", "LAO", "THA", "MMR", "BGD", "LKA", "IDN", "PHL", "MYS",
          "IND", "PAK", "NPL", "MNG", "CHN", "BTN", "TLS", "PNG",
          "KGZ", "UZB", "KAZ", "TJK", "TKM", "AFG")

khm_cluster <- function(vars_set, k) {
  d <- db %>% select(countrycode, all_of(vars_set)) %>% drop_na()
  if (!"KHM" %in% d$countrycode) stop("Cambodia has missing values for this variable set")
  hc <- hclust(dist(as.matrix(d[, vars_set])), method = "ward.D2")
  grp <- cutree(hc, k = k)
  peers <- d$countrycode[grp == grp[d$countrycode == "KHM"]]
  setdiff(peers, "KHM")
}

# Which of the report's peers drop out because of missing data?
report_peers <- c("BGD", "LAO", "MMR", "LKA", "THA", "VNM")
for (set in c("Y2", "Y5")) {
  vs <- get(set)
  miss <- db %>% filter(countrycode %in% report_peers) %>%
    rowwise() %>% mutate(missing = paste(vs[is.na(c_across(all_of(vs)))], collapse = ", ")) %>%
    ungroup() %>% filter(missing != "")
  for (i in seq_len(nrow(miss)))
    cat(sprintf("  Note: %s dropped from %s (missing %s)\n", miss$countrycode[i], set, miss$missing[i]))
}

cat("\n=== 06 Countries in Cambodia's cluster, global clustering 2010-2019 ===\n")
cat("    (countries outside Asia marked with *)\n")
for (set in c("Y2", "Y5")) {
  for (k in c(10, 15, 20)) {
    p <- khm_cluster(get(set), k)
    p <- ifelse(p %in% asia, p, paste0(p, "*"))
    cat(sprintf("  %s, %2d clusters (%2d peers): %s\n", set, k, length(p),
                paste(sort(p), collapse = " ")))
  }
}
