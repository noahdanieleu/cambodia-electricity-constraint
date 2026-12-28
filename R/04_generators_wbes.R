# =============================================================================
# 04_generators_wbes.R: firms working around the grid (Enterprise Surveys)
#
# Memo: "26.8% of Cambodian firms own a generator, against 8.0% in
#        neighbouring Vietnam, Laos and Thailand; among direct exporters it
#        is 97.6%."
#
# The World Bank Enterprise Survey microdata cannot be redistributed. Register
# at https://www.enterprisesurveys.org and place the .dta files in
# data/restricted/enterprise_surveys/ (file names below).
#
# Cross-check: the unweighted shares printed below can be compared with the
# raw answer counts for c10 in the World Bank Microdata Library codebooks
# (e.g. Cambodia 2023: 213 of 519 firms = 41%; Lao PDR 2024: 6.9%;
# Thailand 2016: 1.7%). The memo uses the survey-weighted shares (wmedian),
# which are lower for Cambodia because small firms, which rarely own a
# generator, get larger weights.
# =============================================================================

source(here::here("R", "00_setup.R"))
library(haven)

es_dir <- file.path(restricted_dir, "enterprise_surveys")

surveys <- tribble(
  ~file,                                              ~country,     ~year, ~neighbour,
  "WB_Enterprise_Survey_Cambodia-2023-full-data.dta", "Cambodia",   2023,  FALSE,
  "Cambodia-2016-full-data.dta",                      "Cambodia",   2016,  FALSE,
  "Viet-Nam-2023-full-data.dta",                      "Vietnam",    2023,  TRUE,
  "Lao-PDR-2024-full-data.dta",                       "Laos",       2024,  TRUE,
  "Thailand-2016-full-data.dta",                      "Thailand",   2016,  TRUE,
  "Myanmar-2016-full-data.dta",                       "Myanmar",    2016,  FALSE,
  "Bangladesh-2022-full-data.dta",                    "Bangladesh", 2022,  FALSE
)

clean <- function(x) { x <- as.numeric(x); ifelse(x < 0, NA_real_, x) }   # -9, -8, -7 = missing / DK / N.A.
wshare <- function(cond, w) {
  ok <- !is.na(cond) & !is.na(w)
  if (sum(ok) == 0) return(NA_real_)
  weighted.mean(cond[ok], w[ok]) * 100
}

read_es <- function(file) {
  path <- require_file(file.path(es_dir, file),
    "Enterprise Survey microdata: register at enterprisesurveys.org and download the country file.")
  tryCatch(read_dta(path),
           error = function(e) readstata13::read.dta13(path, nonint.factors = FALSE,
                                                       convert.factors = FALSE))
}

gen_stats <- function(file, country, year, neighbour) {
  df  <- read_es(file)
  w   <- as.numeric(df$wmedian)
  c10 <- clean(df$c10)                                   # owns or shares a generator (1 = yes, 2 = no)
  gen <- ifelse(is.na(c10), NA, c10 == 1)
  d3c <- if ("d3c" %in% names(df)) clean(df$d3c) else rep(NA_real_, nrow(df))   # % of sales exported directly
  l1  <- clean(df$l1)                                    # permanent full-time employees
  b2b <- if ("b2b" %in% names(df)) clean(df$b2b) else rep(NA_real_, nrow(df))   # % foreign ownership
  c30a <- clean(df$c30a)                                 # electricity as obstacle (0-4)

  tibble(
    country, year, neighbour,
    n_firms                 = nrow(df),
    pct_generator_unweighted = mean(gen, na.rm = TRUE) * 100,
    pct_generator_all       = wshare(gen, w),
    pct_generator_exporters = wshare(ifelse(d3c > 10, gen, NA), w),   # direct exports > 10% of sales
    pct_generator_large     = wshare(ifelse(l1 >= 100, gen, NA), w),
    pct_generator_foreign   = wshare(ifelse(b2b >= 10, gen, NA), w),
    pct_elec_major_obstacle = wshare(ifelse(is.na(c30a), NA, c30a >= 3), w)
  )
}

gen <- pmap_dfr(surveys, gen_stats)
write_csv(gen, file.path(tab_dir, "04_generators_wbes.csv"))

cat("\n=== 04 Memo checks: generator ownership (survey-weighted, %) ===\n")
print(gen %>% mutate(across(where(is.double) & starts_with("pct"), ~ round(.x, 1))), width = Inf)

khm23 <- gen %>% filter(country == "Cambodia", year == 2023)
neigh <- gen %>% filter(neighbour)
check("Cambodia 2023: firms owning/sharing a generator", khm23$pct_generator_all,
      memo = "26.8", digits = 1)
check("Neighbours (VNM, LAO, THA), simple average", mean(neigh$pct_generator_all, na.rm = TRUE),
      memo = "8.0", digits = 1)
check("Cambodia 2023: direct exporters (>10% of sales)", khm23$pct_generator_exporters,
      memo = "97.6", digits = 1)
check("Cambodia 2023: large firms (100+ employees)", khm23$pct_generator_large, digits = 1)
check("Cambodia 2023: foreign-owned (10%+)", khm23$pct_generator_foreign, digits = 1)

# --- Figure -------------------------------------------------------------------
p <- gen %>%
  mutate(economy = paste0(country, " (", year, ")"),
         economy = fct_reorder(economy, pct_generator_all),
         is_khm23 = country == "Cambodia" & year == 2023) %>%
  ggplot(aes(economy, pct_generator_all, fill = is_khm23)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = sprintf("%.1f%%", pct_generator_all)), hjust = -0.15, size = 3.5, fontface = "bold") +
  scale_fill_manual(values = c(`TRUE` = "#E00025", `FALSE` = "#264653"), guide = "none") +
  scale_y_continuous(limits = c(0, 100), expand = expansion(mult = c(0, 0.05))) +
  coord_flip() +
  labs(title = "Firms owning or sharing a generator",
       x = NULL, y = "% of firms (survey-weighted)",
       caption = "Source: World Bank Enterprise Surveys, microdata.") + th
save_fig(p, "04_generator_ownership", w = 8, h = 4.5)
