# =============================================================================
# 05_finance.R: is finance the binding constraint? (HRV price and movements tests)
#
# Memo: "real lending rates averaging 8.5% since 2019 and a deposit-lending
#        spread of 9.2 points ... Growth does not respond to the lending rate
#        (r = 0.09, p = 0.64), and investment follows FDI instead (r = 0.63).
#        Firms finance 87% of investment internally, and 85% say they do not
#        need a loan."
#
# Data
#   - IMF Monetary and Financial Statistics: Cambodia USD lending and deposit
#     rates (data/raw/imf/IMF_MFS_Interest_Rate_KHM.csv). Cambodia's WDI
#     interest-rate series are blank because the economy is dollarized.
#   - Macro series: the LSE PP413 course database (data/restricted/, not
#     redistributable) if present; otherwise downloaded live from the World
#     Bank WDI API. Live WDI data are revised over time, so correlations can
#     differ slightly from the memo, which used the course database.
#   - Enterprise Survey 2023 microdata (data/restricted/enterprise_surveys/),
#     optional, for the "no need for a loan" share.
# =============================================================================

source(here::here("R", "00_setup.R"))

# --- Macro data: course database or WDI ----------------------------------------
course_db <- file.path(restricted_dir, "Course_Database_Newest.dta")

if (file.exists(course_db)) {
  cat("Using course database (as in the memo).\n")
  if (!exists("global_data")) global_data <- haven::read_dta(course_db)
  khm_macro <- global_data %>%
    filter(countrycodeiso == "KHM") %>%
    transmute(year,
              deflator   = wdi_ny_gdp_defl_kd_zg,
              gdp_growth = wdi_ny_gdp_mktp_kd_zg,
              gfcf_gdp   = wdi_ne_gdi_totl_zs,
              fdi_gdp    = wdi_bx_klt_dinv_wd_gd_zs)
} else {
  cat("Course database not found: downloading the same series from the WDI API.\n")
  if (!requireNamespace("WDI", quietly = TRUE)) install.packages("WDI")
  khm_macro <- WDI::WDI(country = "KH", start = 1990, end = 2024,
                        indicator = c(deflator   = "NY.GDP.DEFL.KD.ZG",
                                      gdp_growth = "NY.GDP.MKTP.KD.ZG",
                                      gfcf_gdp   = "NE.GDI.TOTL.ZS",
                                      fdi_gdp    = "BX.KLT.DINV.WD.GD.ZS")) %>%
    as_tibble() %>%
    select(year, deflator, gdp_growth, gfcf_gdp, fdi_gdp)
}

# --- IMF interest rates --------------------------------------------------------
imf_raw <- read_csv(require_file(file.path(raw_dir, "imf", "IMF_MFS_Interest_Rate_KHM.csv"),
  "Download from the IMF data portal (MFS_IR): Cambodia, lending and deposit rates, annual."),
  show_col_types = FALSE)
lending <- imf_raw %>% filter(str_detect(INDICATOR, regex("lending", ignore_case = TRUE))) %>%
  select(year = TIME_PERIOD, nominal_lending = OBS_VALUE)
deposit <- imf_raw %>% filter(str_detect(INDICATOR, regex("deposit", ignore_case = TRUE))) %>%
  select(year = TIME_PERIOD, nominal_deposit = OBS_VALUE)

khm <- khm_macro %>%
  left_join(lending, by = "year") %>%
  left_join(deposit, by = "year") %>%
  mutate(real_lending = ((1 + nominal_lending / 100) / (1 + deflator / 100) - 1) * 100,
         spread       = nominal_lending - nominal_deposit)

write_csv(khm, file.path(tab_dir, "05_finance_panel_khm.csv"))

# --- Price test ----------------------------------------------------------------
recent <- khm %>% filter(year >= 2019, !is.na(real_lending))
cat("\n=== 05 Memo checks: finance ===\n")
print(recent %>% select(year, nominal_lending, nominal_deposit, spread, real_lending) %>%
        mutate(across(-year, ~ round(.x, 1))))
check("Real lending rate, average since 2019 (%)", mean(recent$real_lending), memo = "8.5", digits = 1)
check("Deposit-lending spread 2023 (pp)", khm$spread[khm$year == 2023], memo = "9.2", digits = 1)

# --- Movements tests (1994 excluded: post-UNTAC outlier) -----------------------
mv <- khm %>% filter(year != 1994)
cor_str <- function(x, y) {
  ok <- complete.cases(x, y); ct <- cor.test(x[ok], y[ok])
  list(ct = ct, n = sum(ok),
       label = sprintf("r = %.2f, p = %.3f, n = %d", ct$estimate, ct$p.value, sum(ok)))
}
c_growth <- cor_str(mv$real_lending, mv$gdp_growth)
c_fdi    <- cor_str(mv$fdi_gdp,      mv$gfcf_gdp)
c_inv    <- cor_str(mv$real_lending, mv$gfcf_gdp)
check("Real lending rate vs GDP growth", c_growth$label, memo = "r = 0.09, p = 0.64")
check("FDI vs gross capital formation",  c_fdi$label,    memo = "r = 0.63")
check("Real lending rate vs gross capital formation", c_inv$label)
cat("  Note: the negative rate-investment correlation reflects parallel long-run trends\n",
    "       (rates falling, investment rising); FDI explains investment better.\n")

# --- Enterprise Survey 2023: why firms do not borrow ---------------------------
es_file <- file.path(restricted_dir, "enterprise_surveys", "WB_Enterprise_Survey_Cambodia-2023-full-data.dta")
if (file.exists(es_file)) {
  es  <- haven::read_dta(es_file)
  k17 <- as.numeric(es$k17); k17[k17 < 0] <- NA          # main reason for not applying (1 = no need)
  w   <- as.numeric(es$wmedian)
  check("ES 2023: firms with no need for a loan (%)",
        sum(w[k17 %in% 1], na.rm = TRUE) / sum(w, na.rm = TRUE) * 100, memo = "85", digits = 1)
} else {
  cat("  (Enterprise Survey microdata not found: skipping the 'no need' check.)\n")
}
check("ES 2023: investment financed internally (%)", 87,
      memo = "87; published WB ES indicator, typed in", digits = 0)

# --- Figures ---------------------------------------------------------------------
dual <- function(d, y1, y2, lab1, lab2, col1, col2, title, cs) {
  r1 <- range(d[[y1]], na.rm = TRUE); r2 <- range(d[[y2]], na.rm = TRUE)
  resc <- function(x) (x - r2[1]) / diff(r2) * diff(r1) + r1[1]
  ggplot(d, aes(year)) +
    geom_line(aes(y = .data[[y1]], colour = lab1), linewidth = 1.1) +
    geom_line(aes(y = resc(.data[[y2]]), colour = lab2), linewidth = 1.1, linetype = "longdash") +
    scale_y_continuous(name = lab1,
                       sec.axis = sec_axis(~ (. - r1[1]) / diff(r1) * diff(r2) + r2[1], name = lab2)) +
    scale_colour_manual(values = setNames(c(col1, col2), c(lab1, lab2))) +
    annotate("label", x = max(d$year) - 6, y = r1[2], label = cs$label, size = 3.5) +
    labs(title = title, x = NULL, colour = NULL,
         caption = "Source: IMF MFS (lending rate), World Bank WDI. 1994 excluded.") + th
}

p_growth <- dual(mv %>% filter(!is.na(real_lending), !is.na(gdp_growth)),
                 "real_lending", "gdp_growth", "Real lending rate (%)", "GDP growth (%)",
                 "#E00025", "#006400", "Cheaper finance did not produce faster growth", c_growth)
p_fdi <- dual(mv %>% filter(!is.na(fdi_gdp), !is.na(gfcf_gdp)),
              "fdi_gdp", "gfcf_gdp", "FDI net inflows (% GDP)", "Gross capital formation (% GDP)",
              "#006400", "#000080", "Investment follows FDI", c_fdi)
p_spread <- khm %>% filter(!is.na(spread)) %>%
  ggplot(aes(year)) +
  geom_ribbon(aes(ymin = nominal_deposit, ymax = nominal_lending), fill = "#E00025", alpha = 0.12) +
  geom_line(aes(y = nominal_lending, colour = "USD lending rate"), linewidth = 1.1) +
  geom_line(aes(y = nominal_deposit, colour = "USD deposit rate"), linewidth = 1.1) +
  geom_line(aes(y = spread, colour = "Spread"), linewidth = 0.9, linetype = "dashed") +
  scale_colour_manual(values = c("USD lending rate" = "#E00025", "USD deposit rate" = "#000080",
                                 "Spread" = "grey50")) +
  labs(title = "Cambodia: USD lending and deposit rates", x = NULL, y = "%", colour = NULL,
       caption = "Source: IMF Monetary and Financial Statistics.") + th

save_fig(p_growth, "05_lending_rate_vs_growth")
save_fig(p_fdi,    "05_fdi_vs_investment")
save_fig(p_spread, "05_rates_and_spread")
