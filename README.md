# Expensive power and export diversification in Cambodia

Code and data behind a two-page policy memo, *Expensive industrial power will limit Cambodia's export diversification* ([memo/](memo/Noah_Daniel_Writing_Sample_Cambodia_Electricity.pdf)). The memo applies the Hausmann–Rodrik–Velasco growth diagnostics framework and argues that electricity is set to become a binding constraint on Cambodia's growth, while access to finance is not.

The analysis comes from a growth diagnostic of Cambodia prepared in the LSE course PP413 *Growth Diagnostics* (2026). This repository contains only my own parts of that work: electricity, plus the finance tests the memo cites.

## Key findings

- **Power is expensive.** Cambodia's industrial tariff of 13.7 US cents/kWh (2024) is 1.7 times Vietnam's and the highest among its peers.
- **The cause is a transmission bottleneck.** Imports of cheap Lao hydropower already max out the 325 MW Don Sahong supply. As demand grew from 3.5 to 20 TWh, imports stayed at 3–5 TWh and imported coal filled the gap (51% of domestic generation in 2024).
- **So far, exports have avoided electricity-heavy products.** Garments, travel goods and rice drove export growth.
- **The next products need more power.** The Growth Lab's Strategic Bets products for Cambodia are almost twice as electricity-intensive as today's export basket (mean 0.87 vs 0.46).
- **Finance is not binding.** Growth does not respond to the real lending rate, investment follows FDI, and 85% of firms say they do not need a loan.

![Electricity intensity of Cambodia's exports vs its Strategic Bets products](memo/fig1.png)

*Figure 1. Electricity intensity of Cambodia's 2024 exports (export-weighted) and of the Strategic Bets products (balanced portfolio). 1 = US economy average.*

## Method: product-level electricity intensity

1. For each US industry, the share of electricity (BEA commodity 221100) in total intermediate inputs, from the BEA 2017 detailed Use table (after redefinitions, producer prices), aggregated to NAICS 3-digit level.
2. Divided by the economy-wide share, so that 1 = US average.
3. Each HS 4-digit product is assigned the NAICS3 industry that most of its HS10 lines map to in the US Census export concordance (2017).
4. The measure is merged with Cambodia's exports from the Atlas of Economic Complexity (HS92, 4-digit, via the Atlas API) and with the Atlas Strategic Bets list (balanced portfolio). 99.5% of 2024 export value is matched.

US input-output coefficients are used as a technological benchmark, the standard approach following Rajan and Zingales (1998). They measure how electricity-intensive a product is in general, not how much electricity Cambodian firms use.

**Reconstruction note.** The original code for this measure was lost. `R/03_electricity_intensity.R` rebuilds it from the method described in the PP413 report. The results reproduce the report's pattern, but the means differ (report: 0.595 for the basket and 0.782 for Strategic Bets; reconstruction: 0.46 and 0.87). The likely reasons are that semiconductors enter through the whole electronics industry (NAICS 334), and that the Atlas has since revised its data and opportunity list. The memo uses the reconstructed, reproducible numbers.

## Repository structure

```
├── run_all.R                     run everything; prints memo checks
├── R/
│   ├── 00_setup.R                paths, theme, helpers
│   ├── 01_tariffs_peers.R        industrial tariffs vs peers
│   ├── 02_supply_bottleneck.R    supply, imports, coal, tariff tests (EAC reports)
│   ├── 03_electricity_intensity.R  product-level electricity intensity, Figure 1
│   ├── 04_generators_wbes.R      generator ownership (Enterprise Surveys)
│   └── 05_finance.R              HRV price and movements tests for finance
├── data/
│   ├── raw/                      public data included in the repository
│   └── restricted/               licensed data, not included (see its README)
├── output/                       figures and tables created by the scripts
└── memo/                         LaTeX source, PDF and Figure 1
```

## Reproducing the results

1. Clone the repository and open `cambodia-electricity-constraint.Rproj` in RStudio.
2. For scripts 02, 04 and 05, add the restricted data described in [data/restricted/README.md](data/restricted/README.md). Scripts 01 and 03 run with the data in the repository alone.
3. Run `source("run_all.R")`. Each script prints a **Memo checks** block that compares its results with the numbers in the memo. Scripts whose data are missing are skipped with a message.

Requires R 4.1 or later. Script 03 queries the Atlas API on its first run if the trade data file is missing.

## Where each number in the memo comes from

| Memo claim | Value | Script |
|---|---|---|
| Industrial tariff, Cambodia vs Vietnam | 13.7 vs 8.1 cents/kWh, 1.7× | `01_tariffs_peers.R` |
| Tariffs of Thailand, Sri Lanka, Bangladesh, Laos | 10.8, 12.8, 9.4, 8.8 | `01_tariffs_peers.R` |
| Tariff frozen since 2020 | 13.7 cents, 2020–2024 | `02_supply_bottleneck.R` |
| Lao hydropower, cheapest imported source | about 6 cents/kWh (2025 SPPA) | `02_supply_bottleneck.R`, cost comparison (T11.5) |
| Imports max out the 325 MW Don Sahong supply | 2,872 GWh vs 2,847 GWh (2024) | `02_supply_bottleneck.R` |
| Demand 3.5 → 20 TWh; imports 3–5 TWh | 2012–2024; 2019–2024 | `02_supply_bottleneck.R` |
| Coal share of domestic generation | 51% (2024) | `02_supply_bottleneck.R` |
| Tariff changes vs GDP growth | r = 0.25, p = 0.28 | `02_supply_bottleneck.R` (T5.4) |
| Growth contributions: garments, travel goods, rice > 6%; tyres 3.4%, gold 2.2% | 2000–2024 | `03_electricity_intensity.R` |
| Strategic Bets vs export basket | 0.87 vs 0.46 | `03_electricity_intensity.R` |
| Generator ownership: all firms; neighbours; direct exporters | 26.8%; 8.0%; 97.6% (see note) | `04_generators_wbes.R` |
| Real lending rate; spread | average 8.5% since 2019; 9.2 pp (2023) | `05_finance.R` |
| Lending rate vs GDP growth | r = 0.09, p = 0.64 | `05_finance.R` |
| FDI vs investment | r = 0.63 | `05_finance.R` |
| Firms with no need for a loan | 85% | `05_finance.R` |
| Investment financed internally | 87% | World Bank Enterprise Surveys, published indicator |
| LDC graduation 2029; Prey Lang; Vanco Industries | – | references in the memo |

**Note on generator ownership.** `04_generators_wbes.R` reproduces the memo's 26.8% exactly from the microdata (survey-weighted with `wmedian`). It also prints unweighted shares, which match the raw answer counts in the World Bank Microdata Library codebooks (Cambodia 2023: 41%; Lao PDR 2024: 6.9%; Thailand 2016: 1.7%).

## Data sources

| Data | Publisher | In repository |
|---|---|---|
| Input-output Use tables, 2017 | US Bureau of Economic Analysis | yes |
| HS–NAICS export concordance, 2017 | US Census Bureau | yes |
| Trade data and Strategic Bets, HS92 | Harvard Growth Lab, Atlas of Economic Complexity (CC0) | yes / created via API |
| Electricity tariffs, generation, imports | Electricity Authority of Cambodia, annual reports 2003–2024 | typed into the scripts |
| Electricity prices of peers | BloombergNEF Climatescope 2025 | typed into the script |
| USD lending and deposit rates | IMF Monetary and Financial Statistics | yes |
| Macro series | World Bank WDI | via API, or course database |
| Firm-level data | World Bank Enterprise Surveys | no (licence) |
| Coal imports, HS 2701 | UN Comtrade | no |

## Citation

Daniel, N. (2026). *Expensive industrial power will limit Cambodia's export diversification.* Policy memo and replication code. https://github.com/USERNAME/cambodia-electricity-constraint

Code: MIT licence. Data remain subject to their publishers' terms.
