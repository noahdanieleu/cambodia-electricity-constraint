# Expensive power and export diversification in Cambodia

Code and data behind a two-page policy memo, *Expensive industrial power will limit Cambodia's export diversification* ([memo/](memo/Noah_Daniel_Writing_Sample_Cambodia_Electricity.pdf)). The memo applies the Hausmann–Rodrik–Velasco growth diagnostics framework and argues that expensive electricity will increasingly constrain Cambodia's shift to more complex exports.

The analysis comes from a growth diagnostic of Cambodia prepared in the LSE course PP413 *Growth Diagnostics* (2026). This repository contains only my own parts of that work: electricity, plus the finance tests from the full diagnostic.

## Key findings

The memo is organised around the four HRV tests.

- **Price: power is expensive.** Cambodia's standard industrial tariff of 13.7 US cents/kWh is 1.7 times Vietnam's and above every peer. About 70% of 2024 supply depended on imports (23% imported power, 47% coal plants burning imported coal), and the cheapest import, Lao hydropower, already uses the full 325 MW of the existing link.
- **Movements: unclear.** Tariff changes do not move with GDP growth, but the tariff changed only a few times.
- **Bypassing: partly.** 26.8% of firms own a generator, against 8.0% in neighbouring countries (97.6% of direct exporters). But outages hit a similar share of firms as in Vietnam and Laos, and few firms call electricity a major obstacle, as expected when the surveyed firms mostly need little power.
- **Camels and hippos: exports avoid power-hungry products.** Garments, footwear and travel goods contributed 48% of export growth since 2000. Five of six peers export more electricity-intensive baskets, and the Atlas Strategic Bets are almost twice as electricity-intensive as today's basket (0.87 vs 0.46).
- **Political economy.** EDC buys from independent producers but sells at regulated tariffs, so rooftop solar is capped (30 MW a year) and charged a compensation tariff, while utility-scale solar grew by 410 MW in 2025.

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
│   ├── 05_finance.R              HRV price and movements tests for finance (full diagnostic)
│   ├── 06_peer_selection_world.R robustness: global clustering of peers (Morocco)
│   └── 07_peer_basket_intensity.R exploratory: export-basket intensity vs power price across peers
├── data/
│   ├── raw/                      public data included in the repository
│   └── restricted/               licensed data, not included (see its README)
├── output/                       figures and tables created by the scripts
└── memo/                         LaTeX source, PDF and Figure 1
```

## Reproducing the results

1. Clone the repository and open `cambodia-electricity-constraint.Rproj` in RStudio.
2. For scripts 02, 04, 05 and 06, add the restricted data described in [data/restricted/README.md](data/restricted/README.md). Scripts 01 and 03 run with the data in the repository alone.
3. Run `source("run_all.R")`. Each script prints a **Memo checks** block that compares its results with the numbers in the memo. Scripts whose data are missing are skipped with a message.

Requires R 4.1 or later. Script 03 queries the Atlas API on its first run if the trade data file is missing.

## Where each number in the memo comes from

| Memo claim | Value | Script / source |
|---|---|---|
| Industrial tariff, Cambodia vs Vietnam | 13.7 vs 8.1 cents/kWh, 1.7× | `01_tariffs_peers.R`; EAC 2025 report, p. 39 |
| Tariffs of Thailand, Morocco, Sri Lanka, Bangladesh, Laos | 10.8, 10.8, 12.8, 9.4, 8.8 | `01_tariffs_peers.R` (Climatescope) |
| Peer selection; Morocco as a close match outside Asia | Sri Lanka 6/6 specifications; Morocco 5/6 | `06_peer_selection_world.R`; PP413 report, p. 60 |
| Tariff frozen since 2020; 18.4 cents in 2016 | 13.7 cents, 2020–2025 | `02_supply_bottleneck.R`; EAC reports; PP413 report, pp. 21–22 |
| Supply nearly tripled since 2016, to 20 TWh in 2024 | 7.0 → 20.0 TWh | EAC 2025 report, pp. 35–36 |
| Imported power; coal | 23%; 47% of 2024 supply (about 70% import-dependent) | EAC 2025, p. 35; EAC 2024, pp. 77–78; PP413 report, p. 22 (imported coal) |
| Lao hydropower fills the 325 MW link | 2,855.69 GWh = 325 MW × 8,784 h (2024) | `02_supply_bottleneck.R`; EAC 2024, p. 77; PP413 report, p. 22 |
| 1,800 MW Lao coal PPA signed; 500 kV line unfinished | – | EAC 2025 report, pp. 22–23, 32 |
| Tariff changes vs GDP growth | r = 0.25, p = 0.28 | `02_supply_bottleneck.R` (see note) |
| Generator ownership: all firms; neighbours; direct exporters | 26.8%; 8.0%; 97.6% | `04_generators_wbes.R` |
| Firms with outages; electricity a major obstacle | 43%; 11.6% (lower than every neighbour) | `04_generators_wbes.R` |
| Rooftop solar | 164 MW, 3% of capacity (2025) | EAC 2025 report, p. 81 |
| Garments, footwear, travel goods: share of export growth | 48% (2000–2024); tyres 3.4%, gold 2.2% | `03_electricity_intensity.R` |
| Strategic Bets vs export basket | 0.87 vs 0.46 | `03_electricity_intensity.R` |
| Five of six peers have more electricity-intensive baskets | Cambodia 0.46; peers 0.12–1.44 | `07_peer_basket_intensity.R` |
| Utility-scale solar | +410 MW to 1,207 MW (2025) | EAC 2025 report, p. 82 |
| Rooftop cap; compensation tariff; LNG costs | 30 MW a year; 3.7–6.0 cents; about 12 cents generation | IEEFA (2026); EAC 2025 report, p. 41 |
| A 100 MW cap would be about 7% of supply growth | 157.7 GWh ÷ 2,266 GWh (2025, rooftop excluded) | EAC 2025 report, pp. 35, 81 |
| Lao hydropower vs Lao coal | about 6 vs 7.7 cents/kWh | PP413 report, p. 20; VOD (2019) |

**Differences from the PP413 report.** Some figures in the memo differ from the team report because the code here updates them: the electricity intensities (see the reconstruction note above); the tariff–growth correlation (the report's r = 0.09, p = 0.64 are the values of the finance test, so they were most likely copied there by mistake); and generator ownership (report: 8.5% for neighbours and 96.2% for exporters; script 04: 8.0% and 97.6%, survey-weighted). The report also explains the Laos bottleneck with the 325 MW link, which the memo now follows.

**Note on Climatescope's Cambodia figures.** For 2019–2023, Climatescope's "industrial" price for Cambodia (15.8–15.9 cents) equals EDC's commercial MV tariff, and its "commercial" price equals EDC's industrial MV tariff (13.7–14.7 cents); the labels appear to be swapped. Its 2024 industrial price of 17.9 cents matches no EDC tariff. The scripts therefore use EDC's published tariffs for Cambodia (EAC reports) and Climatescope for the peers. Since Climatescope's own figure is higher, the memo's 1.7× is conservative.

**Note on the tariff–growth test.** EDC's industrial MV tariffs are published from 2016. Values for 2003–2015 in `02_supply_bottleneck.R` are estimates based on EAC tariff formulas, so the correlation is indicative only.

**Morocco (Enterprise Surveys, published indicators, 2023).** 2.8% of firms own a generator, 10.9% experience outages, and 21.7% call electricity a major obstacle (enterprisesurveys.org). Cambodian firms own generators almost ten times as often, while fewer of them call electricity a major obstacle.

**Note on generator ownership.** `04_generators_wbes.R` reproduces the memo's 26.8% exactly from the microdata (survey-weighted with `wmedian`). It also prints unweighted shares, which match the raw answer counts in the World Bank Microdata Library codebooks (Cambodia 2023: 41%; Lao PDR 2024: 6.9%; Thailand 2016: 1.7%).

## Data sources

| Data | Publisher | In repository |
|---|---|---|
| Input-output Use tables, 2017 | US Bureau of Economic Analysis | yes |
| HS–NAICS export concordance, 2017 | US Census Bureau | yes |
| Trade data and Strategic Bets, HS92 | Harvard Growth Lab, Atlas of Economic Complexity (CC0) | yes / created via API |
| Electricity tariffs, generation, imports | Electricity Authority of Cambodia, annual reports 2003–2025 | typed into the scripts |
| Electricity prices of peers | BloombergNEF Climatescope 2025 | typed into the script |
| Structural indicators for peer clustering | LSE PP413 course database (WDI-based) | no (course data) |
| USD lending and deposit rates | IMF Monetary and Financial Statistics | yes |
| Macro series | World Bank WDI | via API, or course database |
| Firm-level data | World Bank Enterprise Surveys | no (licence) |
| Coal imports, HS 2701 | UN Comtrade | no |

## Citation

Daniel, N. (2026). *Expensive industrial power will limit Cambodia's export diversification.* Policy memo and replication code. https://github.com/noahdanieleu/cambodia-electricity-constraint

Code: MIT licence. Data remain subject to their publishers' terms.
