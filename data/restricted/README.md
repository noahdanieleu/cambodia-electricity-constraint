# Restricted data (not on GitHub)

These files are needed by some scripts but may not be redistributed. Download them yourself and place them here:

| Path | Used by | How to get it |
|---|---|---|
| `enterprise_surveys/WB_Enterprise_Survey_Cambodia-2023-full-data.dta` and the other country files listed in `R/04_generators_wbes.R` | 04, 05 | Register at [enterprisesurveys.org](https://www.enterprisesurveys.org) and request the microdata |
| `comtrade/Coal_imports.csv` | 02 | [UN Comtrade](https://comtradeplus.un.org): reporter Cambodia, flow Import, HS 2701, annual 2014–2024 |
| `Course_Database_Newest.dta` | 05 (optional) | LSE PP413 course database. If missing, script 05 downloads the same series from the WDI API |
