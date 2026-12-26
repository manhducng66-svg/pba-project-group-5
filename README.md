# NVIDIA's Competitors and Suppliers Around Jensen Huang's Departure and Return

Team project for Programming for Business Analytics (ISS5066), Fall 2026, National Tsing Hua University.

**Team:** Nguyen Duc Manh, Ho Quynh Anh

## Question

Did competitors with a disclosed NVIDIA investment move differently from other competitors when Jensen Huang resigned and returned in November 2026, and did their stock prices move like those of NVIDIA's suppliers?

The study is descriptive. We describe how stock prices moved. We do not claim that Huang's departure or NVIDIA's investments caused the differences.

## Main results

The gap is the average abnormal return of the invested competitors (Intel, Marvell, Lumentum) minus that of the other competitors (AMD, Broadcom, Qualcomm, Arista, Ambarella). The benchmark is RSP, a fund that follows the whole market.

| Period | Gap (points) | 95% CI | Ordinary days or periods with a gap as large |
|---|---|---|---|
| Nov 23, Huang returns | +10.4 | +7.2 to +13.6 | 1 of 250 |
| Nov 12, Huang resigns | -5.9 | -11.0 to -0.8 | 11 of 250 |
| Nov 9-12, full departure period | -4.7 | -19.8 to +10.5 | 100 of 247 |

Compared with other chip stocks, the November 23 gap is about half as large (about 5 points).

## Files

| File | What it is |
|---|---|
| `report_analysis.R` | All R code for the results tables and figures |
| `data/all_prices.csv` | Daily stock prices used by the code |
| `report_output/` | Tables (csv) and figures (png) made by the code |

## How to run

1. Install R (we used version 4.6.2) and the packages:

   ```r
   install.packages(c("tidyverse", "broom", "jsonlite"))
   ```

2. Open the project folder and run:

   ```r
   source("report_analysis.R")
   ```

The code takes about one minute. It writes all tables and figures to `report_output/`.

## Data

The prices come from [Yahoo Finance](https://finance.yahoo.com). One row is one symbol on one trading day, from August 20, 2024 to December 1, 2026.

| Column | Meaning |
|---|---|
| `symbol` | Ticker (`%5EGSPC` is the S&P 500 and `%5ESOX` is the SOX chip index) |
| `date` | Trading day |
| `open` | Opening price |
| `close` | Closing price |
| `adjusted` | Closing price adjusted for dividends and stock splits |

There are 22 symbols: NVIDIA, the 14 companies in the study, Cisco, Hewlett Packard Enterprise, SK Hynix, two funds (RSP and XSD) and two indexes (S&P 500 and SOX). Each has 573 trading days, except SK Hynix (`SKHY`), which has 101.

If `data/all_prices.csv` is missing, the code downloads the prices again. The new numbers can be slightly different, because Yahoo changes past adjusted prices after dividends and stock splits.

## Where each result is in the report

| Report | File in `report_output/` |
|---|---|
| Table 5 | `headline.csv` |
| Table 6 | `companies.csv` |
| Table 7 | `open.csv` |
| Table 8 | `benchmarks.csv` |
| Table 9 | `company_lists.csv` |
| Table A1 | `sox_weights.csv` |
| Table A2 | `before_after.csv` |
| Table A3 | `correlation.csv`, `correlation_test.csv`, `correlation_without_nov23.csv` |
| Table A4 | `all_competitors.csv` |
| Table A5 | `market_model.csv` |
| Figure 1 | `fig_main.png` |
| Figure 2 | `fig_placebo.png` |
| Figure 3 | `fig_rebound.png` |
| Figure 4 | `fig_dag.png` |
| Section 4.4 (other benchmarks) | `open_benchmarks.csv` |
| Section 5.1 (chip stocks) | `chip_reaction.csv` |
| Section 5.2 | `leave_one_out.csv`, `left_out_companies.csv`, `marvell_lumentum_as_one.csv` |
| Section 5.3 | `suppliers_investment.csv`, `windows.csv` |
| Section 6.2 | `rebound_test.csv` |

Tables 1 to 4 describe the events, companies, investments and periods. They were written by hand from the sources listed in the report.
