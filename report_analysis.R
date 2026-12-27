# ==============================================================================
# Stock Market Responses to Jensen Huang's Departure and Return:
# Evidence from NVIDIA's Competitors and Suppliers
# Programming for Business Analytics (ISS5066), Fall 2026
# ==============================================================================

# ==============================================================================
# PART 0. SETUP AND DATA DOWNLOAD
# ==============================================================================

# ---- 0.1 Packages and style --------------------------------------------------
# install.packages(c("tidyverse", "broom", "jsonlite"))
library(tidyverse)
library(broom)
library(jsonlite)

dir.create("data", showWarnings = FALSE)
dir.create("output", showWarnings = FALSE)

comp_blue    <- "#257de0"
supplier_org <- "#f47230"
theme_set(
  theme_minimal(base_size = 12) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major = element_line(color = "#e7e7e7", linewidth = 0.3),
          axis.text  = element_text(color = "#666666"),
          axis.title = element_text(color = "#666666"),
          legend.position = "top", legend.title = element_blank())
)

signed <- function(x) sprintf("%+.1f", x)

save_table <- function(x, name) {
  cat("\n", name, "\n", sep = "")
  print(as.data.frame(x), row.names = FALSE, right = FALSE)
  write_excel_csv(x, file.path("output", paste0(name, ".csv")))
  invisible(x)
}

# ---- 0.2 Companies and groups ------------------------------------------------
companies <- tribble(
  ~symbol, ~company,    ~role,        ~invested,
  "AMD",   "AMD",       "Competitor", FALSE,
  "AVGO",  "Broadcom",  "Competitor", FALSE,
  "QCOM",  "Qualcomm",  "Competitor", FALSE,
  "ANET",  "Arista",    "Competitor", FALSE,
  "AMBA",  "Ambarella", "Competitor", FALSE,
  "INTC",  "Intel",     "Competitor", TRUE,
  "MRVL",  "Marvell",   "Competitor", TRUE,
  "LITE",  "Lumentum",  "Competitor", TRUE,
  "TSM",   "TSMC",      "Supplier",   FALSE,
  "MU",    "Micron",    "Supplier",   FALSE,
  "FN",    "Fabrinet",  "Supplier",   FALSE,
  "AMKR",  "Amkor",     "Supplier",   FALSE,
  "COHR",  "Coherent",  "Supplier",   TRUE,
  "GLW",   "Corning",   "Supplier",   TRUE
)
group_levels <- c("Competitors, no investment", "Competitors, NVIDIA investment",
                  "Suppliers, no investment", "Suppliers, NVIDIA investment")
companies <- companies |>
  mutate(group = paste0(role, "s, ", if_else(invested, "NVIDIA", "no"), " investment"),
         group = factor(group, levels = group_levels))

comp_no  <- companies$symbol[companies$role == "Competitor" & !companies$invested]
comp_inv <- companies$symbol[companies$role == "Competitor" &  companies$invested]
sup_no   <- companies$symbol[companies$role == "Supplier"   & !companies$invested]
sup_inv  <- companies$symbol[companies$role == "Supplier"   &  companies$invested]

# ---- 0.3 Data download -------------------------------------------------------
price_file <- "data/all_prices.csv"
base_url   <- "https://query1.finance.yahoo.com/v8/finance/chart/"
symbols <- c("RSP", "XSD", "%5EGSPC", "%5ESOX",
             "NVDA",
             "AMD", "AVGO", "QCOM", "ANET", "AMBA",
             "INTC", "MRVL", "LITE",
             "TSM", "MU", "FN", "AMKR",
             "COHR", "GLW",
             "CSCO", "HPE", "SKHY")
options(HTTPUserAgent = "Mozilla/5.0", timeout = 60)

get_prices <- function(symbol) {
  secs <- function(x) as.integer(as.POSIXct(x, tz = "UTC"))
  address <- paste0(base_url, symbol, "?period1=", secs("2024-08-20"),
                    "&period2=", secs("2026-12-02"), "&interval=1d")
  temp <- tempfile(fileext = ".json")
  download.file(address, temp, quiet = TRUE, mode = "wb")
  res <- fromJSON(temp, simplifyVector = FALSE)$chart$result[[1]]
  to_num <- function(x) map_dbl(x, \(v) if (is.null(v)) NA_real_ else as.numeric(v))
  quote <- res$indicators$quote[[1]]
  tibble(symbol   = symbol,
         date     = as.Date(as.POSIXct(to_num(res$timestamp), origin = "1970-01-01", tz = "UTC")),
         open     = to_num(quote$open),
         close    = to_num(quote$close),
         adjusted = to_num(res$indicators$adjclose[[1]]$adjclose))
}

get_with_retry <- function(symbol) {
  for (attempt in 1:3) {
    out <- tryCatch(get_prices(symbol), error = function(e) e)
    if (!inherits(out, "error")) {
      message(symbol, ": ", nrow(out), " days")
      Sys.sleep(1)
      return(out)
    }
    if (attempt < 3) Sys.sleep(5 * attempt)
  }
  stop("Could not download ", symbol, ": ", conditionMessage(out), call. = FALSE)
}

if (!file.exists(price_file)) {
  map(symbols, get_with_retry) |>
    list_rbind() |>
    write_csv(price_file)
}

# ---- 0.4 Prices and returns --------------------------------------------------
prices <- read_csv(price_file, show_col_types = FALSE) |>
  drop_na(adjusted) |>
  arrange(symbol, date)

returns <- prices |>
  mutate(ret = 100 * (adjusted / lag(adjusted) - 1), .by = symbol) |>
  drop_na(ret)

# ---- 0.5 Periods -------------------------------------------------------------
est_start <- as.Date("2025-11-01")
est_end   <- as.Date("2026-10-30")
windows <- tribble(
  ~period,    ~label,                    ~start,       ~end,
  "Nov 23",   "Nov 23, Huang returns",   "2026-11-23", "2026-11-23",
  "Nov 12",   "Nov 12, Huang resigns",   "2026-11-12", "2026-11-12",
  "Nov 9-12", "Nov 9-12, all four days", "2026-11-09", "2026-11-12"
) |>
  mutate(across(c(start, end), as.Date))
periods <- windows$period
label_of <- function(p) windows$label[match(p, windows$period)]

# ---- 0.6 Benchmarks, including SOX without NVIDIA ----------------------------
sox_ratio <- prices |>
  filter(symbol %in% c("NVDA", "%5ESOX")) |>
  select(symbol, date, adjusted) |>
  pivot_wider(names_from = symbol, values_from = adjusted) |>
  arrange(date) |>
  mutate(ratio = NVDA / `%5ESOX`)
ratio_on <- function(d) sox_ratio$ratio[match(d, sox_ratio$date)]
sox_starts <- tribble(
  ~from,        ~start_date,  ~start_weight,
  "2024-09-23", "2024-08-30", 0.1200,
  "2024-12-23", "2024-11-29", 0.1200,
  "2025-03-24", "2025-02-28", 0.1200,
  "2025-06-23", "2025-05-30", 0.1200,
  "2025-09-22", "2025-08-29", 0.1200,
  "2025-12-22", "2025-11-28", 0.1200,
  "2026-03-23", "2026-05-01", 0.1023,
  "2026-06-22", "2026-06-30", 0.1034,
  "2026-09-21", "2026-09-30", 0.1135
) |>
  mutate(across(c(from, start_date), as.Date))
sox_weight <- sox_ratio |>
  mutate(q = pmax(findInterval(as.numeric(date), as.numeric(sox_starts$from)), 1),
         w = sox_starts$start_weight[q] / ratio_on(sox_starts$start_date[q]) * lag(ratio)) |>
  select(date, w)

bench_levels <- c("RSP", "S&P 500", "SOX", "SOX without NVIDIA", "XSD")
bench_returns <- returns |>
  filter(symbol %in% c("RSP", "%5EGSPC", "%5ESOX", "NVDA", "XSD")) |>
  select(symbol, date, ret) |>
  pivot_wider(names_from = symbol, values_from = ret) |>
  inner_join(sox_weight, by = "date") |>
  transmute(date, RSP, `S&P 500` = `%5EGSPC`, SOX = `%5ESOX`,
            `SOX without NVIDIA` = (`%5ESOX` - w * NVDA) / (1 - w), XSD) |>
  drop_na() |>
  pivot_longer(-date, names_to = "benchmark", values_to = "bench_ret") |>
  mutate(benchmark = factor(benchmark, levels = bench_levels))

# ---- 0.7 Abnormal returns ----------------------------------------------------
market_fit <- function(d) lm(ret ~ bench_ret, data = filter(d, between(date, est_start, est_end)))

ar_all <- returns |>
  filter(!symbol %in% c("RSP", "%5EGSPC", "%5ESOX", "XSD")) |>
  select(symbol, date, ret) |>
  inner_join(bench_returns, by = "date", relationship = "many-to-many") |>
  group_by(symbol, benchmark) |>
  group_modify(\(d, key) mutate(d, ar = ret - predict(market_fit(d), newdata = d))) |>
  ungroup()

car_of <- function(p, bench = "RSP") {
  w <- filter(windows, period == p)
  ar_all |>
    filter(benchmark == bench, between(date, w$start, w$end)) |>
    summarize(raw = 100 * (prod(1 + ret / 100) - 1), AR = sum(ar), .by = symbol) |>
    left_join(companies, by = "symbol") |>
    mutate(period = p)
}

daily_gap <- function(a, b = NULL, bench = "RSP") {
  x <- filter(ar_all, benchmark == bench)
  avg <- function(s) x |> filter(symbol %in% s) |> summarize(ar = mean(ar), .by = date) |> arrange(date)
  out <- avg(a)
  if (!is.null(b)) out$ar <- out$ar - avg(b)$ar
  out
}

# ---- 0.8 Placebo test --------------------------------------------------------
day_parts <- prices |>
  mutate(full       = 100 * (adjusted / lag(adjusted) - 1),
         at_open    = 100 * (open * adjusted / close / lag(adjusted) - 1),
         after_open = 100 * (close / open - 1), .by = symbol) |>
  drop_na(full)

as_table <- function(part) {
  day_parts |>
    filter(symbol != "SKHY") |>
    select(date, symbol, value = all_of(part)) |>
    pivot_wider(names_from = symbol, values_from = value) |>
    arrange(date) |>
    column_to_rownames("date") |>
    as.matrix()
}
parts <- c(full = "full", at_open = "at_open", after_open = "after_open") |> map(as_table)
trading_days  <- as.Date(rownames(parts$full))
last_ordinary <- match(est_end, trading_days)

bench_name <- c(RSP = "RSP", `S&P 500` = "%5EGSPC", SOX = "%5ESOX", XSD = "XSD")
sox_ex <- bench_returns |> filter(benchmark == "SOX without NVIDIA") |> arrange(date)
bench_values <- function(bench, part) {
  if (bench == "SOX without NVIDIA") {
    if (part != "full") stop("SOX without NVIDIA is only available for full days")
    sox_ex$bench_ret[match(trading_days, sox_ex$date)]
  } else {
    parts[[part]][, bench_name[[bench]]]
  }
}

window_ar <- function(first, len, skip, bench, symbols, part = "full") {
  fit_rows <- (first - skip - 249):(first - skip)
  rows     <- first:(first + len - 1)
  x <- bench_values(bench, part)
  y <- parts[[part]][, symbols, drop = FALSE]
  b <- matrix(coef(lm(y[fit_rows, , drop = FALSE] ~ x[fit_rows])), nrow = 2)
  out <- y[rows, , drop = FALSE] - cbind(1, x[rows]) %*% b
  colnames(out) <- symbols
  out
}

gap_weights <- function(a, b) {
  c(setNames(rep(1 / length(a), length(a)), a), setNames(rep(-1 / length(b), length(b)), b))
}

ordinary_gaps <- function(weights, p, bench = "RSP", part = "full") {
  w      <- filter(windows, period == p)
  first  <- match(w$start, trading_days)
  len    <- match(w$end, trading_days) - first + 1
  starts <- (last_ordinary - 249):(last_ordinary - len + 1)
  one <- function(i) sum(window_ar(i, len, first - last_ordinary, bench, names(weights), part) %*% weights)
  list(event = one(first), ordinary = map_dbl(starts, one))
}

placebo <- function(weights, p, bench = "RSP", part = "full") {
  g <- ordinary_gaps(weights, p, bench, part)
  tibble(gap = g$event, count = sum(abs(g$ordinary) >= abs(g$event)), total = length(g$ordinary),
         placebo = sprintf("%d of %d", count, total))
}

# ---- 0.9 Group comparison ----------------------------------------------------
compare <- function(a, b, p, bench = "RSP") {
  d <- car_of(p, bench) |>
    filter(symbol %in% c(a, b)) |>
    mutate(first = as.integer(symbol %in% a))
  est <- tidy(lm(AR ~ first, data = d), conf.int = TRUE) |> filter(term == "first")
  bind_cols(tibble(period = p, mean_a = mean(d$AR[d$first == 1]), mean_b = mean(d$AR[d$first == 0]),
                   ci_low = est$conf.low, ci_high = est$conf.high),
            placebo(gap_weights(a, b), p, bench))
}


# ---- 0.10 Shared functions ---------------------------------------------------
days_between <- function(from, to) sum(between(trading_days, as.Date(from), as.Date(to)))

period_wide <- function(d) {
  d |>
    pivot_wider(names_from = period, values_from = c(raw, AR)) |>
    transmute(Group = group, Company = company,
              `Return, Nov 9-12` = signed(`raw_Nov 9-12`), `AR, Nov 9-12` = signed(`AR_Nov 9-12`),
              `Return, Nov 12`   = signed(`raw_Nov 12`),   `AR, Nov 12`   = signed(`AR_Nov 12`),
              `Return, Nov 23`   = signed(`raw_Nov 23`),   `AR, Nov 23`   = signed(`AR_Nov 23`))
}
company_rows <- map(periods, car_of) |>
  list_rbind() |>
  filter(symbol == "NVDA" | !is.na(group)) |>
  mutate(company = coalesce(company, "NVIDIA"), group = coalesce(as.character(group), "NVIDIA")) |>
  select(group, company, period, raw, AR)
average_rows <- company_rows |>
  filter(group != "NVIDIA") |>
  summarize(raw = mean(raw), AR = mean(AR), .by = c(group, period)) |>
  mutate(company = "Average")


# ==============================================================================
# PART 1. TABLES AND FIGURES IN THE MAIN TEXT
# ==============================================================================

# ---- FIGURE 1. Company-Level Abnormal Returns (RSP) --------------------------
panel_levels <- str_replace(group_levels, ", ", ",\n")
fig1_data <- map(c("Nov 23", "Nov 12"), car_of) |>
  list_rbind() |>
  filter(!is.na(group)) |>
  mutate(day     = factor(if_else(period == "Nov 23", "Return (Nov 23)", "Resignation (Nov 12)"),
                          levels = c("Return (Nov 23)", "Resignation (Nov 12)")),
         panel   = factor(str_replace(group, ", ", ",\n"), levels = panel_levels),
         company = factor(company, levels = rev(companies$company)))
fig1_avg <- fig1_data |> summarize(AR = mean(AR), .by = c(day, panel, role))
fig1_data <- fig1_data |>
  mutate(side = if_else(AR < mean(AR), 1.45, -0.45), .by = c(day, panel))

figure_1 <- ggplot(fig1_data, aes(AR, company, color = role)) +
  geom_vline(xintercept = 0, color = "#c2c2c2") +
  geom_vline(data = fig1_avg, aes(xintercept = AR, color = role), linetype = "dashed", show.legend = FALSE) +
  geom_point(aes(shape = invested), size = 3, stroke = 1.2, fill = "white") +
  geom_text(aes(label = signed(AR), hjust = side), color = "#444444", size = 3.1, show.legend = FALSE) +
  facet_grid(panel ~ day, scales = "free", space = "free_y") +
  scale_color_manual(values = c(Competitor = comp_blue, Supplier = supplier_org)) +
  scale_shape_manual(values = c(`TRUE` = 19, `FALSE` = 21),
                     labels = c(`TRUE` = "NVIDIA investment", `FALSE` = "No NVIDIA investment")) +
  scale_x_continuous(expand = expansion(mult = c(0.15, 0.24))) +
  scale_y_discrete(expand = expansion(add = 0.6)) +
  theme(strip.text.y = element_text(angle = 0, hjust = 0, color = "#444444"),
        strip.text.x = element_text(face = "bold")) +
  labs(x = "Abnormal return (percentage points)", y = NULL)
print(figure_1)
ggsave("output/figure_1_company_abnormal_returns.png", figure_1, width = 9, height = 6.4, dpi = 300, bg = "white")


# ---- TABLE 5. Abnormal Return Differences Between Groups ---------------------
table_5_raw <- bind_rows(
  map(periods, \(p) compare(comp_inv, comp_no, p)) |> list_rbind() |>
    mutate(comparison = "Invested competitors compared with other competitors"),
  map(periods, \(p) compare(comp_inv, sup_no, p)) |> list_rbind() |>
    mutate(comparison = "Invested competitors compared with suppliers")
)
table_5 <- table_5_raw |>
  transmute(Comparison = comparison, Period = label_of(period), Invested = signed(mean_a),
            `Comparison group` = signed(mean_b), Gap = signed(gap),
            `95% interval of the gap` = paste(signed(ci_low), "to", signed(ci_high)),
            `Ordinary days with a gap as large` = placebo)
save_table(table_5, "table_05_group_gaps")


# ---- TABLE 6. Company-Level Returns and Abnormal Returns ---------------------
table_6 <- bind_rows(company_rows, average_rows) |>
  filter(group != "Suppliers, NVIDIA investment") |>
  period_wide() |>
  arrange(match(Group, c("NVIDIA", group_levels[c(2, 1, 3)])), Company == "Average", str_to_lower(Company))
save_table(table_6, "table_06_company_returns")


# ---- FIGURE 2. Gaps on Placebo Days and Periods ------------------------------
fig2_levels <- c("Return (Nov 23)", "Resignation (Nov 12)", "Departure (Nov 9-12)")
fig2_gaps <- map(periods, \(p) ordinary_gaps(gap_weights(comp_inv, comp_no), p))
fig2_data <- map2(fig2_gaps, fig2_levels, \(g, n) tibble(panel = n, gap = g$ordinary)) |>
  list_rbind() |>
  mutate(panel = factor(panel, levels = fig2_levels))
fig2_actual <- tibble(panel = factor(fig2_levels, levels = fig2_levels), gap = map_dbl(fig2_gaps, "event"))

figure_2 <- ggplot(fig2_data, aes(gap)) +
  geom_histogram(binwidth = 1, boundary = 0, fill = "#84b9f3", color = "white") +
  geom_vline(data = fig2_actual, aes(xintercept = gap), color = supplier_org, linewidth = 1) +
  geom_text(data = fig2_actual, aes(x = gap, y = Inf, label = paste0("Actual: ", signed(gap)),
                                    hjust = if_else(gap > 0, 1.08, -0.08)),
            vjust = 1.5, size = 3.3, color = "#444444") +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.15))) +
  facet_wrap(~panel, scales = "free_x") +
  labs(x = "Invested minus other competitors (percentage points)", y = "Number of windows")
print(figure_2)
ggsave("output/figure_2_placebo_gaps.png", figure_2, width = 9, height = 4, dpi = 300, bg = "white")


# ---- TABLE 7. Intraday Decomposition of Abnormal Returns ---------------------
part_mean <- function(symbols, part, p, bench = "RSP") {
  first <- match(windows$start[windows$period == p], trading_days)
  mean(window_ar(first, 1, first - last_ordinary, bench, symbols, part))
}
table_7 <- expand_grid(p = c("Nov 23", "Nov 12"), part = c("at_open", "after_open")) |>
  pmap(\(p, part) {
    test <- placebo(gap_weights(comp_inv, comp_no), p, "RSP", part)
    tibble(Period = label_of(p),
           `Part of the day` = if_else(part == "at_open", "At the open", "Rest of the day"),
           Invested  = signed(part_mean(comp_inv, part, p)),
           Suppliers = signed(part_mean(sup_no, part, p)),
           Others    = signed(part_mean(comp_no, part, p)),
           Gap = signed(test$gap), `Ordinary days with a gap as large` = test$placebo)
  }) |>
  list_rbind()
save_table(table_7, "table_07_intraday")


# ---- TABLE 8. Benchmark Sensitivity ------------------------------------------
table_8_raw <- expand_grid(benchmark = bench_levels, period = periods) |>
  mutate(test = map2(period, benchmark, \(p, b) placebo(gap_weights(comp_inv, comp_no), p, b))) |>
  unnest(test)
table_8 <- table_8_raw |>
  transmute(Benchmark = benchmark, period, cell = paste0(signed(gap), " (", placebo, ")")) |>
  pivot_wider(names_from = period, values_from = cell)
save_table(table_8, "table_08_benchmarks")


# ---- TABLE 9. Gap When Removing or Combining Companies -----------------------
gap_without <- function(drop, p) {
  d <- car_of(p) |> filter(role == "Competitor", !symbol %in% drop)
  mean(d$AR[d$invested]) - mean(d$AR[!d$invested])
}
gap_merged <- function(p) {
  ar <- car_of(p) |> select(symbol, AR) |> deframe()
  mean(c(ar[["INTC"]], mean(ar[c("MRVL", "LITE")]))) - mean(ar[comp_no])
}
removed <- c("AMD", "AVGO", "QCOM", "ANET", "AMBA", "INTC", "MRVL", "LITE")
table_9_raw <- bind_rows(
  tibble(change = "None (main sample)", nov23 = gap_without(character(0), "Nov 23"), nov12 = gap_without(character(0), "Nov 12")),
  tibble(change = paste("Without", companies$company[match(removed, companies$symbol)]),
         nov23 = map_dbl(removed, gap_without, p = "Nov 23"),
         nov12 = map_dbl(removed, gap_without, p = "Nov 12")),
  tibble(change = "Marvell and Lumentum counted as one company", nov23 = gap_merged("Nov 23"), nov12 = gap_merged("Nov 12"))
)
table_9 <- table_9_raw |>
  transmute(`Change to the sample` = change, `Gap, Nov 23` = signed(nov23), `Gap, Nov 12` = signed(nov12))
save_table(table_9, "table_09_leave_one_out")


# ---- TABLE 10. Alternative Competitor Samples --------------------------------
other_lists <- list(
  "Main list (five companies)"         = comp_no,
  "Only AMD, Broadcom and Qualcomm"    = c("AMD", "AVGO", "QCOM"),
  "Main + Cisco"                       = c(comp_no, "CSCO"),
  "Main + Hewlett Packard Enterprise"  = c(comp_no, "HPE"),
  "Main + both companies"              = c(comp_no, "CSCO", "HPE")
)
table_10 <- expand_grid(set = names(other_lists), p = c("Nov 23", "Nov 12"), b = c("RSP", "SOX without NVIDIA")) |>
  pmap(\(set, p, b) placebo(gap_weights(comp_inv, other_lists[[set]]), p, b) |>
         transmute(`Other competitors` = set, key = paste(p, b, sep = ", "),
                   cell = paste0(signed(gap), " (", placebo, ")"))) |>
  list_rbind() |>
  pivot_wider(names_from = key, values_from = cell)
save_table(table_10, "table_10_competitor_samples")


# ---- FIGURE 3. Earlier Price Change and Abnormal Return on November 23 -------
earlier <- prices |>
  filter(date %in% as.Date(c("2026-10-26", "2026-11-20"))) |>
  arrange(date) |>
  summarize(earlier = 100 * (last(adjusted) / first(adjusted) - 1), .by = symbol)
fig3_data <- car_of("Nov 23") |>
  filter(!is.na(group)) |>
  left_join(earlier, by = "symbol") |>
  mutate(left = company %in% c("Marvell", "Corning", "TSMC", "Ambarella", "Coherent"))

figure_3 <- ggplot(fig3_data, aes(earlier, AR, color = role)) +
  geom_point(aes(shape = invested), size = 3, stroke = 1.2, fill = "white") +
  geom_text(aes(x = earlier + if_else(left, -0.7, 0.7), label = company, hjust = if_else(left, 1, 0)),
            size = 3.3, color = "#444444", show.legend = FALSE) +
  scale_color_manual(values = c(Competitor = comp_blue, Supplier = supplier_org)) +
  scale_shape_manual(values = c(`TRUE` = 19, `FALSE` = 21),
                     labels = c(`TRUE` = "NVIDIA investment", `FALSE` = "No NVIDIA investment")) +
  scale_x_continuous(expand = expansion(mult = 0.1)) +
  expand_limits(x = 0, y = 0) +
  labs(x = "Price change, Oct 26 to Nov 20 (%)", y = "Abnormal return, Nov 23 (points)")
print(figure_3)
ggsave("output/figure_3_earlier_price_change.png", figure_3, width = 9, height = 5.2, dpi = 300, bg = "white")


# ---- TABLE 11. Suppliers with NVIDIA Investment ------------------------------
table_11 <- bind_rows(
  company_rows |> filter(group == "Suppliers, NVIDIA investment"),
  average_rows |> filter(str_starts(group, "Suppliers")) |>
    mutate(company = if_else(group == "Suppliers, NVIDIA investment",
                             "Average, invested suppliers", "Average, other suppliers (Table 6)"))
) |>
  period_wide() |>
  select(-Group) |>
  arrange(match(Company, c("Coherent", "Corning", "Average, invested suppliers", "Average, other suppliers (Table 6)")))
save_table(table_11, "table_11_invested_suppliers")


# ==============================================================================
# PART 2. APPENDIX TABLES
# ==============================================================================

# ---- TABLE A1. NVIDIA's Weight in SOX: Published and Rule-Based --------------
table_a1 <- tribble(
  ~date,        ~cap_date,    ~published, ~source,
  "2025-07-31", "2025-05-30", 13.40,      "Nasdaq",
  "2025-12-31", "2025-11-28", 12.50,      "Nasdaq",
  "2026-05-01", "2026-02-27", 10.23,      "Nasdaq weight file",
  "2026-06-30", "2026-05-29", 10.34,      "Disruption Banking, from the Nasdaq weight file",
  "2026-09-30", "2026-08-31", 11.35,      "Pacific Tape, from the Nasdaq fact sheet",
  "2026-11-02", "2026-08-31", 12.28,      "Nasdaq weight file"
) |>
  mutate(rule = 12 * ratio_on(as.Date(date)) / ratio_on(as.Date(cap_date))) |>
  transmute(Date = date, `Cap set with prices from` = cap_date, `Published (%)` = sprintf("%.2f", published),
            `From the rule (%)` = sprintf("%.2f", rule), Source = source)
save_table(table_a1, "table_A1_sox_weights")


# ---- TABLE A2. Sensitivity to NVIDIA Before and After the Investment ---------
deals <- tribble(
  ~symbol, ~announced,
  "MRVL",  "2026-03-31",
  "LITE",  "2026-03-02",
  "COHR",  "2026-03-02",
  "GLW",   "2026-05-06"
) |>
  mutate(announced = as.Date(announced)) |>
  left_join(companies, by = "symbol")

robust_se <- function(fit) {
  X <- model.matrix(fit); e <- residuals(fit); bread <- solve(crossprod(X))
  sqrt(diag(bread %*% crossprod(X * e) %*% bread) * nrow(X) / (nrow(X) - ncol(X)))
}
slope_change <- function(series, date0, bench) {
  d <- series |>
    inner_join(daily_gap("NVDA", bench = bench) |> rename(nvda = ar), by = "date") |>
    filter(between(date, est_start, est_end), date != date0) |>
    mutate(after = as.integer(date > date0))
  fit <- lm(ar ~ nvda * after, data = d)
  tibble(before = coef(fit)[["nvda"]], change = coef(fit)[["nvda:after"]],
         after = before + change, se = robust_se(fit)[["nvda:after"]])
}
table_a2 <- expand_grid(b = c("RSP", "SOX without NVIDIA"), i = seq_len(nrow(deals))) |>
  pmap(\(b, i) {
    s <- deals$symbol[i]; day <- deals$announced[i]
    control <- if (deals$role[i] == "Competitor") comp_no else sup_no
    own  <- slope_change(daily_gap(s, bench = b), day, b)
    ctl  <- slope_change(daily_gap(control, bench = b), day, b)
    diff <- slope_change(daily_gap(s, control, b), day, b)
    tibble(Benchmark = b, Company = deals$company[i],
           Before = sprintf("%.2f", own$before), After = sprintf("%.2f", own$after),
           `Comparison group, before` = sprintf("%.2f", ctl$before),
           `Comparison group, after`  = sprintf("%.2f", ctl$after),
           `Difference in change` = sprintf("%+.2f", diff$change),
           `95% interval` = sprintf("%+.2f to %+.2f", diff$change - 1.96 * diff$se, diff$change + 1.96 * diff$se))
  }) |>
  list_rbind()
save_table(table_a2, "table_A2_before_after")


# ---- TABLE A3. Correlation with NVIDIA's Abnormal Returns --------------------
event_start <- as.Date("2026-11-09")
event_end   <- as.Date("2026-12-01")
cor_nvidia <- function(members, bench, from, to, skip = as.Date(NA)) {
  d <- daily_gap(members, bench = bench) |>
    inner_join(daily_gap("NVDA", bench = bench) |> rename(nvda = ar), by = "date") |>
    filter(between(date, from, to), !date %in% skip)
  cor(d$ar, d$nvda)
}
cor_groups <- list("Invested competitors" = comp_inv, "Suppliers" = sup_no, "Other competitors" = comp_no)
table_a3_raw <- expand_grid(benchmark = c("RSP", "SOX without NVIDIA"), group = names(cor_groups)) |>
  mutate(ordinary = map2_dbl(group, benchmark, \(g, b) cor_nvidia(cor_groups[[g]], b, est_start, est_end)),
         event    = map2_dbl(group, benchmark, \(g, b) cor_nvidia(cor_groups[[g]], b, event_start, event_end)),
         without  = map2_dbl(group, benchmark, \(g, b) cor_nvidia(cor_groups[[g]], b, event_start, event_end, as.Date("2026-11-23"))))
table_a3 <- table_a3_raw |>
  transmute(Benchmark = benchmark, Group = group, `Ordinary days` = sprintf("%.2f", ordinary),
            `Nov 9 to Dec 1` = sprintf("%.2f", event), `Without Nov 23` = sprintf("%.2f", without))
save_table(table_a3, "table_A3_correlations")

ordinary_cor <- function(b, len) {
  skip <- match(event_start, trading_days) - last_ordinary
  map_dbl((last_ordinary - 249):(last_ordinary - len + 1), \(i) {
    x <- window_ar(i, len, skip, b, c(comp_inv, comp_no, "NVDA"))
    cor(rowMeans(x[, comp_inv]), x[, "NVDA"]) - cor(rowMeans(x[, comp_no]), x[, "NVDA"])
  })
}
event_days <- days_between(event_start, event_end)
table_a3_note <- expand_grid(b = c("RSP", "SOX without NVIDIA"), measure = c("event", "without")) |>
  pmap(\(b, measure) {
    d <- filter(table_a3_raw, benchmark == b)
    actual <- d[[measure]][d$group == "Invested competitors"] - d[[measure]][d$group == "Other competitors"]
    past <- ordinary_cor(b, if (measure == "event") event_days else event_days - 1)
    tibble(Benchmark = b, Period = if_else(measure == "event", "Nov 9 to Dec 1", "Without Nov 23"),
           Difference = sprintf("%.2f", actual),
           `Ordinary periods as large` = sprintf("%d of %d", sum(abs(past) >= abs(actual)), length(past)))
  }) |>
  list_rbind()
save_table(table_a3_note, "table_A3_note")


# ---- TABLE A4. All Competitors Compared with All Suppliers -------------------
a4_sets <- list(
  "First comparison (3 and 3)"     = list(c("AMD", "AVGO", "QCOM"), c("TSM", "MU", "FN")),
  "All companies (8 and 6)"        = list(c(comp_no, comp_inv), c(sup_no, sup_inv)),
  "No NVIDIA investment (5 and 4)" = list(comp_no, sup_no)
)
table_a4 <- expand_grid(set = names(a4_sets), p = periods) |>
  pmap(\(set, p) compare(a4_sets[[set]][[1]], a4_sets[[set]][[2]], p) |> mutate(set = set)) |>
  list_rbind() |>
  transmute(Companies = set, Period = period, Competitors = signed(mean_a), Suppliers = signed(mean_b),
            Difference = signed(gap), `95% interval` = paste(signed(ci_low), "to", signed(ci_high)),
            `Ordinary days as large` = placebo)
save_table(table_a4, "table_A4_competitors_suppliers")


# ---- TABLE A5. Market Model Estimates (RSP) ----------------------------------
table_a5 <- returns |>
  filter(symbol %in% c("NVDA", companies$symbol)) |>
  inner_join(filter(bench_returns, benchmark == "RSP"), by = "date") |>
  group_by(symbol) |>
  group_modify(\(d, key) {
    fit <- market_fit(d)
    tibble(alpha = coef(fit)[[1]], beta = coef(fit)[[2]], r2 = summary(fit)$r.squared)
  }) |>
  ungroup() |>
  left_join(companies, by = "symbol") |>
  arrange(!is.na(group), group, symbol) |>
  transmute(Company = coalesce(company, "NVIDIA"), Group = coalesce(as.character(group), "NVIDIA"),
            Intercept = sprintf("%.2f", alpha), Slope = sprintf("%.2f", beta), `R-squared` = sprintf("%.2f", r2))
save_table(table_a5, "table_A5_market_model")


# ==============================================================================
# PART 3. OTHER NUMBERS IN THE TEXT
# ==============================================================================

# ---- Sections 2.1 and 5.2: companies left out --------------------------------
text_left_out <- map(c("Nov 23", "Nov 12"), car_of) |>
  list_rbind() |>
  filter(symbol %in% c("CSCO", "HPE", "SKHY")) |>
  transmute(Symbol = symbol, period, AR = signed(AR)) |>
  pivot_wider(names_from = period, values_from = AR)
save_table(text_left_out, "text_left_out_companies")

# ---- Section 4.3: gap at the open by benchmark -------------------------------
text_open <- expand_grid(p = c("Nov 23", "Nov 12"), b = c("RSP", "S&P 500", "SOX", "XSD")) |>
  pmap(\(p, b) placebo(gap_weights(comp_inv, comp_no), p, b, "at_open") |>
         transmute(Period = p, Benchmark = b, `Gap at the open` = signed(gap), `Ordinary days as large` = placebo)) |>
  list_rbind()
save_table(text_open, "text_open_benchmarks")

# ---- Section 5.1: benchmark slopes and expected gap --------------------------
usual_slope <- function(s, b) {
  d <- returns |> filter(symbol == s) |> inner_join(filter(bench_returns, benchmark == b), by = "date")
  coef(market_fit(d))[["bench_ret"]]
}
text_slopes <- map(c("RSP", "SOX without NVIDIA", "XSD"), \(b) {
  d <- car_of("Nov 23", b) |>
    filter(role == "Competitor") |>
    mutate(slope = map_dbl(symbol, usual_slope, b = b))
  difference <- function(v) mean(v[d$invested]) - mean(v[!d$invested])
  day <- bench_returns$bench_ret[bench_returns$benchmark == b & bench_returns$date == as.Date("2026-11-23")]
  tibble(Benchmark = b, `Benchmark return, Nov 23` = signed(day),
         `Slope, invested` = sprintf("%.2f", mean(d$slope[d$invested])),
         `Slope, others`   = sprintf("%.2f", mean(d$slope[!d$invested])),
         `Gap in returns` = signed(difference(d$raw)),
         `Expected from the benchmark` = signed(difference(d$raw) - difference(d$AR)),
         `Gap in abnormal returns` = signed(difference(d$AR)))
}) |>
  list_rbind()
save_table(text_slopes, "text_benchmark_slopes")

# ---- Section 5.2: Marvell and Lumentum as one company, placebo counts --------
merged_weights <- c(INTC = 0.5, MRVL = 0.25, LITE = 0.25, setNames(rep(-1 / length(comp_no), length(comp_no)), comp_no))
text_merged <- map(c("Nov 23", "Nov 12"), \(p) placebo(merged_weights, p) |>
                     transmute(Period = p, Gap = signed(gap), `Ordinary days as large` = placebo)) |>
  list_rbind()
save_table(text_merged, "text_merged_company")

# ---- Section 5.3: gap among competitors minus gap among suppliers ------------
text_difference <- expand_grid(b = c("RSP", "SOX without NVIDIA"), p = c("Nov 23", "Nov 12")) |>
  pmap(\(b, p) placebo(c(gap_weights(comp_inv, comp_no), -gap_weights(sup_inv, sup_no)), p, b) |>
         transmute(Benchmark = b, Period = p, Difference = signed(gap), `Ordinary days as large` = placebo)) |>
  list_rbind()
save_table(text_difference, "text_competitors_minus_suppliers")

# ---- Section 6.2: rebound test -----------------------------------------------
rebound_weights <- gap_weights(comp_inv, comp_no)
rebound_first <- match(as.Date("2026-11-02"), trading_days)
stretch <- function(i) {
  x <- as.vector(window_ar(i, 16, rebound_first - last_ordinary, "RSP", names(rebound_weights)) %*% rebound_weights)
  tibble(before = sum(x[1:15]), next_day = x[16])
}
ordinary_stretches <- map((last_ordinary - 249):(last_ordinary - 15), stretch) |> list_rbind()
worst_20 <- ordinary_stretches |> slice_min(before, n = 20, with_ties = FALSE)
text_rebound <- tibble(`Average gap the next day` = signed(mean(worst_20$next_day)),
                       `Next days with a positive gap` = sprintf("%d of 20", sum(worst_20$next_day > 0)),
                       `Worst 15 ordinary days` = signed(min(ordinary_stretches$before)),
                       `15 days before Nov 23` = signed(stretch(rebound_first)$before))
save_table(text_rebound, "text_rebound")

# ---- Section 6.4: volatility of RSP ------------------------------------------
rsp <- filter(returns, symbol == "RSP")
text_volatility <- tibble(
  `SD of RSP, ordinary days (%)` = sprintf("%.1f", sd(rsp$ret[between(rsp$date, est_start, est_end)])),
  `SD of RSP, November 2026 (%)` = sprintf("%.1f", sd(rsp$ret[format(rsp$date, "%Y-%m") == "2026-11"])))
save_table(text_volatility, "text_volatility")
