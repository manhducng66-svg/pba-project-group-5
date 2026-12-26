# Makes the results tables and figures in the final report.
# The prices are read from data/all_prices.csv. Tables are saved as csv files and figures as png files.
# Run from the project folder: Rscript report_analysis.R   (results go to report_output/)

# ---- Data, benchmarks, abnormal returns and tests ----
library(tidyverse)
library(broom)
library(jsonlite)

comp_blue    <- "#257de0"
supplier_org <- "#f47230"
ink          <- "#191919"
theme_set(
  theme_minimal(base_size = 12) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major = element_line(color = "#e7e7e7", linewidth = 0.3),
          axis.text  = element_text(color = "#666666"),
          axis.title = element_text(color = "#666666"),
          plot.title = element_text(face = "bold", color = ink),
          plot.subtitle = element_text(color = "#666666"),
          plot.title.position = "plot",
          legend.position = "top", legend.title = element_blank())
)
signed <- function(x) sprintf("%+.1f", x)

companies <- tribble(
  ~symbol, ~company,    ~role,        ~invested, ~source,
  "AMD",   "AMD",       "Competitor", FALSE,     "10-K",
  "AVGO",  "Broadcom",  "Competitor", FALSE,     "10-K",
  "QCOM",  "Qualcomm",  "Competitor", FALSE,     "10-K",
  "ANET",  "Arista",    "Competitor", FALSE,     "10-K",
  "AMBA",  "Ambarella", "Competitor", FALSE,     "10-K",
  "INTC",  "Intel",     "Competitor", TRUE,      "10-K",
  "MRVL",  "Marvell",   "Competitor", TRUE,      "10-K",
  "LITE",  "Lumentum",  "Competitor", TRUE,      "10-K",
  "TSM",   "TSMC",      "Supplier",   FALSE,     "10-K",
  "MU",    "Micron",    "Supplier",   FALSE,     "10-K",
  "FN",    "Fabrinet",  "Supplier",   FALSE,     "10-K",
  "AMKR",  "Amkor",     "Supplier",   FALSE,     "Press release",
  "COHR",  "Coherent",  "Supplier",   TRUE,      "Press release",
  "GLW",   "Corning",   "Supplier",   TRUE,      "Press release"
)
group_levels <- c("Competitors, no investment", "Competitors, NVIDIA investment",
                  "Suppliers, no investment", "Suppliers, NVIDIA investment")
companies <- companies |>
  mutate(group = paste0(role, "s, ", if_else(invested, "NVIDIA", "no"), " investment"),
         group = factor(group, levels = group_levels))
members <- split(companies$symbol, companies$group)
comp_no  <- members[[1]]
comp_inv <- members[[2]]
sup_no   <- members[[3]]
sup_inv  <- members[[4]]

get_prices <- function(symbol) {
  secs <- function(x) as.integer(as.POSIXct(x, tz = "UTC"))
  url <- paste0("https://query1.finance.yahoo.com/v8/finance/chart/", symbol,
                "?period1=", secs("2024-08-20"), "&period2=", secs("2026-12-02"),
                "&interval=1d")
  res <- fromJSON(url, simplifyVector = FALSE)$chart$result[[1]]
  to_num <- function(x) map_dbl(x, \(v) if (is.null(v)) NA_real_ else as.numeric(v))
  quote <- res$indicators$quote[[1]]
  tibble(symbol   = symbol,
         date     = as.Date(as.POSIXct(to_num(res$timestamp), origin = "1970-01-01", tz = "UTC")),
         open     = to_num(quote$open),
         close    = to_num(quote$close),
         adjusted = to_num(res$indicators$adjclose[[1]]$adjclose))
}
price_file <- "data/all_prices.csv"
if (!file.exists(price_file)) {
  dir.create("data", showWarnings = FALSE)
  c("RSP", "XSD", "%5EGSPC", "%5ESOX", "NVDA", companies$symbol, "CSCO", "HPE", "SKHY") |>
    map(get_prices) |>
    list_rbind() |>
    write_csv(price_file)
}
prices <- read_csv(price_file, show_col_types = FALSE) |>
  drop_na(adjusted) |>
  arrange(symbol, date)
returns <- prices |>
  mutate(ret = 100 * (adjusted / lag(adjusted) - 1), .by = symbol) |>
  drop_na(ret)

est_start <- as.Date("2025-11-01")
est_end   <- as.Date("2026-10-30")
windows <- tribble(
  ~period,                  ~start,       ~end,         ~role,
  "Return (Nov 23)",        "2026-11-23", "2026-11-23", "Primary",
  "Resignation (Nov 12)",   "2026-11-12", "2026-11-12", "Secondary",
  "Departure (Nov 9-12)",   "2026-11-09", "2026-11-12", "Exploratory",
  "Nov 13-20",              "2026-11-13", "2026-11-20", "Exploratory",
  "Nov 23-24",              "2026-11-23", "2026-11-24", "Exploratory",
  "Nov 23-Dec 1",           "2026-11-23", "2026-12-01", "Exploratory"
) |>
  mutate(across(c(start, end), as.Date))
key_periods <- windows$period[1:3]

# NVIDIA's weight in SOX: one starting weight for each quarter, then moved by relative prices
sox_ratio <- prices |>
  filter(symbol %in% c("NVDA", "%5ESOX")) |>
  select(symbol, date, adjusted) |>
  pivot_wider(names_from = symbol, values_from = adjusted) |>
  arrange(date) |>
  mutate(ratio = NVDA / `%5ESOX`)
sox_starts <- tribble(
  ~from,        ~start_date,  ~start_weight,   # published weight, or the 12% cap set with month-end prices
  "2024-09-23", "2024-08-30", 0.1200,
  "2024-12-23", "2024-11-29", 0.1200,
  "2025-03-24", "2025-02-28", 0.1200,
  "2025-06-23", "2025-05-30", 0.1200,
  "2025-09-22", "2025-08-29", 0.1200,
  "2025-12-22", "2025-11-28", 0.1200,
  "2026-03-23", "2026-05-01", 0.1023,
  "2026-06-22", "2026-06-30", 0.1034,
  "2026-09-21", "2026-09-30", 0.1135
) |> mutate(across(c(from, start_date), as.Date))
ratio_on <- function(d) sox_ratio$ratio[match(d, sox_ratio$date)]
sox_weight <- sox_ratio |>
  mutate(q = pmax(findInterval(as.numeric(date), as.numeric(sox_starts$from)), 1),
         w = sox_starts$start_weight[q] / ratio_on(sox_starts$start_date[q]) * lag(ratio)) |>
  select(date, w)
bench_levels <- c("RSP", "S&P 500", "SOX", "SOX ex-NVIDIA", "XSD")
bench_returns <- returns |>
  filter(symbol %in% c("RSP", "%5EGSPC", "%5ESOX", "NVDA", "XSD")) |>
  select(symbol, date, ret) |>
  pivot_wider(names_from = symbol, values_from = ret) |>
  inner_join(sox_weight, by = "date") |>
  transmute(date, RSP, `S&P 500` = `%5EGSPC`, SOX = `%5ESOX`,
            `SOX ex-NVIDIA` = (`%5ESOX` - w * NVDA) / (1 - w), XSD) |>
  drop_na() |>
  pivot_longer(-date, names_to = "benchmark", values_to = "bench_ret") |>
  mutate(benchmark = factor(benchmark, levels = bench_levels))

market_fit <- function(d) lm(ret ~ bench_ret, data = filter(d, between(date, est_start, est_end)))
ar_all <- returns |>
  filter(!symbol %in% c("RSP", "%5EGSPC", "%5ESOX")) |>
  select(symbol, date, ret) |>
  inner_join(bench_returns, by = "date", relationship = "many-to-many") |>
  group_by(symbol, benchmark) |>
  group_modify(\(d, key) mutate(d, ar = ret - predict(market_fit(d), newdata = d))) |>
  ungroup()
car_of <- function(p, bench = "RSP") {
  w <- filter(windows, period == p)
  ar_all |>
    filter(benchmark == bench, between(date, w$start, w$end)) |>
    summarize(raw = 100 * (prod(1 + ret / 100) - 1), CAR = sum(ar), .by = symbol) |>
    left_join(companies, by = "symbol") |>
    mutate(period = p)
}

# Average AR of one set of companies minus another set, every day
daily_gap <- function(a, b = NULL, bench = "RSP") {
  x <- filter(ar_all, benchmark == bench)
  avg <- function(s) x |> filter(symbol %in% s) |> summarize(ar = mean(ar), .by = date) |> arrange(date)
  out <- avg(a)
  if (!is.null(b)) out$ar <- out$ar - avg(b)$ar
  out
}
# Returns as tables: one row per day, one column per stock. "at_open" and "after_open" split the day.
day_parts <- prices |>
  mutate(full = 100 * (adjusted / lag(adjusted) - 1),
         at_open = 100 * (open * adjusted / close / lag(adjusted) - 1),
         after_open = 100 * (close / open - 1), .by = symbol) |>
  drop_na(full)
as_table <- function(part) {
  day_parts |>
    filter(symbol != "SKHY") |>              # SK Hynix has too few days
    select(date, symbol, value = all_of(part)) |>
    pivot_wider(names_from = symbol, values_from = value) |>
    arrange(date) |>
    column_to_rownames("date") |>
    as.matrix()
}
parts <- c(full = "full", at_open = "at_open", after_open = "after_open") |> map(as_table)
trading_days <- as.Date(rownames(parts$full))
last_ordinary <- match(est_end, trading_days)
bench_name <- c(RSP = "RSP", `S&P 500` = "%5EGSPC", SOX = "%5ESOX", XSD = "XSD")
sox_ex <- bench_returns |> filter(benchmark == "SOX ex-NVIDIA") |> arrange(date)
bench_values <- function(bench, part) {
  if (bench == "SOX ex-NVIDIA") sox_ex$bench_ret[match(trading_days, sox_ex$date)] else parts[[part]][, bench_name[[bench]]]
}
# Abnormal returns in a window, from a model fitted on 250 days that end `skip` days before it starts
window_ar <- function(first, len, skip, bench, symbols, part = "full") {
  fit_rows <- (first - skip - 249):(first - skip)
  rows     <- first:(first + len - 1)
  x <- bench_values(bench, part)
  y <- parts[[part]][, symbols, drop = FALSE]
  b <- coef(lm(y[fit_rows, , drop = FALSE] ~ x[fit_rows]))
  b <- matrix(b, nrow = 2)
  out <- y[rows, , drop = FALSE] - cbind(1, x[rows]) %*% b
  colnames(out) <- symbols
  out
}
# A gap as weights: +1/n for the first set of companies, -1/n for the second
gap_weights <- function(a, b = NULL) {
  c(setNames(rep(1 / length(a), length(a)), a), setNames(rep(-1 / length(b), length(b)), b))
}
# The gap in every ordinary window of the same length, each predicted out of sample
ordinary_gaps <- function(weights, p, bench = "RSP", part = "full") {
  w     <- filter(windows, period == p)
  first <- match(w$start, trading_days)
  len   <- match(w$end, trading_days) - first + 1
  starts <- (last_ordinary - 249):(last_ordinary - len + 1)
  one <- function(i) sum(window_ar(i, len, first - last_ordinary, bench, names(weights), part) %*% weights)
  list(event = one(first), ordinary = map_dbl(starts, one))
}
placebo <- function(weights, p, bench = "RSP", part = "full") {
  g <- ordinary_gaps(weights, p, bench, part)
  tibble(gap = g$event, count = sum(abs(g$ordinary) >= abs(g$event)), total = length(g$ordinary),
         placebo = sprintf("%d of %d", count, total))
}
# Every way of splitting the companies into two sets of the same sizes
permutation_p <- function(x, y) {
  all  <- c(x, y)
  gaps <- combn(length(all), length(x), \(i) mean(all[i]) - mean(all[-i]))
  sprintf("%.3f (%d of %d)", mean(abs(gaps) >= abs(mean(x) - mean(y)) - 1e-9),
          sum(abs(gaps) >= abs(mean(x) - mean(y)) - 1e-9), length(gaps))
}
compare <- function(a, b, p, bench = "RSP") {
  d   <- car_of(p, bench)
  x   <- d$CAR[d$symbol %in% a]
  y   <- d$CAR[d$symbol %in% b]
  fit <- lm(CAR ~ first, data = tibble(CAR = c(x, y), first = rep(1:0, c(length(x), length(y)))))
  est <- tidy(fit, conf.int = TRUE)[2, ]
  bind_cols(tibble(period = p, benchmark = bench, mean_a = mean(x), mean_b = mean(y)),
            placebo(gap_weights(a, b), p, bench),
            tibble(ci_low = est$conf.low, ci_high = est$conf.high, p_value = est$p.value,
                   r2 = summary(fit)$r.squared, perm = permutation_p(x, y)))
}

# Abnormal return for one part of the day
part_ar <- function(part, bench = "RSP") {
  b <- day_parts |> filter(symbol == bench_name[[bench]]) |> select(date, bench_ret = all_of(part))
  day_parts |>
    filter(!symbol %in% bench_name) |>
    select(symbol, date, ret = all_of(part)) |>
    inner_join(b, by = "date") |>
    group_by(symbol) |>
    group_modify(\(d, key) mutate(d, ar = ret - predict(market_fit(d), newdata = d))) |>
    ungroup()
}
part_test <- function(part, p, bench = "RSP", others = comp_no) {
  x   <- part_ar(part, bench)
  day <- x |> filter(date == windows$start[windows$period == p])
  val <- function(s) day$ar[match(s, day$symbol)]
  bind_cols(tibble(period = p, inv = mean(val(comp_inv)), sup = mean(val(sup_no)), oth = mean(val(others))),
            placebo(gap_weights(comp_inv, others), p, bench, part), tibble(perm = permutation_p(val(comp_inv), val(others))))
}

event_start <- as.Date("2026-11-09")
event_end   <- as.Date("2026-12-01")
with_nvidia <- function(members, bench = "RSP") {
  daily_gap(members, bench = bench) |>
    inner_join(daily_gap("NVDA", bench = bench) |> rename(nvda = ar), by = "date") |>
    arrange(date)
}
cor_between <- function(d, from, to, skip = as.Date(NA)) {
  d <- d |> filter(between(date, from, to), !date %in% skip)
  cor(d$ar, d$nvda)
}


# ---- Output ----
dir.create("report_output", showWarnings = FALSE)
save_table  <- function(x, name) write_csv(x, sprintf("report_output/%s.csv", name))
save_figure <- function(p, name, w = 7, h = 4) ggsave(sprintf("report_output/%s.png", name), p, width = w, height = h, dpi = 220, bg = "white")
theme_update(text = element_text(size = 10.5))
no_title <- labs(title = NULL, subtitle = NULL)
kable <- function(x, digits = 2, col.names = names(x), align = NULL) {
  x |> mutate(across(where(is.numeric), \(v) if (all(v == round(v))) as.character(v) else sprintf(paste0("%.", digits, "f"), v))) |>
    set_names(col.names) |> save_table(table_name)
}

table_name <- "headline"
main_table <- function(b) {
  bind_rows(
    map(key_periods, \(p) compare(comp_inv, comp_no, p, b)) |> list_rbind() |>
      mutate(comparison = "Invested minus other competitors"),
    map(key_periods, \(p) compare(comp_inv, sup_no, p, b)) |> list_rbind() |>
      mutate(comparison = "Invested competitors minus suppliers")
  ) |>
    transmute(comparison, period, a = signed(mean_a), b = signed(mean_b), gap = signed(gap),
              ci = paste(signed(ci_low), "to", signed(ci_high)), placebo, perm) |>
    kable(align = "llrrrrrr",
          col.names = c("Comparison", "Period", "Invested competitors", "Comparison group", "Gap",
                        "95% CI of the gap", "Placebo gaps as large", "Permutation p"))
}
main_table("RSP")

table_name <- "companies"
company_rows <- map(key_periods, car_of) |>
  list_rbind() |>
  mutate(key = c("ret", "res", "dep")[match(period, key_periods)]) |>
  select(symbol, company, group, key, raw, CAR)
company_wide <- bind_rows(
  company_rows |> filter(!is.na(group)),
  company_rows |> filter(!is.na(group)) |>
    summarize(raw = mean(raw), CAR = mean(CAR), .by = c(group, key)) |>
    mutate(company = "**Average**")
) |>
  select(-symbol) |>
  pivot_wider(names_from = key, values_from = c(raw, CAR)) |>
  arrange(group, company == "**Average**")
nvidia_row <- company_rows |>
  filter(symbol == "NVDA") |>
  mutate(company = "NVIDIA", group = "NVIDIA") |>
  select(-symbol) |>
  pivot_wider(names_from = key, values_from = c(raw, CAR))
bind_rows(nvidia_row, mutate(company_wide, group = as.character(group))) |>
  transmute(group, company, raw_dep, CAR_dep, raw_res, CAR_res, raw_ret, CAR_ret) |>
  mutate(across(where(is.numeric), signed)) |>
  kable(align = "llrrrrrr",
        col.names = c("Group", "Company", "Return, Nov 9-12 (%)", "CAR, Nov 9-12", "Return, Nov 12 (%)",
                      "AR, Nov 12", "Return, Nov 23 (%)", "AR, Nov 23"))

table_name <- "open"
expand_grid(p = key_periods[1:2], part = c("at_open", "after_open")) |>
  pmap(\(p, part) part_test(part, p) |> mutate(part = part)) |>
  list_rbind() |>
  transmute(period, part = if_else(part == "at_open", "At the open", "Rest of the day"),
            inv = signed(inv), sup = signed(sup), oth = signed(oth), gap = signed(gap), placebo, perm) |>
  kable(align = "llrrrrrr",
        col.names = c("Period", "Part of the day", "Invested competitors", "Suppliers", "Other competitors",
                      "Gap", "Placebo gaps as large", "Permutation p"))

table_name <- "open_benchmarks"
expand_grid(p = key_periods[1:2], b = c("RSP", "S&P 500", "SOX", "XSD")) |>
  pmap(\(p, b) part_test("at_open", p, b) |> mutate(benchmark = b)) |>
  list_rbind() |>
  transmute(period, benchmark, gap = signed(gap), placebo, perm) |>
  kable(align = "llrrr", col.names = c("Period", "Benchmark", "Gap at the open", "Placebo gaps as large", "Permutation p"))

table_name <- "correlation"
moving_row <- function(b) {
  sets <- list("Invested competitors" = comp_inv, "Suppliers (no investment)" = sup_no, "Other competitors" = comp_no)
  imap(sets, \(s, n) {
    d <- with_nvidia(s, b)
    tibble(benchmark = b, group = n, ordinary = cor_between(d, est_start, est_end),
           event = cor_between(d, event_start, event_end),
           without = cor_between(d, event_start, event_end, as.Date("2026-11-23")))
  }) |> list_rbind()
}
map(c("RSP", "SOX ex-NVIDIA"), moving_row) |>
  list_rbind() |>
  kable(digits = 2, col.names = c("Benchmark", "Group average", "Ordinary days", "Nov 9 to Dec 1",
                                  "Nov 9 to Dec 1, without Nov 23"))

table_name <- "correlation_test"
# Difference in correlation in every ordinary window, each predicted out of sample
ordinary_cor <- function(b, len) {
  skip <- match(event_start, trading_days) - last_ordinary
  map_dbl((last_ordinary - 249):(last_ordinary - len + 1), \(i) {
    x <- window_ar(i, len, skip, b, c(comp_inv, comp_no, "NVDA"))
    cor(rowMeans(x[, comp_inv]), x[, "NVDA"]) - cor(rowMeans(x[, comp_no]), x[, "NVDA"])
  })
}
moving_test <- function(b) {
  inv <- with_nvidia(comp_inv, b); oth <- with_nvidia(comp_no, b)
  actual <- cor_between(inv, event_start, event_end) - cor_between(oth, event_start, event_end)
  past   <- ordinary_cor(b, sum(between(inv$date, event_start, event_end)))
  tibble(benchmark = b, difference = actual,
         placebo = sprintf("%d of %d", sum(abs(past) >= abs(actual)), length(past)))
}
map(c("RSP", "SOX ex-NVIDIA"), moving_test) |>
  list_rbind() |>
  kable(digits = 2, align = "lrr", col.names = c("Benchmark", "Difference in correlation", "Ordinary windows as large"))

table_name <- "correlation_without_nov23"
without_test <- function(b) {
  inv <- with_nvidia(comp_inv, b); oth <- with_nvidia(comp_no, b)
  skip <- as.Date("2026-11-23")
  i0 <- cor_between(inv, event_start, event_end, skip); o0 <- cor_between(oth, event_start, event_end, skip)
  past <- ordinary_cor(b, sum(between(inv$date, event_start, event_end)) - 1)
  tibble(benchmark = b, inv = i0, oth = o0, difference = i0 - o0,
         placebo = sprintf("%d of %d", sum(abs(past) >= abs(i0 - o0)), length(past)))
}
map(c("RSP", "SOX ex-NVIDIA"), without_test) |>
  list_rbind() |>
  kable(digits = 2, align = "lrrrr",
        col.names = c("Benchmark (without Nov 23)", "Invested competitors", "Other competitors",
                      "Difference", "Ordinary windows as large"))

table_name <- "marvell_lumentum_as_one"
merge_two <- function(x) c(x[["INTC"]], mean(c(x[["MRVL"]], x[["LITE"]])))
merged_row <- function(p, measure, bench) {
  x <- if (measure == "Full period") filter(ar_all, benchmark == bench) else part_ar("at_open", bench)
  w <- filter(windows, period == p)
  # Intel has the same weight as Marvell and Lumentum together
  as_one <- c(INTC = 0.5, MRVL = 0.25, LITE = 0.25, gap_weights(comp_no) * -1)
  car <- x |> filter(between(date, w$start, w$end)) |> summarize(ar = sum(ar), .by = symbol) |> deframe()
  separate <- mean(car[comp_inv]) - mean(car[comp_no])
  bind_cols(tibble(period = p, measure = measure, benchmark = bench, separate = separate,
                   perm_separate = permutation_p(unname(car[comp_inv]), unname(car[comp_no]))),
            placebo(as_one, p, bench, if (measure == "Full period") "full" else "at_open"), tibble(perm = permutation_p(merge_two(car), unname(car[comp_no]))))
}
bind_rows(
  expand_grid(p = key_periods, bench = c("RSP", "SOX ex-NVIDIA")) |> pmap(\(p, bench) merged_row(p, "Full period", bench)),
  map(key_periods[1:2], \(p) merged_row(p, "At the open", "RSP"))
) |>
  transmute(period, measure, benchmark, separate = signed(separate), perm_separate, gap = signed(gap), placebo, perm) |>
  kable(align = "lllrrrrr",
        col.names = c("Period", "Measure", "Benchmark", "Gap, separate", "Permutation p, separate",
                      "Gap, as one", "Placebo gaps as large, as one", "Permutation p, as one"))

table_name <- "benchmarks"
expand_grid(p = key_periods, b = bench_levels) |>
  pmap(\(p, b) compare(comp_inv, comp_no, p, b)) |>
  list_rbind() |>
  mutate(cell = paste0(signed(gap), " (", placebo, ")")) |>
  select(benchmark, period, cell) |>
  pivot_wider(names_from = period, values_from = cell) |>
  kable(align = "lrrr", col.names = c("Benchmark", "Gap, Nov 23 (primary)", "Gap, Nov 12 (secondary)", "Gap, Nov 9-12 (exploratory)"))

table_name <- "chip_reaction"
usual_slope <- function(s, b) {
  d <- returns |> filter(symbol == s) |> inner_join(filter(bench_returns, benchmark == b), by = "date")
  coef(market_fit(d))[["bench_ret"]]
}
map(c("RSP", "SOX ex-NVIDIA", "XSD"), \(b) {
  d   <- car_of(key_periods[1], b) |> filter(symbol %in% c(comp_inv, comp_no)) |> mutate(slope = map_dbl(symbol, usual_slope, b = b))
  avg <- function(v, inv) mean(v[d$invested == inv])
  tibble(b = b, day = bench_returns$bench_ret[bench_returns$benchmark == b & bench_returns$date == as.Date("2026-11-23")],
         s_inv = avg(d$slope, TRUE), s_oth = avg(d$slope, FALSE), raw = avg(d$raw, TRUE) - avg(d$raw, FALSE),
         left = avg(d$CAR, TRUE) - avg(d$CAR, FALSE))
}) |>
  list_rbind() |>
  transmute(b, day = signed(day), s_inv = sprintf("%.2f", s_inv), s_oth = sprintf("%.2f", s_oth),
            raw = signed(raw), expected = signed(raw_n <- as.numeric(raw) - left), left = signed(left)) |>
  kable(align = "lrrrrrr", col.names = c("Benchmark", "Benchmark return, Nov 23 (%)", "Usual slope, invested", "Usual slope, others",
                                         "Gap in returns", "Expected from the benchmark", "Gap in abnormal returns"))

table_name <- "sox_weights"
tribble(
  ~published_on, ~cap_set_on, ~published, ~source,
  "2025-07-31", "2025-05-30", 13.40, "[Nasdaq](https://www.nasdaq.com/articles/semiconductors-focus-trends-shaping-next-wave-innovation)",
  "2025-12-31", "2025-11-28", 12.50, "[Nasdaq](https://www.nasdaq.com/articles/ai-tailwinds-and-memory-shortages-navigating-new-semiconductor-cycle)",
  "2026-05-01", "2026-02-27", 10.23, "[Nasdaq weight file](https://www.nasdaq.com/SOX)",
  "2026-06-30", "2026-05-29", 10.34, "[Disruption Banking, from the Nasdaq weight file](https://www.disruptionbanking.com/2026/08/31/what-is-the-philadelphia-semiconductor-index-and-who-still-moves-it/)",
  "2026-09-30", "2026-08-31", 11.35, "[Pacific Tape, from the Nasdaq fact sheet](https://pacifictape.com/explainers/philadelphia-semiconductor-index-sox/)",
  "2026-11-02", "2026-08-31", 12.28, "[Nasdaq weight file](https://www.nasdaq.com/docs/global-indexes/SOX)"
) |>
  mutate(rule = 12 * ratio_on(as.Date(published_on)) / ratio_on(as.Date(cap_set_on))) |>
  select(published_on, cap_set_on, published, rule, source) |>
  kable(digits = 2, col.names = c("Date", "Cap set with prices from", "Published weight (%)", "Weight from the rule (%)", "Source"))

table_name <- "leave_one_out"
all_comp <- c(comp_no, comp_inv)
loo_gap <- function(drop, p) {
  d <- car_of(p) |> filter(symbol %in% setdiff(all_comp, drop))
  mean(d$CAR[d$invested]) - mean(d$CAR[!d$invested])
}
loo_sets <- c(as.list(setNames(all_comp, companies$company[match(all_comp, companies$symbol)])))
tibble(removed = names(loo_sets), drop = loo_sets) |>
  mutate(ret = map_dbl(drop, \(x) loo_gap(x, key_periods[1])),
         res = map_dbl(drop, \(x) loo_gap(x, key_periods[2])),
         dep = map_dbl(drop, \(x) loo_gap(x, key_periods[3]))) |>
  select(-drop) |>
  mutate(across(where(is.numeric), signed)) |>
  kable(align = "lrrr", col.names = c("Company removed", "Gap, Nov 23", "Gap, Nov 12", "Gap, Nov 9-12"))

table_name <- "company_lists"
lists <- list(
  "Main list"                              = comp_no,
  "Original three (AMD, Broadcom, Qualcomm)" = c("AMD", "AVGO", "QCOM"),
  "Main + Cisco"                           = c(comp_no, "CSCO"),
  "Main + Hewlett Packard Enterprise"      = c(comp_no, "HPE"),
  "Main + both"                            = c(comp_no, "CSCO", "HPE")
)
expand_grid(set = names(lists), p = key_periods[1:2], b = c("RSP", "SOX ex-NVIDIA")) |>
  pmap(\(set, p, b) placebo(gap_weights(comp_inv, lists[[set]]), p, b) |>
         transmute(set, key = paste(p, b, sep = ", "), out = paste0(signed(gap), " (", count, " of ", total, ")"))) |>
  list_rbind() |>
  pivot_wider(names_from = key, values_from = out) |>
  kable(align = "lrrrr", col.names = c("Competitors without investment", "Nov 23, RSP", "Nov 23, SOX ex-NVIDIA",
                                       "Nov 12, RSP", "Nov 12, SOX ex-NVIDIA"))

table_name <- "left_out_companies"
map(key_periods, car_of) |>
  list_rbind() |>
  filter(symbol %in% c("CSCO", "HPE", "SKHY")) |>
  mutate(company = recode(symbol, CSCO = "Cisco", HPE = "Hewlett Packard Enterprise", SKHY = "SK Hynix (supplier)"),
         CAR = signed(CAR)) |>
  select(company, period, CAR) |>
  pivot_wider(names_from = period, values_from = CAR) |>
  kable(align = "lrrr", col.names = c("Company left out", "AR, Nov 23", "AR, Nov 12", "CAR, Nov 9-12"))

table_name <- "windows"
map(windows$period, \(p) compare(comp_inv, comp_no, p)) |>
  list_rbind() |>
  transmute(period, gap = signed(gap), placebo) |>
  kable(align = "lrr", col.names = c("Window", "Gap", "Placebo gaps as large"))

table_name <- "before_after"
deals <- tribble(
  ~symbol, ~announced,
  "MRVL",  "2026-03-31",
  "LITE",  "2026-03-02",
  "COHR",  "2026-03-02",
  "GLW",   "2026-05-06"
) |>
  mutate(announced = as.Date(announced)) |>
  left_join(companies, by = "symbol")
# Standard errors that allow for uneven spread (HC1)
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
  tibble(before = coef(fit)[["nvda"]], after = before + coef(fit)[["nvda:after"]],
         change = coef(fit)[["nvda:after"]], se = robust_se(fit)[["nvda:after"]])
}
before_after <- expand_grid(deals |> select(symbol, company, role, announced), bench = c("RSP", "SOX ex-NVIDIA")) |>
  mutate(control = map(role, \(r) if (r == "Competitor") comp_no else sup_no),
         own  = pmap(list(symbol, announced, bench), \(s, d, b) slope_change(daily_gap(s, bench = b), d, b)),
         ctl  = pmap(list(control, announced, bench), \(s, d, b) slope_change(daily_gap(s, bench = b), d, b)),
         diff = pmap(list(symbol, control, announced, bench), \(s, k, d, b) slope_change(daily_gap(s, k, b), d, b)))
before_after |>
  mutate(own_b = map_dbl(own, "before"), own_a = map_dbl(own, "after"),
         ctl_b = map_dbl(ctl, "before"), ctl_a = map_dbl(ctl, "after"),
         did = map_dbl(diff, "change"), se = map_dbl(diff, "se")) |>
  arrange(bench) |>
  transmute(bench, company, announced = format(announced, "%b %d"),
            across(c(own_b, own_a, ctl_b, ctl_a), \(x) sprintf("%.2f", x)),
            did = sprintf("%+.2f", did), ci = sprintf("%+.2f to %+.2f", as.numeric(did) - 1.96 * se, as.numeric(did) + 1.96 * se)) |>
  kable(align = "lllrrrrrr",
        col.names = c("Benchmark", "Company", "Announced", "Slope before", "Slope after",
                      "Comparison group, before", "Comparison group, after", "Difference in change", "95% CI"))

table_name <- "rebound_test"
rebound_test <- function(b) {
  w <- gap_weights(comp_inv, comp_no)
  first <- match(as.Date("2026-11-02"), trading_days)
  stretch <- function(i) {
    x <- as.vector(window_ar(i, 16, first - last_ordinary, b, names(w)) %*% w)
    tibble(before = sum(x[1:15]), next_day = x[16])
  }
  ordinary <- map((last_ordinary - 249):(last_ordinary - 15), stretch) |> list_rbind()
  worst <- ordinary |> slice_min(before, n = 20)
  tibble(benchmark = b, next_day = signed(mean(worst$next_day)), up = sprintf("%d of 20", sum(worst$next_day > 0)),
         lowest = signed(min(ordinary$before)), nov23 = signed(stretch(first)$before))
}
map(c("RSP", "SOX ex-NVIDIA"), rebound_test) |>
  list_rbind() |>
  kable(align = "lrrrr",
        col.names = c("Benchmark", "Average gap the next day", "Days with a positive gap",
                      "Worst 15-day stretch on ordinary days", "15 days before Nov 23"))

table_name <- "all_competitors"
original <- list(
  "Original six companies" = list(c("AMD", "AVGO", "QCOM"), c("TSM", "MU", "FN")),
  "All 14 companies"       = list(c(comp_no, comp_inv), c(sup_no, sup_inv)),
  "Without NVIDIA investment (9)" = list(comp_no, sup_no)
)
expand_grid(set = names(original), p = key_periods) |>
  pmap(\(set, p) compare(original[[set]][[1]], original[[set]][[2]], p) |> mutate(set = set)) |>
  list_rbind() |>
  transmute(set, period, a = signed(mean_a), b = signed(mean_b), gap = signed(gap),
            ci = paste(signed(ci_low), "to", signed(ci_high)), placebo) |>
  kable(align = "llrrrrr", col.names = c("Companies", "Period", "Competitors", "Suppliers",
                                         "Competitors minus suppliers", "95% CI", "Placebo gaps as large"))

table_name <- "suppliers_investment"
interaction_row <- function(p, b, sup_inv, set) {
  d   <- car_of(p, b) |> filter(!is.na(group), !invested | role == "Competitor" | symbol %in% sup_inv) |> mutate(competitor = role == "Competitor")
  fit <- lm(CAR ~ competitor * invested, data = d)
  est <- tidy(fit, conf.int = TRUE) |> filter(term == "competitorTRUE:investedTRUE")
  gap_c <- gap_weights(comp_inv, comp_no)
  gap_s <- gap_weights(sup_inv, sup_no)
  tibble(period = p, benchmark = b, set = set, comp = signed(placebo(gap_c, p, b)$gap), sup = signed(placebo(gap_s, p, b)$gap),
         diff = signed(est$estimate), ci = paste(signed(est$conf.low), "to", signed(est$conf.high)),
         placebo = placebo(c(gap_c, -gap_s), p, b)$placebo)
}
bind_rows(
  expand_grid(p = key_periods, b = c("RSP", "SOX ex-NVIDIA")) |> pmap(interaction_row, sup_inv = sup_inv, set = "Coherent, Corning") |> list_rbind(),
  expand_grid(p = key_periods[1:2], b = "RSP") |> pmap(interaction_row, sup_inv = "COHR", set = "Coherent only") |> list_rbind()
) |>
  kable(align = "lllrrrrr",
        col.names = c("Period", "Benchmark", "Invested suppliers", "Investment gap, competitors", "Investment gap, suppliers",
                      "Difference (interaction)", "95% CI", "Placebo as large"))

table_name <- "market_model"
returns |>
  filter(symbol %in% c("NVDA", companies$symbol)) |>
  inner_join(filter(bench_returns, benchmark == "RSP"), by = "date") |>
  group_by(symbol) |>
  group_modify(\(d, key) {
    fit <- market_fit(d)
    tibble(alpha = coef(fit)[1], beta = coef(fit)[2], r2 = summary(fit)$r.squared, days = nobs(fit))
  }) |>
  ungroup() |>
  left_join(companies, by = "symbol") |>
  arrange(!is.na(group), group, symbol) |>
  transmute(symbol, group = coalesce(as.character(group), "NVIDIA"), alpha, beta, r2, days) |>
  kable(digits = 2, col.names = c("Ticker", "Group", "Alpha", "Beta with RSP", "R-squared", "Days"))

# Figures


plot_data <- map(key_periods[1:2], car_of) |>
  list_rbind() |>
  filter(!is.na(group)) |>
  mutate(period = factor(period, levels = key_periods),
         panel  = factor(str_replace(group, ", ", ",\n"), levels = str_replace(group_levels, ", ", ",\n")),
         company = factor(company, levels = rev(companies$company)))
plot_avg <- plot_data |> summarize(CAR = mean(CAR), .by = c(period, panel, role))
# Put each label on the side away from the average line
plot_data <- plot_data |> mutate(side = if_else(CAR < mean(CAR), 1.45, -0.45), .by = c(period, panel))
figure <- ggplot(plot_data, aes(CAR, company, color = role)) +
  geom_vline(xintercept = 0, color = "#c2c2c2") +
  geom_vline(data = plot_avg, aes(xintercept = CAR, color = role), linetype = "dashed", show.legend = FALSE) +
  geom_point(aes(shape = invested), size = 3, stroke = 1.2, fill = "white") +
  geom_text(aes(label = signed(CAR), hjust = side), color = "#444444", size = 3.1, show.legend = FALSE) +
  facet_grid(panel ~ period, scales = "free", space = "free_y") +
  scale_color_manual(values = c(Competitor = comp_blue, Supplier = supplier_org)) +
  scale_shape_manual(values = c(`TRUE` = 19, `FALSE` = 21),
                     labels = c(`TRUE` = "NVIDIA investment", `FALSE` = "No NVIDIA investment")) +
  scale_x_continuous(expand = expansion(mult = c(0.24, 0.32))) +
  scale_y_discrete(expand = expansion(add = 0.6)) +
  theme(strip.text.y = element_text(angle = 0, hjust = 0, color = "#444444"),
        strip.text.x = element_text(face = "bold", color = ink)) +
  labs(title = "On November 23, every invested competitor beat every other competitor",
       subtitle = "The order reversed on the day Huang resigned, except for Ambarella",
       x = "Abnormal return (percentage points)", y = NULL)
save_figure(figure + no_title, "fig_main", w = 7, h = 5.4)


placebo_df <- map(key_periods, \(p) {
  tibble(period = p, gap = ordinary_gaps(gap_weights(comp_inv, comp_no), p)$ordinary)
}) |> list_rbind() |> mutate(period = factor(period, levels = key_periods))
actual <- map(key_periods, \(p) placebo(gap_weights(comp_inv, comp_no), p) |> mutate(period = p)) |>
  list_rbind() |> mutate(period = factor(period, levels = key_periods))
figure <- ggplot(placebo_df, aes(gap)) +
  geom_histogram(binwidth = 1, boundary = 0, fill = "#84b9f3", color = "white") +
  geom_vline(data = actual, aes(xintercept = gap), color = supplier_org, linewidth = 1) +
  geom_text(data = actual, aes(x = gap, y = Inf, label = paste0("Actual: ", signed(gap)),
                               hjust = if_else(gap > 0, 1.08, -0.08)),
            vjust = 1.5, size = 3.3, color = "#444444") +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.15))) +
  facet_wrap(~period, scales = "free_x") +
  labs(title = "The one-day gaps were unusual, but the four-day gap was not",
       subtitle = "Abnormal returns with RSP as the benchmark",
       x = "Invested minus other competitors (percentage points)", y = "Number of windows")
save_figure(figure + no_title, "fig_placebo", w = 7, h = 3)


earlier <- prices |>
  filter(date %in% as.Date(c("2026-10-26", "2026-11-20"))) |>
  arrange(date) |>
  summarize(earlier = 100 * (last(adjusted) / first(adjusted) - 1), .by = symbol)
rebound <- car_of(key_periods[1]) |>
  filter(!is.na(group)) |>
  left_join(earlier, by = "symbol")
rebound_left <- c("Marvell", "Corning", "TSMC", "Ambarella", "Coherent")   # labels placed on the left to avoid overlap
figure <- ggplot(rebound, aes(earlier, CAR, color = role)) +
  geom_point(aes(shape = invested), size = 3, stroke = 1.2, fill = "white") +
  geom_text(aes(x = earlier + if_else(company %in% rebound_left, -0.7, 0.7), label = company,
                hjust = if_else(company %in% rebound_left, 1, 0)),
            size = 3.3, color = "#444444", show.legend = FALSE) +
  scale_color_manual(values = c(Competitor = comp_blue, Supplier = supplier_org)) +
  scale_shape_manual(values = c(`TRUE` = 19, `FALSE` = 21),
                     labels = c(`TRUE` = "NVIDIA investment", `FALSE` = "No NVIDIA investment")) +
  scale_x_continuous(expand = expansion(mult = 0.1)) +
  expand_limits(x = 0, y = 0) +
  labs(title = "The invested competitors had fallen furthest before Huang returned",
       x = "Price change, Oct 26 to Nov 20 (%)", y = "Abnormal return, Nov 23 (points)")
save_figure(figure + no_title, "fig_rebound", w = 7, h = 4.2)


nodes <- tibble(x = c(0, 2, 4), y = c(0, 1.3, 0), node = c("T", "U", "Y"),
                label = c("NVIDIA investment", "How closely the company\nalready works with NVIDIA",
                          "Abnormal return\non the event day"),
                ly = c(-0.42, 1.78, -0.47))
circles <- expand_grid(nodes, angle = seq(0, 2 * pi, length.out = 80)) |>
  mutate(x = x + 0.2 * cos(angle), y = y + 0.2 * sin(angle))
arrows <- tibble(x = c(1.78, 2.22, 0.28), y = c(1.16, 1.16, 0), xend = c(0.24, 3.76, 3.72), yend = c(0.16, 0.16, 0))
figure <- ggplot() +
  geom_segment(data = arrows, aes(x, y, xend = xend, yend = yend), color = "#666666", linewidth = 0.7,
               arrow = arrow(length = unit(0.25, "cm"), type = "closed")) +
  geom_polygon(data = circles, aes(x, y, group = node, linetype = node == "U"), color = ink, fill = "white") +
  geom_text(data = nodes, aes(x, y, label = node), fontface = "bold", size = 5) +
  geom_text(data = nodes, aes(x, ly, label = label), size = 3.7, color = "#444444", lineheight = 0.95) +
  scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "22"), guide = "none") +
  coord_equal(xlim = c(-1, 5), ylim = c(-0.8, 2.1)) +
  theme_void()
save_figure(figure + no_title, "fig_dag", w = 6, h = 2.7)
