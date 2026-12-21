
library(tidyverse)

# ---- 0. Settings (FM choices) -----------------------------------------------
prices_file <- "data/prices.csv"
out_dir     <- "output/fm_replication"
est_len     <- 120

events <- tibble(
  event = c("Resignation", "Reinstatement"),
  day0  = as.Date(c("2026-11-12", "2026-11-23"))
)

windows <- tibble(
  window = c("[0, 0]", "[0, +1]", "[-1, +1]", "[-3, +3]"),
  from   = c(0, 0, -1, -3),
  to     = c(0, 1,  1,  3)
)

benchmarks <- c("SOX" = "sox", "S&P 500" = "spx")

# FM results slide: "120-day estimation window before each window".
# TRUE  = the estimation window ends the day before the window starts.
# FALSE = every estimation window ends on Day -1 (as in the Day-0 model).
# Both give the same numbers for [0, 0] and [0, +1]. If [-1, +1] or [-3, +3]
# do not match the FM slides, switch this and compare with the workbook.
est_before_each_window <- TRUE

overlap_drop <- as.Date(c("2026-11-11", "2026-11-12", "2026-11-13"))

# ---- 1. Data: daily returns in percent ---------------------------------------
# FM used daily returns from closing prices; simple returns are assumed here
# (check against the workbook).
prices <- read_csv(prices_file, show_col_types = FALSE) |>
  mutate(date = as.Date(date)) |>
  arrange(date)

returns <- prices |>
  mutate(
    r_nvda = 100 * (nvda / lag(nvda) - 1),
    r_sox  = 100 * (sox  / lag(sox)  - 1),
    r_spx  = 100 * (spx  / lag(spx)  - 1)
  ) |>
  filter(!is.na(r_nvda), !is.na(r_sox), !is.na(r_spx)) |>
  mutate(t = row_number())          # trading-day counter

# ---- 2. One event study: market model, CAR and t-test ------------------------
event_study <- function(day0, from, to, bench, drop_dates = as.Date(character())) {
  i0 <- returns$t[returns$date == day0]
  if (length(i0) != 1) stop("Day 0 not found in the data: ", day0)

  # Event window
  win <- returns |> filter(t >= i0 + from, t <= i0 + to)

  # Estimation window: the 120 trading days before it (optionally skipping dates)
  est_end <- if (est_before_each_window) i0 + from - 1 else i0 - 1
  est <- returns |>
    filter(t <= est_end, !(date %in% drop_dates)) |>
    slice_tail(n = est_len)
  if (nrow(est) < est_len) stop("Not enough history for a 120-day window before ", day0)

  # Step 1: market model
  x   <- est[[paste0("r_", bench)]]
  y   <- est$r_nvda
  fit <- lm(y ~ x)
  a   <- unname(coef(fit)[1])
  b   <- unname(coef(fit)[2])
  s2  <- sum(resid(fit)^2) / df.residual(fit)       # residual variance, df = 118

  # Steps 2-3: AR and CAR
  x_win    <- win[[paste0("r_", bench)]]
  expected <- a + b * x_win
  ar       <- win$r_nvda - expected
  car      <- sum(ar)

  # Step 4: forecast standard error of the CAR
  # Var(CAR) = s2 * ( L + 1' X0 (X'X)^-1 X0' 1 ); for one day this is
  # s2 * (1 + 1/n + (x0 - mean(x))^2 / Sxx)
  X     <- cbind(1, x)
  X0    <- cbind(1, x_win)
  L     <- nrow(win)
  se    <- sqrt(s2 * (L + sum(X0 %*% solve(crossprod(X)) %*% t(X0))))
  tstat <- car / se
  df    <- df.residual(fit)

  tibble(
    est_start = min(est$date), est_end = max(est$date),
    alpha = a, beta = b, corr = cor(x, y),
    actual = sum(win$r_nvda), expected = sum(expected),
    car = car, se = se, t = tstat, df = df,
    p = 2 * pt(-abs(tstat), df)
  )
}

# ---- 3. Run every event x window x benchmark ---------------------------------
grid <- crossing(events, windows, benchmark = names(benchmarks))

results <- vector("list", nrow(grid))
for (k in seq_len(nrow(grid))) {
  g <- grid[k, ]
  results[[k]] <- bind_cols(
    g,
    event_study(g$day0, g$from, g$to, benchmarks[[g$benchmark]])
  )
}
results <- bind_rows(results) |>
  mutate(
    event  = factor(event, levels = events$event),
    window = factor(window, levels = windows$window),
    benchmark = factor(benchmark, levels = names(benchmarks))
  ) |>
  arrange(benchmark, event, window)

# ---- 4. Overlap check (reinstatement, Day 0) ---------------------------------
reinstate_day0 <- events$day0[events$event == "Reinstatement"]
overlap <- vector("list", length(benchmarks))
for (j in seq_along(benchmarks)) {
  base <- event_study(reinstate_day0, 0, 0, benchmarks[[j]])
  drop <- event_study(reinstate_day0, 0, 0, benchmarks[[j]], drop_dates = overlap_drop)
  overlap[[j]] <- tibble(
    benchmark = names(benchmarks)[j],
    car_base = base$car, t_base = base$t,
    car_drop = drop$car, t_drop = drop$t,
    est_start_drop = drop$est_start
  )
}
overlap <- bind_rows(overlap)

# ---- 5. Tables as on the FM slides -------------------------------------------
fmt_p <- function(p) if_else(p < 0.001, "< 0.001", sprintf("%.3f", p))

day0_table <- results |>
  filter(window == "[0, 0]") |>
  transmute(benchmark, event,
            est_window = paste(format(est_start, "%b %d"), "-", format(est_end, "%b %d")),
            alpha = round(alpha, 3), beta = round(beta, 3), corr = round(corr, 3),
            actual = round(actual, 2), expected = round(expected, 2),
            AR = round(car, 2), t = round(t, 2), p = fmt_p(p))

window_table <- results |>
  transmute(benchmark, event, window, CAR = round(car, 2), t = round(t, 2), p = fmt_p(p))

# ---- 6. Compare with the numbers reported in the FM slides -------------------
fm_reported <- tribble(
  ~benchmark, ~event,          ~window,    ~car_fm,
  "SOX",     "Resignation",   "[0, 0]",    -3.95,
  "SOX",     "Resignation",   "[0, +1]",   -4.25,
  "SOX",     "Resignation",   "[-1, +1]",  -3.76,
  "SOX",     "Resignation",   "[-3, +3]", -18.88,
  "SOX",     "Reinstatement", "[0, 0]",    24.14,
  "SOX",     "Reinstatement", "[0, +1]",   22.80,
  "SOX",     "Reinstatement", "[-1, +1]",  14.47,
  "SOX",     "Reinstatement", "[-3, +3]",   4.71,
  "S&P 500", "Resignation",   "[0, 0]",    -3.50,
  "S&P 500", "Resignation",   "[0, +1]",   -4.58,
  "S&P 500", "Resignation",   "[-1, +1]",  -3.80,
  "S&P 500", "Resignation",   "[-3, +3]", -16.14,
  "S&P 500", "Reinstatement", "[0, 0]",    22.17,
  "S&P 500", "Reinstatement", "[0, +1]",   17.60,
  "S&P 500", "Reinstatement", "[-1, +1]",  11.38,
  "S&P 500", "Reinstatement", "[-3, +3]",   4.33
)

check <- results |>
  mutate(across(c(benchmark, event, window), as.character)) |>
  select(benchmark, event, window, car) |>
  left_join(fm_reported, by = c("benchmark", "event", "window")) |>
  mutate(car = round(car, 2), diff = round(car - car_fm, 2),
         match = abs(diff) <= 0.01)

# ---- 7. Print and save --------------------------------------------------------
cat("\n== Day-0 abnormal returns and market models ==\n")
print(day0_table, width = Inf)
cat("\n== CAR by event window ==\n")
print(window_table, n = Inf)
cat("\n== Overlap check (reinstatement, Day 0; FM: SOX 24.14 -> 24.24, S&P 22.17 -> 22.13) ==\n")
print(overlap |> mutate(across(where(is.numeric), \(v) round(v, 2))), width = Inf)
cat("\n== Check against FM slides (match = within 0.01 pp) ==\n")
print(check, n = Inf)

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
write_csv(results, file.path(out_dir, "results_all.csv"))
write_csv(day0_table, file.path(out_dir, "day0_table.csv"))
write_csv(window_table, file.path(out_dir, "window_table.csv"))
write_csv(overlap, file.path(out_dir, "overlap_check.csv"))
write_csv(check, file.path(out_dir, "check_vs_fm.csv"))

# Figure: Day-0 actual, expected and abnormal return (FM slide 8)
fig <- results |>
  filter(window == "[0, 0]", benchmark == "SOX") |>
  select(event, Actual = actual, Expected = expected, Abnormal = car) |>
  pivot_longer(-event, names_to = "series", values_to = "value") |>
  mutate(series = factor(series, levels = c("Actual", "Expected", "Abnormal")))

p <- ggplot(fig, aes(event, value, fill = series)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = sprintf("%.1f", value)),
            position = position_dodge(width = 0.8),
            vjust = if_else(fig$value >= 0, -0.4, 1.2), size = 3.5) +
  geom_hline(yintercept = 0) +
  labs(title = "Day-0 return, % (benchmark: SOX)", x = NULL, y = "%", fill = NULL) +
  theme_minimal()
ggsave(file.path(out_dir, "day0_returns.png"), p, width = 7, height = 4.5, dpi = 150)

cat("\nSaved tables and figure to", out_dir, "\n")
