# =============================================================================
# 04_debt_fan_chart.R  —  Test 1 + Chart 2: debt-to-GDP fan chart, 2025-2036.
#
# Math rationale: debt follows  d_t = d_{t-1} (1 + r) / (1 + g$_t) - pb_t .
# We simulate 10,000 futures. Each draws an oil-price path (AR(1) in logs:
# shocks fade at rate phi), which moves (i) dollar GDP growth g$ and (ii) the
# primary balance pb through oil revenue. Every scenario re-uses the SAME
# random draws ("common random numbers"), so differences between scenarios
# come from policy and assumptions, not from simulation noise.
# The fan's bands are the 10-25-50-75-90th percentiles across simulations.
# =============================================================================

set.seed(mc$seed)
n_years <- 11                                     # 2026..2036
shocks <- list(oil    = matrix(rnorm(mc$n_sims * n_years), mc$n_sims),
               growth = matrix(rnorm(mc$n_sims * n_years), mc$n_sims))

pb_plan <- renace$pb_pct[-1] / 100                # 2026..2036
d0 <- function(h) ((debt$external_facing - debt$multilateral) * (1 - h) +
                     debt$multilateral) / debt$gdp_2025

# Variance of the AR(1) deviation at each horizon, used to keep E[oil price]
# on the plan path (lognormal mean correction).
var_x <- mc$oil_sigma^2 * cumsum(mc$oil_phi^(2 * (0:(n_years - 1))))

simulate_debt <- function(g_path, r, pb_shift, haircut, to_budget) {
  N <- mc$n_sims
  x <- matrix(0, N, n_years)
  x[, 1] <- mc$oil_sigma * shocks$oil[, 1]
  for (t in 2:n_years) x[, t] <- mc$oil_phi * x[, t - 1] + mc$oil_sigma * shocks$oil[, t]
  dx  <- x - cbind(0, x[, -n_years, drop = FALSE])           # change in log oil price
  dev <- exp(sweep(x, 2, var_x / 2)) - 1                     # % deviation from plan price

  real_shock <- 1 + mc$kappa * dx + mc$growth_sd * shocks$growth
  price_eff  <- 1 + mc$oil_gdp * (exp(dx) - 1)
  g  <- sweep(real_shock * price_eff, 2, 1 + g_path, `*`) - 1

  oil_rev_dev <- mc$rev_share * ifelse(dev > 0, to_budget * dev, dev)
  pb <- sweep(oil_rev_dev, 2, pb_plan + pb_shift, `+`)

  d <- matrix(NA_real_, N, n_years + 1)
  d[, 1] <- d0(haircut)
  for (t in 1:n_years) d[, t + 1] <- d[, t] * (1 + r) / (1 + g[, t]) - pb[, t]
  d
}

grid <- expand_grid(scenario = names(growth_scenarios),
                    haircut  = mc$haircuts,
                    rule     = names(mc$windfall_to_budget))

runs <- grid |>
  mutate(paths = pmap(list(scenario, haircut, rule), function(s, h, ru) {
    sc <- growth_scenarios[[s]]
    simulate_debt(sc$g, sc$r, sc$pb_shift, h, mc$windfall_to_budget[[ru]])
  }))

# ---- Test 1 results table ----------------------------------------------------
summary_2036 <- runs |>
  mutate(d2036 = map(paths, ~ .x[, n_years + 1]),
         start_pct     = map_dbl(haircut, d0) * 100,
         median_2036   = map_dbl(d2036, median) * 100,
         p10_2036      = map_dbl(d2036, ~ quantile(.x, 0.10)) * 100,
         p90_2036      = map_dbl(d2036, ~ quantile(.x, 0.90)) * 100,
         prob_below_60 = map_dbl(d2036, ~ mean(.x < 0.60)),
         prob_below_30 = map_dbl(d2036, ~ mean(.x < 0.30))) |>
  select(-paths, -d2036)
write_csv(summary_2036, "output/tables/debt_sustainability_2036.csv")
print(summary_2036, n = Inf, width = Inf)

# ---- Chart 2: fan chart -----------------------------------------------------
fan_data <- runs |>
  filter(haircut %in% c(0.50, 0.70), str_detect(scenario, "Renace|Realistic")) |>
  mutate(q = map(paths, function(m) {
    qs <- apply(m, 2, quantile, probs = c(.10, .25, .50, .75, .90))
    tibble(year = 2025:2036, p10 = qs[1, ], p25 = qs[2, ], p50 = qs[3, ],
           p75 = qs[4, ], p90 = qs[5, ])
  })) |>
  select(-paths) |> unnest(q) |>
  mutate(across(p10:p90, ~ .x * 100),
         panel = factor(paste0(ifelse(str_detect(scenario, "Renace"),
                                      "Renace's growth path", "Realistic growth (3.5% real)"),
                               " \u00b7 ", haircut * 100, "% haircut"),
                        levels = c("Renace's growth path \u00b7 50% haircut",
                                   "Renace's growth path \u00b7 70% haircut",
                                   "Realistic growth (3.5% real) \u00b7 50% haircut",
                                   "Realistic growth (3.5% real) \u00b7 70% haircut")))

no_rule   <- fan_data |> filter(rule == "no_rule")
with_rule <- fan_data |> filter(rule == "saving_rule")

fig2 <- ggplot(no_rule, aes(x = year)) +
  geom_ribbon(aes(ymin = p10, ymax = p90), fill = pal$light) +
  geom_ribbon(aes(ymin = p25, ymax = p75), fill = pal$mid) +
  geom_line(aes(y = p50, colour = "Median, windfalls spent (historical behaviour)"), linewidth = 0.9) +
  geom_line(data = with_rule, aes(y = p50, colour = "Median, windfalls saved (stabilization rule)"),
            linewidth = 0.9, linetype = "22") +
  geom_hline(yintercept = 60, linetype = "dotted", colour = pal$text2) +
  geom_hline(yintercept = 30, linetype = "dotted", colour = pal$text2) +
  facet_wrap(~ panel, ncol = 2) +
  scale_colour_manual(values = c("Median, windfalls spent (historical behaviour)" = pal$navy,
                                 "Median, windfalls saved (stabilization rule)"   = pal$orange),
                      breaks = c("Median, windfalls spent (historical behaviour)",
                                 "Median, windfalls saved (stabilization rule)")) +
  scale_x_continuous(breaks = seq(2025, 2036, 3)) +
  scale_y_continuous(labels = function(v) paste0(v, "%")) +
  coord_cartesian(ylim = c(-25, 200)) +
  labs(title = "Renace's growth path makes a 70% haircut look sufficient. Realistic growth does not",
       subtitle = str_wrap("External-facing public debt, % of GDP. Shaded bands hold 50% (dark) and 80% (light) of 10,000 simulated oil-price and growth paths. Dotted lines: 60% of GDP and 30% (the prudent ceiling for weak institutions).", 100),
       x = NULL, y = NULL,
       caption = paste0("Debt: Renace Tabla 3 (end-2025), excluding $35.3B intra-public claims; multilateral debt not haircut.\n",
                        "Primary balance and dollar GDP: Renace Tablas 27, 29. Oil volatility 30%/yr (Hausmann & Rigobon 2002).")) +
  theme_medium() +
  theme(legend.direction = "vertical")
save_fig(fig2, "fig2_debt_fan_chart", width = 9, height = 7.5)
