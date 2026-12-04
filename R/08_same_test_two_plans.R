# =============================================================================
# 08_same_test_two_plans.R  —  Chart 6: both plans face the same three tests.
#
# Math rationale:
#  A. Required production pace. A target Q_T reached from Q_0 in n years needs
#     compound growth g = (Q_T / Q_0)^(1/n) - 1. We compare each path with the
#     fastest decade Venezuela has recorded (+1.6 mb/d, 1948-57).
#  B. Capital needed. Renace's own figures imply a capital intensity
#     k = $160B / (2.908 - 1.118) mb/d  ≈ $89,000 per daily barrel. Applying the
#     SAME k to Machado's 4.7 mb/d target gives the capital it implies.
#  C. Debt in 2036 (median, 70% haircut) under each plan's own growth goal vs a
#     realistic path, taken from the Monte Carlo in 04_debt_fan_chart.R.
# Each plan is held to the other's yardstick: that is what makes the test fair.
# =============================================================================

op <- oil_plans
renace_path <- renace |> transmute(year, mbd = c(op$base_mbd, 1.207, 1.397, 1.588, 1.807, 2.034,
                                                2.267, 2.440, 2.594, 2.722, 2.829, 2.908),
                                   plan = "Renace (Rodríguez)")
g_machado <- (op$machado_target / op$base_mbd)^(1 / op$machado_years) - 1
machado_path <- tibble(year = op$base_year + 0:op$machado_years,
                       mbd  = op$base_mbd * (1 + g_machado)^(0:op$machado_years),
                       plan = "Tierra de Gracia (Machado)")
record_path <- tibble(year = op$base_year + 0:op$machado_years,
                      mbd  = op$base_mbd + op$record_gain_per_decade / 10 * (0:op$machado_years),
                      plan = "Fastest decade on record, extended (+1.6 mb/d per decade)")
paths <- bind_rows(renace_path, machado_path, record_path)

k <- op$renace_capex / (tail(renace_path$mbd, 1) - op$base_mbd)          # USD bn per mb/d
machado_needed <- (op$machado_target - op$latest_mbd) * k
message("Capital intensity: ~$", round(k), ",000 per daily barrel; Machado target needs ~$", round(machado_needed), "B")

# Royalty cap arithmetic at Renace's 2031 volumes and prices
gross_2031  <- 2.267e6 * 365 * renace$brent[renace$year == 2031] * (56.6 / 68.8) / 1e9   # Venezuelan crude price
royalty_gap <- gross_2031 * (op$royalty_renace_avg - op$royalty_machado_cap)
extra_output_needed <- op$royalty_renace_avg / op$royalty_machado_cap - 1
message("Royalty cap costs ~$", round(royalty_gap, 1), "B a year at 2031 volumes (",
        percent(royalty_gap / 200.9, accuracy = 0.1), " of GDP); output must rise ",
        percent(extra_output_needed), " to keep royalty revenue whole.")

plan_cols <- c("Renace (Rodríguez)" = pal$orange, "Tierra de Gracia (Machado)" = pal$blue,
               "Fastest decade on record, extended (+1.6 mb/d per decade)" = pal$gray)

p_a <- ggplot(paths, aes(year, mbd, colour = plan, linetype = plan)) +
  geom_line(linewidth = 1.1) +
  geom_point(data = paths |> group_by(plan) |> filter(year == max(year)), size = 2.4) +
  scale_colour_manual(values = plan_cols) +
  scale_linetype_manual(values = c("solid", "solid", "22") |> setNames(names(plan_cols))) +
  scale_y_continuous(labels = function(v) paste0(v, " mb/d"), limits = c(0, 5)) +
  labs(title = "A: Renace must match Venezuela's best oil decade; Machado must beat it",
       subtitle = paste0("Crude output, million barrels a day. Renace needs ",
                         percent((2.908 / op$base_mbd)^(1 / 11) - 1, accuracy = 0.1), " a year for 11 years; Machado ",
                         percent(g_machado, accuracy = 0.1), " a year for 15 years."),
       x = NULL, y = NULL) +
  theme_medium() + theme(legend.direction = "vertical")

capex_df <- tibble(
  plan  = factor(c("Renace (Rodríguez)", "Tierra de Gracia (Machado)"), levels = names(plan_cols)[1:2]),
  needed = c(op$renace_capex, machado_needed),
  stated_low = c(op$renace_capex, op$machado_stated_low),
  stated_high = c(op$renace_capex, op$machado_stated_high))

p_b <- ggplot(capex_df, aes(y = plan)) +
  geom_col(aes(x = needed, fill = plan), width = 0.55, alpha = 0.35) +
  geom_segment(aes(x = stated_low, xend = stated_high, yend = plan, colour = plan), linewidth = 1.2) +
  geom_point(aes(x = stated_low, colour = plan), size = 2.5) +
  geom_point(aes(x = stated_high, colour = plan), size = 2.5) +
  geom_text(aes(x = needed, label = paste0("needs ~$", round(needed), "B")), hjust = -0.1, size = 3.3, colour = pal$text) +
  scale_fill_manual(values = plan_cols, guide = "none") +
  scale_colour_manual(values = plan_cols, guide = "none") +
  scale_x_continuous(labels = dollar_format(suffix = "B"), limits = c(0, 400)) +
  labs(title = "B: Capital stated (dots) vs capital needed (bar)",
       subtitle = paste0("Oil investment over the plan, at Renace's own cost of ~$", round(k),
                         ",000 per barrel a day of new capacity"), x = NULL, y = NULL) +
  theme_medium() + theme(panel.grid.major.y = element_blank())

debt_c <- summary_2036 |>
  filter(haircut == 0.70, rule == "no_rule") |>
  mutate(label = case_when(str_detect(scenario, "Renace") ~ "Renace's growth goal (6.3%)",
                           str_detect(scenario, "Machado") ~ "Machado's growth goal (7.6%)",
                           str_detect(scenario, "Realistic") ~ "Realistic (3.5%)",
                           TRUE ~ "Stress (1.5%, higher rates)"),
         label = fct_reorder(label, median_2036),
         is_plan = str_detect(scenario, "Renace|Machado"))

p_c <- ggplot(debt_c, aes(median_2036, label, fill = is_plan)) +
  geom_col(width = 0.6) +
  geom_vline(xintercept = 60, linetype = "dotted", colour = pal$text2) +
  geom_text(aes(label = paste0(round(median_2036), "%")), hjust = -0.2, size = 3.3, colour = pal$text) +
  scale_fill_manual(values = c(`TRUE` = pal$blue, `FALSE` = pal$gray), guide = "none") +
  scale_x_continuous(labels = function(v) paste0(v, "%"), expand = expansion(mult = c(0, 0.15))) +
  labs(title = "C: Debt looks manageable only on each plan's own growth goal",
       subtitle = "Median external debt in 2036, % of GDP, after a 70% haircut. Dotted line: 60%.",
       x = NULL, y = NULL,
       caption = paste0("Production: Renace Tabla 27; Machado 4.7 mb/d in 15 years (AS/COA 2025 summary); record decade from Moatti & Muci (2019).\n",
                        "Capital: Renace para. 280 ($160B); Machado $100–200B as reported by Portafolio and Reuters (Nov 30, 2026).\n",
                        "Debt: Monte Carlo in R/04 (Machado's fiscal path is unpublished; Renace's primary balance is used for both).")) +
  theme_medium() + theme(panel.grid.major.y = element_blank())

fig6 <- p_a / p_b / p_c + plot_layout(heights = c(1.3, 0.7, 0.9))
save_fig(fig6, "fig6_same_test_two_plans", width = 9, height = 12)
