# =============================================================================
# 03_cashflow_waterfall.R  —  Chart 1: where the custody account's money went.
#
# Math rationale: a waterfall is a running sum. Each bar spans from the
# cumulative total before the step to the cumulative total after it, so the
# final bar must equal deposits + interest - all disbursements. If the ledger
# did not reconcile, the last bar would not match KPMG's reported balances
# ($168.6M in custody + $15.0M in the BCV operating account = $183.6M).
#
# The FX rent pool: a buyer of Q dollars at the official rate who could resell
# at a parallel premium p earns Q * p / (1 + p) in dollars.
# =============================================================================

# ---- 1. Waterfall data -------------------------------------------------------
wf <- custody_flows |>
  mutate(end   = cumsum(value),
         start = lag(end, default = 0))
remaining <- tail(wf$end, 1)

wf <- wf |>
  bind_rows(tibble(step = "Still in accounts (Sep 30)", value = remaining,
                   type = "balance", end = remaining, start = 0)) |>
  mutate(step = factor(step, levels = step),
         id   = row_number(),
         label = ifelse(abs(value) >= 0.1,
                        dollar(abs(value), accuracy = 0.01, suffix = "B"),
                        dollar(abs(value) * 1000, accuracy = 1, suffix = "M")))

stopifnot(abs(remaining - 0.1836) < 0.002)   # reconciles to KPMG balances

fx_sold <- -sum(custody_flows$value[custody_flows$type == "fx"])
fx_distributed <- fx_sold - 0.1929            # cash still held at BCV is not yet sold

# ---- 2. Rent pool under low / central / high premium paths --------------------
rent <- premium |>
  pivot_longer(-month, names_to = "scenario", values_to = "p") |>
  group_by(scenario) |>
  summarise(rent_bn = sum(monthly_disbursed * p / (1 + p)),
            share   = rent_bn / sum(monthly_disbursed), .groups = "drop")
write_csv(rent, "output/tables/fx_rent_pool.csv")
print(rent)

# ---- 3. Chart: waterfall (top) + who bought the dollars (bottom) --------------
fill_map <- c(inflow = pal$blue, fx = pal$orange, other = pal$gray, balance = pal$navy)

p_wf <- ggplot(wf) +
  geom_rect(aes(xmin = id - 0.38, xmax = id + 0.38,
                ymin = pmin(start, end), ymax = pmax(start, end), fill = type),
            colour = "white", linewidth = 0.5) +
  geom_text(aes(x = id, y = pmax(start, end), label = label),
            vjust = -0.5, size = 3.2, colour = pal$text) +
  scale_x_continuous(breaks = wf$id, labels = str_wrap(as.character(wf$step), 12)) +
  scale_y_continuous(breaks = seq(0, 12, by = 2), labels = dollar_format(accuracy = 1, suffix = "B"),
                     expand = expansion(mult = c(0, 0.08))) +
  scale_fill_manual(values = fill_map, guide = "none") +
  labs(title = "Venezuela's oil dollars, Jan–Sep 2026: 96% were sold as cheap FX",
       subtitle = paste0("U.S. Treasury custody account. Foreign-exchange sales (orange) absorbed ",
                         dollar(fx_distributed, accuracy = 0.01, suffix = "B"), " of ",
                         "$12.26B", " deposited."),
       x = NULL, y = NULL) +
  theme_medium() +
  theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(size = 8.5))

central <- rent |> filter(scenario == "central")
p_sec <- fx_sectors |>
  mutate(group = fct_reorder(str_wrap(group, 38), value)) |>
  ggplot(aes(x = value, y = group, fill = capacity)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = dollar(value, accuracy = 0.01, suffix = "B")),
            hjust = -0.15, size = 3.2, colour = pal$text) +
  scale_fill_manual(values = c(`TRUE` = pal$blue, `FALSE` = pal$gray), guide = "none") +
  scale_x_continuous(labels = dollar_format(suffix = "B"), expand = expansion(mult = c(0, 0.18))) +
  labs(title = "Who bought the dollars: companies, by sector ($9.37B)",
       subtitle = paste0("Capacity-building sectors (blue) received ",
                         percent(1.867 / sum(fx_sectors$value), accuracy = 1),
                         ". Estimated arbitrage rent at the parallel rate: ",
                         dollar(rent$rent_bn[rent$scenario == "low"], accuracy = 0.1, suffix = "B"), "–",
                         dollar(rent$rent_bn[rent$scenario == "high"], accuracy = 0.1, suffix = "B"), "."),
       x = NULL, y = NULL,
       caption = paste("Sources: KPMG / U.S. Department of State, Report on Venezuela Custody Account Operations,",
                       "Jan–Sep 2026 (Figs. 3, 22, 24, 27).\nRent = Σ monthly FX sold × p/(1+p);",
                       "parallel premium p from market data (Mar–Sep), Jan–Feb assumed 30–55%.")) +
  theme_medium() +
  theme(panel.grid.major.y = element_blank())

fig1 <- p_wf / p_sec + plot_layout(heights = c(1.15, 1))
save_fig(fig1, "fig1_custody_cashflow_waterfall", width = 9, height = 10)
