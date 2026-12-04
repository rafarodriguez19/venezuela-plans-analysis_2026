# =============================================================================
# 05_oil_breakeven.R  —  Test 2 + Chart 4: can Renace's budget balance on oil?
#
# Math rationale: if log Brent is normal around the plan path with variance
# v_h at horizon h (the same AR(1) process as the debt model), then
#   P(Brent_t >= BE_t) = 1 - Phi( [ln(BE_t / F_t) + v_h / 2] / sqrt(v_h) ),
# where F_t is the plan's Brent forecast and BE_t the break-even price for a
# zero primary balance (Renace, Tabla 28). The "+ v_h/2" keeps the MEAN price
# on the plan path; because the lognormal is right-skewed, the MEDIAN sits
# below it, so even BE_t = F_t gives a probability under 50%.
# =============================================================================

var_h <- mc$oil_sigma^2 * cumsum(mc$oil_phi^(2 * (0:9)))   # horizons 1..10 (2027..2036)

breakeven <- renace |>
  filter(year >= 2027) |>
  mutate(h = year - 2026,
         v = var_h[h],
         prob_balanced = 1 - pnorm((log(brent_be / brent) + v / 2) / sqrt(v)),
         gap_usd = brent_be - brent)
write_csv(breakeven, "output/tables/oil_breakeven_probability.csv")
print(breakeven |> select(year, brent, brent_be, gap_usd, prob_balanced))

avg_2027_31 <- mean(breakeven$prob_balanced[breakeven$year <= 2031])

fig4 <- ggplot(breakeven, aes(x = factor(year), y = prob_balanced)) +
  geom_col(fill = ifelse(breakeven$year <= 2031, pal$orange, pal$gray), width = 0.65) +
  geom_hline(yintercept = 0.5, linetype = "dotted", colour = pal$text2) +
  geom_text(aes(label = percent(prob_balanced, accuracy = 1)), vjust = -0.5,
            size = 3.2, colour = pal$text) +
  scale_y_continuous(labels = percent, limits = c(0, 0.75), expand = expansion(mult = c(0, 0))) +
  labs(title = paste0("Renace's primary budget balances on oil in about ",
                      percent(avg_2027_31, accuracy = 1), " of years, 2027–31"),
       subtitle = str_wrap("Probability that Brent clears the plan's own break-even price each year. Orange: years before the plan's 2031 balance target. Dotted line: 50%.", 95),
       x = NULL, y = NULL,
       caption = paste0("Break-even and Brent forecast: Plan Venezuela Renace, Tablas 27–28 (IMF WEO Oct-2026 path).\n",
                        "Lognormal Brent, 30% annual volatility, persistence 0.85, mean held on the plan path.")) +
  theme_medium() +
  theme(panel.grid.major.x = element_blank())
save_fig(fig4, "fig4_oil_breakeven_probability", width = 8, height = 4.8)
