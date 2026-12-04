# =============================================================================
# 07_wacc_diversification.R  —  Test 7 + Chart 3.
#
# Part A — hurdle rates. Cost of equity (country-risk-adjusted CAPM):
#   k_e = r_f + beta * ERP + CRP,   CRP = spread * (sigma_equity / sigma_bond)
#   k_d = r_f + spread + corporate premium
#   WACC = (1 - D/V) k_e + D/V k_d (1 - tax)
# Dollarization removes only the CONVERTIBILITY part of the spread, a share
# theta. So  dWACC = theta * spread * [(1 - D/V) * vol_ratio + D/V * (1 - tax)].
# The result is driven by theta, which is the contested empirical parameter:
# the chart shows two values instead of pretending to know it.
#
# Part B — GDP sensitivity to an oil shock. Dollar GDP is a portfolio of
# sectors with weights w and covariance Sigma = D R D. Its volatility is
# sqrt(w' Sigma w). The expected GDP move given an oil-price move s is the
# regression (beta) of each sector on oil:  E[dy | s] = sum_i w_i * rho_i * sigma_i / sigma_oil * s.
# Diversification helps through two channels: a smaller oil weight, and
# (Hausmann & Rigobon 2002) tradables that absorb shocks, lowering the
# correlation of non-tradable demand with oil.
# =============================================================================

# ---- Part A: WACC under managed float vs dollarization -----------------------
wacc_fun <- function(spread, theta = 0) {
  s  <- spread * (1 - theta)
  ke <- wacc$rf + wacc$beta * wacc$erp + s * wacc$vol_ratio
  kd <- wacc$rf + s + wacc$corp_premium
  (1 - wacc$debt_weight) * ke + wacc$debt_weight * kd * (1 - wacc$tax)
}

regimes <- tibble(
  regime = c("Managed float",
             paste0("Dollarized: ", wacc$currency_share * 100, "% of spread is currency risk")),
  theta  = c(0, wacc$currency_share))
regime_cols  <- setNames(c(pal$orange, pal$blue, pal$navy), regimes$regime)
regime_lines <- setNames(c("solid", "solid", "22"), regimes$regime)

wacc_df <- expand_grid(spread = wacc$spread_grid, regimes) |>
  mutate(regime = factor(regime, levels = regimes$regime),
         wacc   = map2_dbl(spread, theta, wacc_fun))
write_csv(wacc_df, "output/tables/wacc_by_regime.csv")

at10 <- wacc_df |> filter(abs(spread - 0.10) < 1e-9)
cut_bps <- round((at10$wacc[at10$theta == 0] - at10$wacc[at10$theta > 0]) * 1e4)
message("WACC cut at a 1,000 bp spread (bps): ", paste(cut_bps, collapse = " / "))

p_wacc <- ggplot(wacc_df, aes(spread * 1e4, wacc, colour = regime, linetype = regime)) +
  geom_line(linewidth = 1) +
  geom_vline(xintercept = 1000, linetype = "dotted", colour = pal$text2) +
  annotate("text", x = 1010, y = max(wacc_df$wacc), hjust = 0, vjust = 1, size = 3,
           colour = pal$text2,
           label = paste0("At 1,000 bp: hurdle rate falls\n", cut_bps[1], "–", cut_bps[2], " bp")) +
  scale_colour_manual(values = regime_cols) +
  scale_linetype_manual(values = regime_lines) +
  scale_x_continuous(labels = comma) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(title = "A: Dollarization lowers hurdle rates only by its currency-risk share",
       subtitle = "Weighted average cost of capital for a Venezuelan project vs the post-restructuring sovereign spread",
       x = "Sovereign spread (basis points)", y = NULL) +
  theme_medium() + theme(legend.direction = "vertical")

# ---- Part B: GDP sensitivity to a one-s.d. oil shock -------------------------
gdp_sensitivity <- function(oil, tradables, nontrad, rho_nt_oil) {
  w  <- c(oil, tradables, nontrad)
  sd <- sector_sd
  R  <- matrix(c(1,          rho_tr_oil, rho_nt_oil,
                 rho_tr_oil, 1,          rho_tr_nt,
                 rho_nt_oil, rho_tr_nt,  1), 3, byrow = TRUE)
  Sigma <- diag(sd) %*% R %*% diag(sd)
  beta  <- Sigma[, 1] / Sigma[1, 1]                 # each sector's beta on oil
  tibble(gdp_sd = sqrt(drop(t(w) %*% Sigma %*% w)),
         shock_effect = sum(w * beta) * oil_shock)
}

div <- structures |>
  mutate(res = pmap(list(oil, tradables, nontrad, rho_nt_oil), gdp_sensitivity)) |>
  unnest(res) |>
  mutate(structure = fct_inorder(str_wrap(structure, 26)))
write_csv(div, "output/tables/gdp_sensitivity_oil_shock.csv")
print(div)

p_div <- ggplot(div, aes(structure, shock_effect)) +
  geom_col(fill = c(pal$orange, pal$blue, pal$navy), width = 0.6) +
  geom_text(aes(label = paste0(percent(shock_effect, accuracy = 0.1),
                               "\n(GDP volatility ", percent(gdp_sd, accuracy = 0.1), ")")),
            vjust = -0.3, size = 3.2, colour = "white", lineheight = 0.9) +
  geom_hline(yintercept = 0, colour = pal$text2) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(title = "B: A larger non-oil export sector cushions an oil-price fall",
       subtitle = "Expected change in dollar GDP after a 30% oil-price fall (one standard deviation)",
       x = NULL, y = NULL,
       caption = paste0("A: risk-free 4.25%, ERP 4.5%, beta 1, equity/bond vol. 1.5, debt 40%, tax 34%, corporate premium 2% (R/01_params.R).\n",
                        "B: illustrative calibration; volatilities 30% oil, 8% tradables, 6% non-tradables; shares from Renace Tablas 27, 31.\n",
                        "Mechanism: Hausmann & Rigobon (2002).")) +
  theme_medium() + theme(panel.grid.major.x = element_blank())

fig3 <- p_wacc / p_div + plot_layout(heights = c(1, 1))
save_fig(fig3, "fig3_wacc_and_diversification", width = 9, height = 10)
