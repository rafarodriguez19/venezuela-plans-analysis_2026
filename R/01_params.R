# =============================================================================
# 01_params.R  —  Every number the models use lives here, with its source.
# Change a value here and re-run run_all.R; nothing else needs editing.
# =============================================================================

# ---- 1. Debt stock, end-2025 (USD bn) — Plan Venezuela Renace, Tabla 3 -----
debt <- list(
  total          = 237.544,  # headline public-sector liabilities
  intra_public   = 35.282,   # pagarés 25.299 + pensiones 6.209 + cert. 3.534 + BANDES 0.240
  multilateral   = 4.163,    # IDB + CAF: not haircut (preferred creditors)
  gdp_2025       = 98.1      # nominal GDP, USD bn
)
debt$external_facing <- debt$total - debt$intra_public          # ~202.3

# ---- 2. Renace macro path, 2025-2036 — Tablas 27 and 29 -----------------------
renace <- tibble::tibble(
  year       = 2025:2036,
  gdp_usd    = c(98.1, 122.5, 137.2, 150.4, 167.3, 182.5, 200.9,
                 217.8, 235.0, 253.4, 271.7, 290.6),              # nominal USD bn
  pb_pct     = c(-4.0, -3.2, -3.3, -3.0, -1.9, -1.7, 0.0,
                  0.2,  0.3,  0.7,  0.8,  1.0),                    # public primary balance, % GDP
  brent      = c(68.3, 99.1, 85.5, 75.8, 72.3, 70.3, 68.8,
                 68.8, 68.8, 68.8, 68.8, 68.8),                    # USD/bbl (IMF WEO Oct-2026 path)
  brent_be   = c(NA, 106.0, 101.0, 86.8, 78.8, 76.1, 68.6,
                 68.1, 67.7, 66.2, 65.7, 64.6)                     # Brent price that balances the primary budget
)

# ---- 3. Debt Monte Carlo settings ---------------------------------------------
mc <- list(
  n_sims      = 10000,
  seed        = 2026,
  haircuts    = c(0, 0.50, 0.70, 0.75),  # nominal haircut on restructurable external debt
  oil_sigma   = 0.30,   # annual s.d. of log oil-price shocks (Hausmann & Rigobon 2002: 30-35%)
  oil_phi     = 0.85,   # persistence of oil-price deviations (AR(1) in logs)
  rev_share   = 0.10,   # hydrocarbon revenue, share of GDP (Renace: 8.6-11.9%)
  oil_gdp     = 0.20,   # hydrocarbons in nominal GDP (Renace 2026: 23%; 2036: 19%)
  kappa       = 0.15,   # real-growth response to oil-price change
  growth_sd   = 0.02,   # other real-growth noise
  # Share of an oil WINDFALL that reaches the primary balance.
  # 0.30 = historical behaviour (windfalls spent: Santos 2017);
  # 1.00 = a rules-based stabilization fund saves it.
  windfall_to_budget = c(no_rule = 0.30, saving_rule = 1.00)
)

# Dollar-GDP growth scenarios (decimal per year)
growth_scenarios <- list(
  "Renace's own path" = list(
    g = diff(renace$gdp_usd) / head(renace$gdp_usd, -1), r = 0.05, pb_shift = 0),
  "Machado's goal: triple GDP in 15 years (7.6% real)" = list(
    g = rep((1.076 * 1.02) - 1, 11), r = 0.05, pb_shift = 0),   # her fiscal path is unpublished: Renace's is used
  "Realistic: 3.5% real growth, no real appreciation" = list(
    g = rep((1.035 * 1.02) - 1, 11), r = 0.05, pb_shift = 0),
  "Stress: 1.5% real growth, higher rates" = list(
    g = rep((1.015 * 1.02) - 1, 11), r = 0.07, pb_shift = -0.01)
)

# ---- 4. KPMG custody account, Jan-Sep 2026 (USD bn) — Figures 3, 22, 24 -------
custody_flows <- tibble::tibble(
  step  = c("Deposits + interest", "Electronic FX sales",
            "Legacy FX auctions", "Cash dollars to banks",
            "Cash dollars held at BCV", "Direct vendor payments"),
  value = c(12.2637 + 0.0125, -9.3220, -2.0877, -0.3569, -0.1929, -0.1331),
  type  = c("inflow", "fx", "fx", "fx", "fx", "other")
)
monthly_disbursed <- c(0.4999, 0.9646, 1.2021, 2.0182, 1.7106,
                       1.8637, 1.5063, 0.8706, 1.4713)   # Jan..Sep 2026

# Parallel-market premium over the official rate, by month (decimal).
# Mar-Sep follow Rio Times market data (peak 46.5% mid-March, 10.1% on 6 Aug,
# 17-19% in Sep). Jan-Feb are ASSUMPTIONS: no published series.
premium <- tibble::tibble(
  month   = month.abb[1:9],
  low     = c(.30, .30, .40, .35, .30, .18, .10, .10, .14),
  central = c(.45, .45, .45, .40, .35, .25, .15, .12, .18),
  high    = c(.55, .55, .47, .45, .38, .30, .20, .14, .19)
)

# Corporate FX buyers by sector (USD bn) — KPMG Figure 27, regrouped
fx_sectors <- tibble::tibble(
  group = c("Food, consumer, home goods, fashion, auto, leisure",
            "Business & administrative services",
            "Capacity-building: agriculture, industry, construction, energy, transport",
            "Healthcare & pharma", "Technology & professional services",
            "Education & financial"),
  value = c(4.203, 2.219, 1.867, 0.532, 0.522, 0.023),
  capacity = c(FALSE, FALSE, TRUE, FALSE, FALSE, FALSE)
)

# ---- 5. Capital flight, 1984-2013 — Reinhart & Santos (2015), Table 5 ---------
capital_flight <- tibble::tibble(
  year = 1984:2013,
  pct_gdp_parallel = c(6.8, 3.1, 2.9, -1.6, -4.7, 7.2, 6.3, 4.6, 1.7, -1.5,
                       6.2, 6.2, 3.8, 6.7, 6.7, 4.2, 5.2, 7.7, 10.6, 6.8,
                       11.8, 10.4, 5.0, 16.3, 13.5, 20.1, 14.5, 12.2, 8.1, 11.4),
  pct_gdp_official = c(3.5, 1.7, 1.6, -1.0, -2.7, 7.1, 6.3, 4.6, 1.7, -1.5,
                       5.7, 4.4, 3.5, 6.7, 6.7, 4.2, 5.2, 7.7, 10.6, 4.5,
                       7.8, 8.2, 4.0, 7.8, 6.5, 7.1, 7.5, 6.1, 3.1, 2.0),
  pct_exports      = c(13.6, 7.2, 8.3, -3.9, -12.0, 21.4, 17.3, 16.4, 7.2, -6.2,
                       20.4, 17.7, 10.4, 24.3, 34.7, 19.6, 18.2, 35.3, 36.7, 13.9,
                       22.2, 21.1, 11.2, 25.6, 21.6, 40.8, 30.8, 20.8, 12.3, 9.7)
)
capital_flight$controls <- with(capital_flight,
  year <= 1989 | (year >= 1994 & year <= 1996) | year >= 2003)

# ---- 6. Hurdle rate (WACC) assumptions — all ADJUSTABLE ----------------------
wacc <- list(
  rf          = 0.0425, # US 10-year Treasury yield: update to today's value
  erp         = 0.045,  # mature-market equity risk premium (Damodaran-style)
  beta        = 1.0,
  vol_ratio   = 1.5,    # equity / bond volatility: scales spread into equity CRP
  debt_weight = 0.40,
  tax         = 0.34,   # Venezuelan corporate income tax, top rate
  corp_premium= 0.020,  # corporate borrowing premium over the sovereign
  spread_grid = seq(0.04, 0.16, by = 0.0025),   # post-restructuring sovereign spread
  currency_share = c(0.15, 0.30)  # share of spread that is convertibility risk (removed by dollarization)
)

# ---- 6b. Oil plans compared (Fig 6) ----------------------------------------------
oil_plans <- list(
  base_year = 2025, base_mbd = 1.118,          # 2025 output (Renace, Tabla 27)
  latest_mbd = 1.158,                          # OPEC secondary sources, Oct 2026
  record_gain_per_decade = 1.6,                # mb/d, 1948-57 (Moatti & Muci 2019, p. 18)
  machado_target = 4.7, machado_years = 15,    # Tierra de Gracia (AS/COA 2025 summary)
  renace_capex = 160,                          # USD bn, 2026-2036 (Renace, para. 280)
  machado_stated_low = 100, machado_stated_high = 200,  # press reports, Nov 30 2026 (Portafolio; Reuters)
  royalty_renace_avg = 0.26, royalty_machado_cap = 0.20 # Renace para. 281; Portafolio
)

# ---- 7. Economy structure and oil shock (illustrative calibration) -----------
# Shares of nominal dollar GDP. "Renace 2036" uses hydrocarbon GDP 18.8% and
# non-oil exports 7.9% of GDP from Tablas 27 and 31.
structures <- tibble::tibble(
  structure  = c("Renace 2036 structure", "Diversified: tradables 20% of GDP",
                 "Diversified + less oil-driven demand"),
  oil        = c(0.19, 0.15, 0.15),
  tradables  = c(0.08, 0.20, 0.20),
  nontrad    = c(0.73, 0.65, 0.65),
  rho_nt_oil = c(0.60, 0.60, 0.40)   # Hausmann-Rigobon: tradables absorb shocks, lowering this
)
sector_sd <- c(oil = 0.30, tradables = 0.08, nontrad = 0.06)
rho_tr_oil <- 0.10   # non-oil tradables weakly tied to oil
rho_tr_nt  <- 0.20
oil_shock  <- -0.30  # one-standard-deviation fall in the oil price
