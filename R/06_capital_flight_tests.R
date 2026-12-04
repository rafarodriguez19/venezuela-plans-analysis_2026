# =============================================================================
# 06_capital_flight_tests.R  —  Test 5 + Chart 5: did exchange controls stop
# capital flight? Data: Reinhart & Santos (2015), Table 5, 1984-2013.
#
# Math rationale:
#  * Welch's t-test compares the two means without assuming equal variances
#    (control years are more volatile).
#  * The permutation test asks: if the "control" label were assigned to 20 of
#    the 30 years at random, how often would the gap be at least as large as
#    the one observed? It makes no normality assumption, which matters with
#    n = 20 vs 10 and fat-tailed years such as 2009 (20.1%).
#  * Caveat for the article: years are serially correlated and controls are
#    not randomly assigned (weak fundamentals can cause both controls and
#    flight). These tests describe association, not causation.
# =============================================================================

set.seed(mc$seed)
measures <- c("pct_gdp_parallel", "pct_gdp_official", "pct_exports")

test_one <- function(v, ctrl, n_perm = 10000) {
  obs  <- mean(v[ctrl]) - mean(v[!ctrl])
  perm <- replicate(n_perm, { s <- sample(ctrl); mean(v[s]) - mean(v[!s]) })
  tibble(mean_controls = mean(v[ctrl]), mean_free = mean(v[!ctrl]),
         difference = obs,
         welch_p = t.test(v[ctrl], v[!ctrl])$p.value,
         permutation_p = mean(abs(perm) >= abs(obs)))
}

flight_tests <- map_dfr(measures, function(m) {
  test_one(capital_flight[[m]], capital_flight$controls) |> mutate(measure = m, .before = 1)
})
write_csv(flight_tests, "output/tables/capital_flight_tests.csv")
print(flight_tests)

par_row <- flight_tests |> filter(measure == "pct_gdp_parallel")

# Control periods for shading
episodes <- tibble(start = c(1983.5, 1993.5, 2002.5), end = c(1989.5, 1996.5, 2013.5),
                   label = c("RECADI", "JAC", "CADIVI → DICOM"))

means <- capital_flight |>
  group_by(controls) |>
  summarise(m = mean(pct_gdp_parallel), .groups = "drop")

fig5 <- ggplot(capital_flight, aes(x = year, y = pct_gdp_parallel)) +
  geom_rect(data = episodes, inherit.aes = FALSE,
            aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf), fill = "#fde3d6") +
  geom_text(data = episodes, inherit.aes = FALSE,
            aes(x = (start + end) / 2, y = 22, label = label), size = 3, colour = pal$text2) +
  geom_hline(yintercept = 0, colour = pal$text2, linewidth = 0.3) +
  geom_col(aes(fill = controls), width = 0.7) +
  scale_fill_manual(values = c(`TRUE` = pal$orange, `FALSE` = pal$blue),
                    labels = c(`TRUE` = paste0("Exchange controls (mean ", round(means$m[means$controls], 1), "% of GDP)"),
                               `FALSE` = paste0("Free market (mean ", round(means$m[!means$controls], 1), "% of GDP)"))) +
  scale_y_continuous(labels = function(v) paste0(v, "%"), limits = c(-6, 23)) +
  labs(title = "Exchange controls did not stop capital flight",
       subtitle = paste0("Capital flight, % of GDP at the parallel exchange rate.\nGap: +",
                         round(par_row$difference, 1), " pp under controls (Welch p = ",
                         round(par_row$welch_p, 2), "; permutation p = ", round(par_row$permutation_p, 2), ")."),
       x = NULL, y = NULL,
       caption = paste0("Source: Reinhart & Santos (2015), CID Working Paper 293, Table 5.\n",
                        "No measure (official-rate GDP, parallel-rate GDP, exports) shows significantly less flight under controls.\n",
                        "Association, not causation: weak fundamentals can drive both controls and flight.")) +
  theme_medium() +
  theme(panel.grid.major.x = element_blank())
save_fig(fig5, "fig5_capital_flight_controls", width = 9, height = 5)
