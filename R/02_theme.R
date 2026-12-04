# =============================================================================
# 02_theme.R  —  One visual style for every chart in the article.
# Colours are a colour-blind-checked palette; text never uses series colours.
# =============================================================================
pal <- list(
  blue   = "#257de0", orange = "#f47230", aqua = "#00b894",
  navy   = "#1757ac", gray   = "#9c9c9c", light = "#cce3fd",
  mid    = "#84b9f3", text   = "#191919", text2 = "#666666", grid = "#e6e6e6"
)

theme_medium <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title         = element_text(face = "bold", colour = pal$text, size = rel(1.25)),
      plot.subtitle      = element_text(colour = pal$text2, margin = margin(b = 10)),
      plot.caption       = element_text(colour = pal$text2, size = rel(0.75), hjust = 0),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      axis.text          = element_text(colour = pal$text2),
      axis.title         = element_text(colour = pal$text2, size = rel(0.9)),
      panel.grid.minor   = element_blank(),
      panel.grid.major   = element_line(colour = pal$grid, linewidth = 0.3),
      strip.text         = element_text(face = "bold", colour = pal$text, hjust = 0),
      legend.position    = "top",
      legend.justification = "left",
      legend.title       = element_blank(),
      legend.text        = element_text(colour = pal$text2),
      plot.background    = element_rect(fill = "white", colour = NA),
      plot.margin        = margin(14, 18, 10, 14)
    )
}

# Save at 300 DPI, sized for Medium's content column (2400 px wide).
save_fig <- function(plot, name, width = 8, height = 5) {
  path <- file.path("output/figures", paste0(name, ".png"))
  ggsave(path, plot, width = width, height = height, dpi = 300, bg = "white")
  message("Saved ", path)
  invisible(path)
}
