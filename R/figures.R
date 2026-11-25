suppressPackageStartupMessages(library(ggplot2))

ink <- "#122837"
muted <- "#4C6371"
blue <- "#275E8C"
teal <- "#0B716B"
rust <- "#B2472C"
grid_line <- "#E1E8EB"

percent_axis <- function(step = 1) scales::label_percent(accuracy = step)

chart_theme <- function() {
  theme_minimal(base_size = 12, base_family = "sans") +
    theme(
      plot.background = element_rect(fill = "white", color = NA),
      plot.margin = margin(12, 17, 12, 14),
      plot.title = element_text(color = ink, face = "bold", size = 17, margin = margin(b = 4)),
      plot.subtitle = element_text(color = muted, size = 10.7, margin = margin(b = 14), lineheight = 1.14),
      axis.text = element_text(color = muted, size = 10),
      axis.title = element_text(color = ink, size = 10.5),
      axis.title.x = element_text(margin = margin(t = 8)),
      axis.title.y = element_text(margin = margin(r = 8)),
      panel.grid.major = element_line(color = grid_line, linewidth = .35),
      panel.grid.minor = element_blank(),
      panel.spacing = grid::unit(1.05, "lines"),
      strip.text = element_text(color = ink, face = "bold", size = 10.5, hjust = 0,
                                margin = margin(b = 6, t = 3)),
      legend.position = "bottom", legend.title = element_blank(),
      legend.text = element_text(color = ink, size = 9.5),
      legend.key.width = grid::unit(1.2, "lines")
    )
}
