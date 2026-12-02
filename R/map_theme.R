# map_theme(): consistent look for all maps -------------------------------------
map_theme <- function(base_size = 9,
                      base_family = "map_font",
                      axes = TRUE,
                      grid = FALSE) {
  
  t <- theme_void(base_size = base_size, base_family = base_family) %+replace%
    theme(
      legend.position   = "right",
      legend.title      = element_text(face = "bold", size = rel(0.95), hjust = 0),
      legend.text       = element_text(size = rel(0.85)),
      legend.key.height = unit(1.1, "lines"),
      legend.key.width  = unit(1.1, "lines"),
      legend.margin     = margin(0, 0, 0, 4),
      legend.key        = element_rect(fill = NA, colour = NA),
      plot.title        = element_text(face = "bold", size = rel(1.15), hjust = 0,
                                       margin = margin(b = 4)),
      plot.subtitle     = element_text(size = rel(0.95), hjust = 0,
                                       margin = margin(b = 4)),
      plot.caption      = element_text(size = rel(0.75), hjust = 1, colour = "grey30",
                                       margin = margin(t = 4)),
      plot.margin       = margin(2, 2, 2, 2)
    )
  
  if (axes) {
    t <- t + theme(
      axis.text         = element_text(size = rel(0.8), colour = "grey30"),
      axis.text.x       = element_text(margin = margin(t = 2)),
      axis.text.y       = element_text(margin = margin(r = 2)),
      axis.ticks        = element_line(colour = "grey30", linewidth = 0.3),
      axis.ticks.length = unit(2, "pt"),
      panel.border      = element_rect(colour = "grey40", fill = NA, linewidth = 0.3)
    )
    if (grid) {
      t <- t + theme(panel.grid = element_line(colour = "grey85", linewidth = 0.2))
    }
  }
  t
}