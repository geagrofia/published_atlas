# plot_stacked_trends(): stacked areas over time, one panel per variable ------------
# df            long data: one row per group x variable x year
# labels        named vector of panel labels, e.g. c(area = "Area (ha)", production = "Production (t)")
#               (the order also sets the panel order)
# order_var     variable that decides the stacking order (default: first in `labels`)
# order_on      "total" (sum over all years), "last" (latest year), or a year, e.g. 2015.
#               The group with the highest value is placed at the bottom.
# palette       ColorBrewer name, viridis option, or a vector of colours
# proportional  TRUE = shares of the total (0-100 %) instead of absolute values
# na_as_zero    missing group x year combinations are treated as 0 so the stack stays complete

plot_stacked_trends <- function(df,
                                group = "group", variable = "variable",
                                year = "year", value = "value",
                                labels = NULL,
                                order_var = NULL,
                                order_on = "total",
                                palette = "Set3",
                                direction = 1,
                                proportional = FALSE,
                                na_as_zero = TRUE,
                                ncol = 1,
                                free_y = TRUE,
                                label_fun = scales::comma,
                                legend_title = "group",
                                legend_position = "right",
                                smooth = FALSE,    # TRUE = smooth curves between the yearly values
                                smooth_n = 10,     # interpolated points per year
                                base_size = 9) {
  
  fam <- if (exists("map_font")) map_font else ""
  
  d <- data.frame(group = as.character(df[[group]]),
                  variable = as.character(df[[variable]]),
                  year = as.numeric(df[[year]]),
                  value = df[[value]])
  
  var_levels <- if (!is.null(labels)) names(labels) else unique(d$variable)
  var_labels <- if (!is.null(labels)) unname(labels) else var_levels
  if (is.null(order_var)) order_var <- var_levels[1]
  
  d <- d[d$variable %in% var_levels, ]
  
  if (na_as_zero) {
    d <- tidyr::complete(d, group, variable, year)
    d$value[is.na(d$value)] <- 0
  }
  
  # --- stacking order: highest value at the bottom ---------------------------------
  all_groups <- unique(d$group)
  ref <- d[d$variable == order_var, ]
  if (nrow(ref) == 0) stop("`order_var` not found in the variable column.", call. = FALSE)
  
  sel <- if (identical(order_on, "total")) {
    rep(TRUE, nrow(ref))
  } else if (identical(order_on, "last")) {
    ref$year == max(ref$year)
  } else {
    ref$year == order_on
  }
  metric <- tapply(ref$value[sel], ref$group[sel], sum, na.rm = TRUE)
  m <- stats::setNames(as.numeric(metric[all_groups]), all_groups)
  m[is.na(m)] <- 0
  
  # first factor level is stacked on top, so ascending order puts the largest at the bottom
  group_levels <- all_groups[order(m)]
  d$group <- factor(d$group, levels = group_levels)
  d$variable <- factor(d$variable, levels = var_levels, labels = var_labels)
  
  # --- colours -----------------------------------------------------------------------
  n <- length(group_levels)
  pal_cols <- if (length(palette) > 1) {
    rep_len(palette, n)
  } else if (palette %in% rownames(RColorBrewer::brewer.pal.info)) {
    maxc <- RColorBrewer::brewer.pal.info[palette, "maxcolors"]
    base <- RColorBrewer::brewer.pal(max(3, min(n, maxc)), palette)
    cols <- if (n > maxc) grDevices::colorRampPalette(base)(n) else base[seq_len(n)]
    if (direction == -1) rev(cols) else cols
  } else {
    viridisLite::viridis(n, option = palette, direction = direction)
  }
  names(pal_cols) <- group_levels
  
  
  # --- optional smoothing (interpolate each series, then stack) -----------------
  if (smooth) {
    yrs  <- sort(unique(d$year))
    grid <- seq(min(yrs), max(yrs), length.out = (length(yrs) - 1) * smooth_n + 1)
    
    d <- d |>
      dplyr::group_by(group, variable) |>
      dplyr::group_modify(function(g, key) {
        g <- g[order(g$year), ]
        v <- if (nrow(g) >= 3) {
          stats::splinefun(g$year, g$value, method = "monoH.FC")(grid)
        } else {
          stats::approx(g$year, g$value, xout = grid, rule = 2)$y
        }
        data.frame(year = grid, value = pmax(v, 0))
      }) |>
      dplyr::ungroup()
  }
  
  
  # --- plot ----------------------------------------------------------------------------
  ggplot(d, aes(x = year, y = value, fill = group)) +
    geom_area(position = if (proportional) "fill" else "stack",
              colour = "white", linewidth = 0.2) +
    facet_wrap(vars(variable), ncol = ncol,
               scales = if (free_y) "free_y" else "fixed") +
    scale_fill_manual(values = pal_cols, name = legend_title) +
    scale_x_continuous(breaks = scales::breaks_pretty(), expand = c(0, 0)) +
    scale_y_continuous(
      labels = if (proportional) scales::label_percent() else label_fun,
      expand = expansion(mult = c(0, 0.02))
    ) +
    labs(x = NULL, y = NULL) +
    theme_bw(base_size = base_size, base_family = fam) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = "grey90", linewidth = 0.2),
      strip.background = element_rect(fill = "grey93", colour = "grey60", linewidth = 0.3),
      strip.text       = element_text(face = "bold", size = rel(0.9)),
      legend.position  = legend_position
    )
}
