# plot_map_grid(): several maps, one shared legend --------------------------------
# data_list        list of sf/SpatVector objects (names become panel titles)
# fills            column name (string) to map in each object: one per map,
#                  or a single name if it is the same in all of them
# legend_title     required: the same title for all panels, so the legends merge
# ...              passed to plot_map() (palette, fill_limits, fill_breaks, binned, ...)
# ncol             number of columns in the grid
# axes             axis ticks/labels in each panel (off by default to save space)

plot_map_grid <- function(data_list,
                          fills,
                          legend_title = NULL,
                          ...,
                          fill_levels = NULL,        # all classes in legend order; found automatically if NULL
                          titles = names(data_list),
                          ncol = 5,
                          axes = FALSE,
                          legend_position = "bottom",
                          legend_key_width = 2,      # cm; continuous/binned legends only
                          legend_nrow = 1,           # rows for categorical legends
                          legend_text_size = NULL,
                          legend_title_size = NULL,
                          figure_frame = TRUE,
                          frame_colour = "grey40",
                          frame_width = 0.4,
                          extra = NULL,   # layers for every panel, or a list with one list of layers per map
                          base_size = 8) {
  
  if (is.null(legend_title)) {
    stop("Give `legend_title`, so all panels share the same legend.", call. = FALSE)
  }
  if (length(fills) == 1) fills <- rep(fills, length(data_list))
  if (length(fills) != length(data_list)) {
    stop("`fills` must have one column name per map.", call. = FALSE)
  }
  if (is.null(titles)) titles <- rep(list(NULL), length(data_list))
  
  # categorical or continuous? (judged from the first map)
  first_vals <- as.data.frame(data_list[[1]])[[fills[[1]]]]
  discrete <- is.factor(first_vals) || is.character(first_vals) || is.logical(first_vals)
  
  # one class list for every panel, so the legends are identical and can merge
  if (discrete && is.null(fill_levels)) {
    dots <- list(...)
    pal <- dots[["palette"]]
    if (!is.null(names(pal))) {
      fill_levels <- names(pal)
    } else {
      all_vals <- unlist(lapply(seq_along(data_list), function(i) {
        v <- as.data.frame(data_list[[i]])[[fills[[i]]]]
        if (is.factor(v)) levels(v) else unique(as.character(v))
      }))
      fill_levels <- unique(all_vals[!is.na(all_vals)])
    }
  }
  
  plots <- vector("list", length(data_list))
  
  # one set of extras per panel, or the same set for all panels
  per_panel <- !is.null(extra) &&
    length(extra) == length(data_list) &&
    all(vapply(extra, function(e) is.null(e) || (is.list(e) && !inherits(e, "ggproto")),
               logical(1)))
  
  for (i in seq_along(data_list)) {
    args <- list(
      data_list[[i]],
      fill         = rlang::sym(fills[[i]]),
      legend_title = legend_title,
      title        = titles[[i]],
      axes         = axes,
      scale_bar    = (i == 1),
      north_arrow  = FALSE,
      base_size    = base_size,
      ...
    )
    if (discrete) args$fill_levels <- fill_levels
    if (discrete) args$keep_empty_classes <- TRUE
    
    ex <- if (is.null(extra)) NULL else if (per_panel) extra[[i]] else extra
    if (!is.null(ex)) args$extra <- ex
    
    plots[[i]] <- do.call(plot_map, args)
  }
  
  out <- patchwork::wrap_plots(plots, ncol = ncol) +
    patchwork::plot_layout(guides = "collect")
  
  if (figure_frame) {
    out <- out + patchwork::plot_annotation(
      theme = theme(
        plot.background = element_rect(colour = frame_colour, fill = NA,
                                       linewidth = frame_width),
        plot.margin = margin(15, 15, 15, 15)
      )
    )
  }
  
  out <- out & theme(legend.position = legend_position,
                     legend.title.position = "top")
  
  if (discrete) {
    out <- out & guides(fill = guide_legend(nrow = legend_nrow))
  } else {
    out <- out & theme(legend.key.width = unit(legend_key_width, "cm"))
  }
  if (!is.null(legend_text_size)) {
    out <- out & theme(legend.text = element_text(size = legend_text_size))
  }
  if (!is.null(legend_title_size)) {
    out <- out & theme(legend.title = element_text(size = legend_title_size))
  }
  
  out
}

# plot_map_panels(): combine finished plots, each keeping its own legend ---------
# plots          list of ggplot objects made with plot_map()
# tag_levels     panel letters: "a" -> a, b, c; "A" -> A, B, C; NULL = none
# titles         optional vector of panel titles

plot_map_panels <- function(plots,
                            ncol = 2,
                            tag_levels = "a",
                            titles = NULL,
                            tag_size = 9,
                            figure_frame = TRUE,
                            frame_colour = "grey40",
                            frame_width = 0.4) {
  
  if (!is.null(titles)) {
    plots <- Map(function(p, t) p + labs(title = t), plots, titles)
  }
  
  frame_theme <- if (figure_frame) {
    theme(plot.background = element_rect(colour = frame_colour, fill = NA,
                                         linewidth = frame_width),
          plot.margin = margin(5, 5, 5, 5))
  } else {
    theme()
  }
  
  out <- patchwork::wrap_plots(plots, ncol = ncol) +
    patchwork::plot_annotation(tag_levels = tag_levels,
                               tag_prefix = "(", tag_suffix = ")",
                               theme = frame_theme)
  
  out & theme(plot.tag = element_text(face = "plain", size = tag_size))
}