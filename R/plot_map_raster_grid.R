# plot_raster_grid(): several rasters, one shared legend -------------------------
# r_list        list of SpatRasters (names become panel titles)
# legend_title  required: the same title for all panels so the legends merge
# fill_levels   categorical rasters: all classes in legend order (found automatically if NULL)
# ...           passed to plot_map_raster() (palette, binned, fill_limits, fill_breaks,
#               fill_labels, overlay, maxcell, ...). Overlays and points are shared by all panels.

plot_raster_grid <- function(r_list,
                             legend_title = NULL,
                             ...,
                             fill_levels = NULL,
                             titles = names(r_list),
                             ncol = 3,
                             axes = FALSE,
                             legend_position = "bottom",
                             legend_key_width = 2,      # cm; continuous/binned legends only
                             legend_nrow = 1,           # rows for categorical legends
                             legend_text_size = NULL,
                             legend_title_size = NULL,
                             figure_frame = TRUE,
                             frame_colour = "grey40",
                             frame_width = 0.4,
                             base_size = 8) {
  
  if (is.null(legend_title)) {
    stop("Give `legend_title`, so all panels share the same legend.", call. = FALSE)
  }
  if (is.null(titles)) titles <- rep(list(NULL), length(r_list))
  
  categorical <- terra::is.factor(r_list[[1]])
  
  # one class list for every panel, so the legends are identical and can merge
  if (categorical && is.null(fill_levels)) {
    pal <- list(...)[["palette"]]
    if (!is.null(names(pal))) {
      fill_levels <- names(pal)
    } else {
      fill_levels <- unique(unlist(lapply(r_list, function(r) {
        as.character(terra::cats(r)[[1]][[2]])
      })))
    }
  }
  
  plots <- vector("list", length(r_list))
  
  for (i in seq_along(r_list)) {
    args <- list(
      r_list[[i]],
      legend_title = legend_title,
      title        = titles[[i]],
      axes         = axes,
      scale_bar    = (i == 1),
      north_arrow  = FALSE,
      base_size    = base_size,
      ...
    )
    if (categorical) args$fill_levels <- fill_levels
    plots[[i]] <- do.call(plot_map_raster, args)
  }
  
  out <- patchwork::wrap_plots(plots, ncol = ncol) +
    patchwork::plot_layout(guides = "collect")
  
  if (figure_frame) {
    out <- out + patchwork::plot_annotation(
      theme = theme(
        plot.background = element_rect(colour = frame_colour, fill = NA,
                                       linewidth = frame_width),
        plot.margin = margin(5, 5, 5, 5)
      )
    )
  }
  
  out <- out & theme(legend.position = legend_position,
                     legend.title.position = "top")
  
  if (categorical) {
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