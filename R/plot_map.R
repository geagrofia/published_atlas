# plot_map(): one-call wrapper for the standard map layout ----------------------
#
# data             sf object or terra SpatVector (must have a CRS)
# fill             unquoted column to map to fill; omit for a plain base map
# palette          viridis option ("viridis", "magma", ...), a ColorBrewer name
#                  ("YlOrRd", "RdBu", "Set2", ...) or a vector of colours
# direction        1 or -1, reverses the palette
# binned           TRUE = classed legend with steps (continuous data only)
# n_breaks         number of classes when binned = TRUE and no fill_breaks
# fill_limits      c(min, max) for continuous scales, for consistent legends
# fill_breaks      legend break values, e.g. seq(0, 100, 20); default = automatic
# oob              what to do with values outside fill_limits (default: squish
#                  them into the end colours; use scales::censor for grey/NA)
# boundaries       optional sf/SpatVector drawn on top without fill
# context          background layer (e.g. neighbouring countries), set globally
#                  with options(map.context = ...) in setup.R; NULL = none
# crs              display CRS (EPSG code or crs object); NULL = data CRS
# xlim, ylim       map extent in the units of the display CRS; default is the
#                  bounding box of `data` plus `pad`
# axes, grid       axis ticks/labels, faint graticule
# axis_datum       CRS used for tick labels (4326 = degrees)
# plot_background  determines whether the whole plot has a background and frame

.geom_vec <- function(data, ...) {
  if (inherits(data, "SpatVector")) {
    tidyterra::geom_spatvector(data = data, ...)
  } else {
    ggplot2::geom_sf(data = data, ...)
  }
}

plot_map <- function(data,
                     fill = NULL,
                     palette = "viridis",
                     direction = 1,
                     binned = FALSE,
                     n_breaks = 5,
                     fill_limits = NULL,
                     fill_breaks = ggplot2::waiver(),
                     fill_levels = NULL,   # all classes in legend order, e.g. c("Low", "Medium", "High")
                     fill_labels = ggplot2::waiver(),   # e.g. scales::comma
                     oob = scales::squish,
                     keep_empty_classes = FALSE,   # TRUE = legend keys for classes absent from the data
                     legend_title = NULL,
                     hatch = NULL,              # sf/SpatVector polygons to hatch; default = `data`
                     hatch_by = NULL,           # unquoted column holding the hatch codes
                     hatch_levels = NULL,       # codes to hatch, in legend order
                     hatch_angles = c(45, 135, 90, 0),   # degrees; named by code or recycled
                     hatch_spacing = 0.02,      # fraction of map width; named by code or recycled
                     hatch_colour = "black",
                     hatch_width = 0.25,
                     hatch_legend = TRUE,
                     hatch_legend_title = NULL,
                     hatch_linetype = 1,        # 1, 2, "dashed", "dotted", ...; named by code or single
                     boundaries = NULL,
                     boundary_colour = "grey15",
                     boundary_width = 0.3,
                     outline_colour = "grey30",
                     outline_width = 0.1,
                     crs = NULL,
                     xlim = NULL,
                     ylim = NULL,
                     scale_bar = TRUE,
                     north_arrow = TRUE,
                     random_colours = FALSE,   # TRUE = shuffle the palette colours across classes
                     seed = 1,                 # change to get a different arrangement
                     show_legend = TRUE,       # FALSE = no fill legend
                     legend_position = "right",
                     legend_width = NULL,       # cm: length of a horizontal colour bar / key width
                     legend_text_size = NULL,   # pt: size of the break labels
                     legend_title_size  = NULL,   # pt: size of the legend title
                     frame = TRUE,
                     plot_background = TRUE,
                     title = NULL,
                     subtitle = NULL,
                     caption = NULL,
                     context = getOption("map.context"),
                     context_fill = "grey92",
                     context_colour = "white",
                     context_width = 0.2,
                     sea = "lightblue",
                     pad = 0.025,
                     axes = TRUE,        # axis ticks and labels
                     grid = FALSE,       # faint graticule lines across the map
                     axis_datum = 4326,  # CRS used for tick labels (4326 = degrees)
                     points = NULL,              # sf/SpatVector of points (must have a CRS)
                     point_by = NULL,            # unquoted column mapped to point colour
                     point_colour = "black",     # constant colour when point_by is not used
                     point_palette = "Dark2",    # brewer/viridis name or vector of colours
                     point_size = 1.5,
                     point_shape = 16,
                     point_alpha = 1,
                     point_halo = TRUE,          # thin white ring so points show on dark fills
                     point_legend_title = NULL,
                     extra = NULL,   # list of extra layers/scales, added before the coordinate system
                     base_size = 9) {
  
  fill_quo <- rlang::enquo(fill)
  point_quo <- rlang::enquo(point_by)
  has_fill <- !rlang::quo_is_null(fill_quo)
  hatch_quo <- rlang::enquo(hatch_by)
  
  
  # --- check the data has a CRS --------------------------------------------
  has_crs <- if (inherits(data, "SpatVector")) {
    terra::crs(data) != ""
  } else {
    !is.na(sf::st_crs(data))
  }
  if (!has_crs) {
    stop("`data` has no CRS. Assign one first, e.g. terra::crs(x) <- \"EPSG:4326\"",
         call. = FALSE)
  }
  
  # --- default extent: the study area, not the context layers ----------------
  ext_sf <- sf::st_as_sf(data)
  if (is.null(crs)) {
    crs <- sf::st_crs(ext_sf)
  } else {
    ext_sf <- sf::st_transform(ext_sf, crs)
  }
  if (is.null(xlim) && is.null(ylim)) {
    bb <- sf::st_bbox(ext_sf)
    dx <- unname(bb["xmax"] - bb["xmin"])
    dy <- unname(bb["ymax"] - bb["ymin"])
    xlim <- unname(c(bb["xmin"] - pad * dx, bb["xmax"] + pad * dx))
    ylim <- unname(c(bb["ymin"] - pad * dy, bb["ymax"] + pad * dy))
  }
  
  p <- ggplot()
  
  # --- context layer (drawn first, so it sits underneath) ----------------------
  if (!is.null(context)) {
    p <- p + .geom_vec(context, fill = context_fill,
                       colour = context_colour, linewidth = context_width)
  }
  
  # --- polygon layer + fill scale -------------------------------------------
  if (has_fill) {
    vals <- rlang::eval_tidy(fill_quo, data = as.data.frame(data))
    discrete <- is.factor(vals) || is.character(vals) || is.logical(vals)
    if (is.null(legend_title)) legend_title <- rlang::as_label(fill_quo)
    
    # all classes, in legend order (so unused classes keep their key and colour)
    lv <- NULL
    if (discrete) {
      lv <- fill_levels
      if (is.null(lv) && is.factor(vals)) lv <- levels(vals)
      if (is.null(lv) && !is.null(names(palette))) lv <- names(palette)
    }
    
    p <- p + .geom_vec(data,
                       mapping     = aes(fill = !!fill_quo),
                       colour      = outline_colour,
                       linewidth   = outline_width,
                       show.legend = if (!show_legend) FALSE
                       else if (keep_empty_classes) TRUE else NA
                       )
    
    is_brewer <- length(palette) == 1 &&
      palette %in% rownames(RColorBrewer::brewer.pal.info)
    
    
    if (discrete && random_colours) {
      if (is.null(lv)) {
        lv <- if (is.factor(vals)) levels(vals) else sort(unique(as.character(vals)))
      }
      n <- length(lv)
      base <- if (is_brewer) {
        RColorBrewer::brewer.pal(RColorBrewer::brewer.pal.info[palette, "maxcolors"], palette)
      } else if (length(palette) > 1) {
        palette
      } else {
        stop("`random_colours` needs a ColorBrewer name or a vector of colours.", call. = FALSE)
      }
      cols <- withr::with_seed(seed, sample(rep_len(base, max(n, length(base))), n))
      palette <- stats::setNames(cols, lv)    # named palette: the manual scale below uses it
    }
    
    
    
    fill_scale <- if (discrete) {
      if (length(palette) > 1) {
        pal <- palette
        if (is.null(names(pal)) && !is.null(lv)) {
          if (length(pal) < length(lv)) {
            stop("`palette` has ", length(pal), " colours but there are ",
                 length(lv), " classes.", call. = FALSE)
          }
          pal <- stats::setNames(pal[seq_along(lv)], lv)
        }
        scale_fill_manual(values = pal, limits = lv, name = legend_title,
                          na.value = "grey85", drop = FALSE)
      } else if (is_brewer) {
        scale_fill_brewer(palette = palette, direction = direction, limits = lv,
                          name = legend_title, na.value = "grey85", drop = FALSE)
      } else {
        scale_fill_viridis_d(option = palette, direction = direction, limits = lv,
                             name = legend_title, na.value = "grey85", drop = FALSE)
      }
    } else {
      if (length(palette) > 1) {
        scale_fill_gradientn(colours = palette, limits = fill_limits,
                             breaks = fill_breaks, labels = fill_labels, oob = oob,
                             name = legend_title, na.value = "grey85")
      } else if (is_brewer && binned) {
        scale_fill_fermenter(palette = palette, direction = direction,
                             n.breaks = n_breaks, limits = fill_limits,
                             breaks = fill_breaks, labels = fill_labels, oob = oob,
                             name = legend_title, na.value = "grey85")
      } else if (is_brewer) {
        scale_fill_distiller(palette = palette, direction = direction,
                             limits = fill_limits, breaks = fill_breaks, labels = fill_labels, oob = oob,
                             name = legend_title, na.value = "grey85")
      } else if (binned) {
        scale_fill_viridis_b(option = palette, direction = direction,
                             n.breaks = n_breaks, limits = fill_limits,
                             breaks = fill_breaks, labels = fill_labels, oob = oob,
                             name = legend_title, na.value = "grey85")
      } else {
        scale_fill_viridis_c(option = palette, direction = direction,
                             limits = fill_limits, breaks = fill_breaks, oob = oob,
                             name = legend_title, na.value = "grey85")
      }
    }
    
    p <- p + fill_scale
    if (!show_legend) p <- p + guides(fill = "none")
    
  } else {
    p <- p + .geom_vec(data, fill = "grey90",
                       colour = outline_colour, linewidth = outline_width)
  }  
  
  # --- hatching overlay ------------------------------------------------------------
  if (!rlang::quo_is_null(hatch_quo)) {
    hsrc   <- if (is.null(hatch)) data else hatch
    hcodes <- rlang::eval_tidy(hatch_quo, data = as.data.frame(hsrc))
    h <- make_hatch(
      hsrc, hcodes, crs = crs, xlim = xlim, ylim = ylim,
      levels = hatch_levels, angles = hatch_angles, spacing = hatch_spacing,
      colour = hatch_colour, width = hatch_width, linetype = hatch_linetype,
      title = if (is.null(hatch_legend_title)) rlang::as_label(hatch_quo) else hatch_legend_title,
      legend = hatch_legend
    )
    if (!is.null(h)) p <- p + h$layers + h$scale
  }
  
  
  # --- optional boundary overlay --------------------------------------------
  if (!is.null(boundaries)) {
    p <- p + .geom_vec(boundaries, fill = NA,
                       colour = boundary_colour, linewidth = boundary_width)
  }
  
  # --- points on top of the choropleth ------------------------------------------
  if (!is.null(points)) {
    pts_has_crs <- if (inherits(points, "SpatVector")) {
      terra::crs(points) != ""
    } else {
      !is.na(sf::st_crs(points))
    }
    if (!pts_has_crs) {
      stop("`points` has no CRS. Assign one first, e.g. terra::crs(x) <- \"EPSG:4326\"",
           call. = FALSE)
    }
    
    if (point_halo) {
      p <- p + .geom_vec(points, colour = "white", shape = 16,
                         size = point_size + 0.8, show.legend = FALSE)
    }
    
    if (!rlang::quo_is_null(point_quo)) {
      pvals <- rlang::eval_tidy(point_quo, data = as.data.frame(points))
      pt_discrete <- is.factor(pvals) || is.character(pvals) || is.logical(pvals)
      if (is.null(point_legend_title)) point_legend_title <- rlang::as_label(point_quo)
      pt_brewer <- length(point_palette) == 1 &&
        point_palette %in% rownames(RColorBrewer::brewer.pal.info)
      
      p <- p + .geom_vec(points, mapping = aes(colour = !!point_quo),
                         size = point_size, shape = point_shape,
                         alpha = point_alpha, show.legend = TRUE)
      
      pt_scale <- if (pt_discrete) {
        if (length(point_palette) > 1) {
          scale_colour_manual(values = point_palette, name = point_legend_title,
                              drop = FALSE)
        } else if (pt_brewer) {
          scale_colour_brewer(palette = point_palette, name = point_legend_title,
                              drop = FALSE)
        } else {
          scale_colour_viridis_d(option = point_palette, name = point_legend_title,
                                 drop = FALSE)
        }
      } else {
        if (length(point_palette) > 1) {
          scale_colour_gradientn(colours = point_palette, name = point_legend_title)
        } else if (pt_brewer) {
          scale_colour_distiller(palette = point_palette, name = point_legend_title)
        } else {
          scale_colour_viridis_c(option = point_palette, name = point_legend_title)
        }
      }
      p <- p + pt_scale
    } else {
      p <- p + .geom_vec(points, colour = point_colour, shape = point_shape,
                         size = point_size, alpha = point_alpha, show.legend = FALSE)
    }
  }
  
  # --- extra layers and scales supplied by the caller ----------------------------
  if (!is.null(extra)) p <- p + extra
  
  
  # --- coordinate system ------------------------------------------------------
  p <- p + coord_sf(crs = crs, xlim = xlim, ylim = ylim, expand = FALSE,
                    datum = if (axes) sf::st_crs(axis_datum) else NA)
  
  # --- scale bar and north arrow ----------------------------------------------
  if (scale_bar) {
    p <- p + ggspatial::annotation_scale(
      location = "br", width_hint = 0.25, style = "bar",
      height = unit(0.15, "cm"), text_cex = 0.7, line_width = 0.4,
      bar_cols = c("grey90", "grey25"),
      line_col = "grey25", text_col = "grey25"
    )
  }
  if (north_arrow) {
    p <- p + ggspatial::annotation_north_arrow(
      location = "tl", which_north = "true",
      height = unit(0.9, "cm"), width = unit(0.9, "cm"),
      style = ggspatial::north_arrow_orienteering(
        text_size = 6, line_width = 0.5,
        line_col = "grey25", text_col = "grey25",
        fill = c("grey90", "grey25")
      )
    )
  }
  
  # --- labels and theme -------------------------------------------------------
  p <- p +
    labs(title = title, subtitle = subtitle, caption = caption) +
    map_theme(base_size = base_size, axes = axes, grid = grid) +
    theme(legend.position = legend_position,
          axis.title = element_blank())
  
  if (!is.null(legend_width)) {
    p <- p + theme(legend.key.width = unit(legend_width, "cm"))
  }
  if (!is.null(legend_text_size)) {
    p <- p + theme(legend.text = element_text(size = legend_text_size))
  }
  if (!is.null(legend_title_size )) {
    p <- p + theme(legend.title = element_text(size = legend_title_size ))
  }
  

  
  if (frame) {
    p <- p + theme(panel.border = element_rect(colour = "grey50", fill = NA,
                                               linewidth = 0.3))
  }

  if (plot_background) {
    p <- p + theme(plot.background = element_rect(colour = "grey25", fill = NA, 
                                                  linewidth = 0.5))
  }    
  if (!is.null(sea)) {
    p <- p + theme(panel.background = element_rect(fill = sea, colour = NA))
  }
  
  
  p
}
