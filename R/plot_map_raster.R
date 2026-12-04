# plot_map_raster(): categorical SpatRaster with a polygon overlay --------------
# r              categorical SpatRaster (one layer, must have labelled levels)
# overlay        optional sf/SpatVector (polygons) drawn on top of the raster
# palette        ColorBrewer name, viridis option, or vector of colours
#                (named vector = colour matched to class name)
# fill_levels    all classes in legend order (default: the raster's own levels,
#                so classes absent from the map keep their legend entry)
# overlay_fill   NA = fully transparent; or a colour, used with overlay_alpha
# maxcell        max number of cells drawn (raster is downsampled above this)

plot_map_raster <- function(r,
                            overlay = NULL,
                            palette = "Set2",
                            direction = 1,
                            fill_levels = NULL,
                            legend_title = NULL,
                            overlay_fill = NA,
                            overlay_alpha = 1,
                            overlay_colour = "grey15",
                            overlay_width = 0.3,
                            context = getOption("map.context"),
                            context_fill = "grey92",
                            context_colour = "white",
                            context_width = 0.2,
                            maxcell = 5e5,
                            crs = NULL,
                            xlim = NULL,
                            ylim = NULL,
                            pad = 0.02,
                            axes = TRUE,
                            grid = FALSE,
                            axis_datum = 4326,
                            scale_bar = TRUE,
                            north_arrow = TRUE,
                            legend_position = "right",
                            legend_width = NULL,        # cm: key width (length of a bottom colour bar)
                            legend_height = NULL,       # cm: key height (length of a right-hand colour bar)
                            legend_text_size = NULL,    # pt: size of the break/class labels
                            legend_title_size = NULL,   # pt: size of the legend title
                            points = NULL,              # sf/SpatVector of points (must have a CRS)
                            point_by = NULL,            # unquoted column mapped to point colour
                            point_colour = "black",     # constant colour when point_by is not used
                            point_palette = "Dark2",    # brewer/viridis name or vector of colours
                            point_size = 1.5,
                            point_shape = 16,
                            point_alpha = 1,
                            point_halo = TRUE,          # thin white ring so points show on dark classes
                            point_legend_title = NULL,
                            point_label = NULL,         # unquoted column to use as label text
                            label_size = 2.5,           # text size in mm (2.5 is about 7 pt)
                            label_colour = "black",
                            label_halo = TRUE,          # white outline so text reads on dark classes
                            label_repel = TRUE,         # move labels apart (needs ggrepel)
                            label_family = NULL,        # font family; NULL = default
                            figure_frame = FALSE,       # frame around the whole plot, legend included
                            frame_colour = "grey40",
                            frame_width = 0.4,
                            title = NULL,
                            subtitle = NULL,
                            caption = NULL,
                            binned = FALSE,            # continuous rasters: classed legend with steps
                            n_breaks = 5,
                            fill_limits = NULL,        # c(min, max) for consistent legends
                            fill_breaks = ggplot2::waiver(),
                            fill_labels = ggplot2::waiver(),   # e.g. scales::comma
                            oob = scales::squish,
                            base_size = 9) {
  
  point_quo <- rlang::enquo(point_by)
  label_quo <- rlang::enquo(point_label)
  
  
  if (terra::nlyr(r) > 1) r <- r[[1]]
  if (terra::crs(r) == "") {
    stop("`r` has no CRS. Assign one first, e.g. terra::crs(r) <- \"EPSG:4326\"",
         call. = FALSE)
  }
  categorical <- terra::is.factor(r)
  
  lyr <- names(r)
  lv <- NULL
  if (categorical) {
    lv <- fill_levels
    if (is.null(lv)) {
      ct <- terra::cats(r)[[1]]
      lv <- as.character(ct[[2]])
    }
  }
  if (is.null(legend_title)) legend_title <- lyr
  
  lyr <- names(r)

  # if (is.null(lv)) {
  #   ct <- terra::cats(r)[[1]]       # category table: id column, then labels
  #   lv <- as.character(ct[[2]])
  # }
  lv <- as.character(lv)
  if (is.null(legend_title)) legend_title <- lyr
  
  # --- default extent: the raster, plus padding --------------------------------
  ev <- unname(as.vector(terra::ext(r)))   # xmin, xmax, ymin, ymax
  ext_sf <- sf::st_as_sfc(sf::st_bbox(
    c(xmin = ev[1], xmax = ev[2], ymin = ev[3], ymax = ev[4]),
    crs = sf::st_crs(terra::crs(r))
  ))
  if (is.null(crs)) {
    crs <- sf::st_crs(terra::crs(r))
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
  
  # --- context layer underneath ------------------------------------------------
  if (!is.null(context)) {
    p <- p + .geom_vec(context, fill = context_fill,
                       colour = context_colour, linewidth = context_width)
  }
  
  # --- categorical raster --------------------------------------------------------
  p <- p + tidyterra::geom_spatraster(
    data = r, mapping = aes(fill = !!rlang::sym(lyr)),
    maxcell = maxcell, show.legend = TRUE
  )
  
  is_brewer <- length(palette) == 1 &&
    palette %in% rownames(RColorBrewer::brewer.pal.info)
  
  fill_scale <- if (categorical) {
    if (length(palette) > 1) {
      pal <- palette
      if (is.null(names(pal))) {
        if (length(pal) < length(lv)) {
          stop("`palette` has ", length(pal), " colours but there are ",
               length(lv), " classes.", call. = FALSE)
        }
        pal <- stats::setNames(pal[seq_along(lv)], lv)
      }
      scale_fill_manual(values = pal, limits = lv, name = legend_title,
                        na.value = "transparent", drop = FALSE)
    } else if (is_brewer) {
      scale_fill_brewer(palette = palette, direction = direction, limits = lv,
                        name = legend_title, na.value = "transparent", drop = FALSE)
    } else {
      scale_fill_viridis_d(option = palette, direction = direction, limits = lv,
                           name = legend_title, na.value = "transparent", drop = FALSE)
    }
  } else {
    if (length(palette) > 1) {
      scale_fill_gradientn(colours = palette, limits = fill_limits,
                           breaks = fill_breaks, labels = fill_labels, oob = oob,
                           name = legend_title, na.value = "transparent")
    } else if (is_brewer && binned) {
      scale_fill_fermenter(palette = palette, direction = direction,
                           n.breaks = n_breaks, limits = fill_limits,
                           breaks = fill_breaks, labels = fill_labels, oob = oob,
                           name = legend_title, na.value = "transparent")
    } else if (is_brewer) {
      scale_fill_distiller(palette = palette, direction = direction,
                           limits = fill_limits, breaks = fill_breaks,
                           labels = fill_labels, oob = oob,
                           name = legend_title, na.value = "transparent")
    } else if (binned) {
      scale_fill_viridis_b(option = palette, direction = direction,
                           n.breaks = n_breaks, limits = fill_limits,
                           breaks = fill_breaks, labels = fill_labels, oob = oob,
                           name = legend_title, na.value = "transparent")
    } else {
      scale_fill_viridis_c(option = palette, direction = direction,
                           limits = fill_limits, breaks = fill_breaks,
                           labels = fill_labels, oob = oob,
                           name = legend_title, na.value = "transparent")
    }
  }
  p <- p + fill_scale
  
  # --- polygon overlay with transparent fill ------------------------------------
  if (!is.null(overlay)) {
    p <- p + .geom_vec(overlay, fill = overlay_fill, alpha = overlay_alpha,
                       colour = overlay_colour, linewidth = overlay_width)
  }
  
  # --- points on top of the raster ----------------------------------------------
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
  
  # --- point labels ------------------------------------------------------------------
  if (!is.null(points) && !rlang::quo_is_null(label_quo)) {
    pts_sf <- sf::st_transform(sf::st_as_sf(points), crs)
    xy  <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(pts_sf)))
    lab <- rlang::eval_tidy(label_quo, data = as.data.frame(points))
    
    lab_df <- data.frame(x = xy[, 1], y = xy[, 2], .lab = as.character(lab))
    lab_df <- lab_df[!is.na(lab_df$.lab), ]       # NA = no label for that point
    fam <- if (is.null(label_family)) "" else label_family
    
    if (label_repel && requireNamespace("ggrepel", quietly = TRUE)) {
      p <- p + ggrepel::geom_text_repel(
        data = lab_df, mapping = aes(x = x, y = y, label = .lab),
        size = label_size, colour = label_colour, family = fam,
        bg.colour = if (label_halo) "white" else NA, bg.r = 0.15,
        # bg.colour = "red", bg.r = 0.4,
        min.segment.length = 0.2, segment.size = 0.2, segment.colour = "grey40",
        box.padding = 0.3, point.padding = 0.2, max.overlaps = Inf, seed = 1,
        inherit.aes = FALSE, show.legend = FALSE
      )
      # p <- p + ggrepel::geom_label_repel(
      #   data = lab_df, mapping = aes(x = x, y = y, label = .lab),
      #   size = label_size, colour = label_colour, family = fam,
      #   fill = scales::alpha("white", 0.75), label.size = 0,
      #   min.segment.length = 0.2, segment.size = 0.2, segment.colour = "grey40",
      #   box.padding = 0.3, point.padding = 0.2, max.overlaps = Inf, seed = 1,
      #   inherit.aes = FALSE, show.legend = FALSE
      # )

    } else {
      p <- p + geom_text(
        data = lab_df, mapping = aes(x = x, y = y, label = .lab),
        size = label_size, colour = label_colour, family = fam,
        vjust = -0.8, inherit.aes = FALSE, show.legend = FALSE
      )
    }
  }
  
  # --- coordinates, scale bar, north arrow ---------------------------------------
  p <- p + coord_sf(crs = crs, xlim = xlim, ylim = ylim, expand = FALSE,
                    datum = if (axes) sf::st_crs(axis_datum) else NA)
  
  if (scale_bar) {
    p <- p + ggspatial::annotation_scale(
      location = "br", width_hint = 0.25, style = "bar",
      height = unit(0.15, "cm"), text_cex = 0.7, line_width = 0.4,
      bar_cols = c("grey90", "grey25"), line_col = "grey25", text_col = "grey25"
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

  
  p <- p +
    labs(title = title, subtitle = subtitle, caption = caption) +
    map_theme(base_size = base_size, axes = axes, grid = grid) +
    theme(legend.position = legend_position)
  
  if (!is.null(legend_width)) {
    p <- p + theme(legend.key.width = unit(legend_width, "cm"))
  }
  if (!is.null(legend_height)) {
    p <- p + theme(legend.key.height = unit(legend_height, "cm"))
  }
  if (!is.null(legend_text_size)) {
    p <- p + theme(legend.text = element_text(size = legend_text_size))
  }
  if (!is.null(legend_title_size)) {
    p <- p + theme(legend.title = element_text(size = legend_title_size))
  }
  
  if (figure_frame) {
    p <- p + theme(
      plot.background = element_rect(colour = frame_colour, fill = NA,
                                     linewidth = frame_width),
      plot.margin = margin(5, 5, 5, 5)
    )
  }
  
  p
  
}
