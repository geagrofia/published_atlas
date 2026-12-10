# make_hatch(): hatch lines clipped to polygons, with a style per code --------------
# Every style argument can be a single value (all codes) or a vector named by code,
# e.g. colour = c(Low = "grey15", Medium = "firebrick").
# If any of them is named, only the named codes are hatched, in that order
# (or give `levels` explicitly).
#
# angles    degrees, 0 = horizontal, counter-clockwise
# spacing   distance between lines, as a fraction of the map width
# colour, width (mm), linetype (1, 2, "dashed", "dotted", ...)

make_hatch <- function(src, codes, crs, xlim, ylim,
                       levels = NULL, angles = c(45, 135, 90, 0), spacing = 0.02,
                       colour = "black", width = 0.25, linetype = 1,
                       title = NULL, legend = TRUE) {
  
  if (is.null(xlim) || is.null(ylim)) {
    stop("Hatching needs both `xlim` and `ylim`, or neither.", call. = FALSE)
  }
  src <- sf::st_as_sf(src)
  if (!all(sf::st_is(src, c("POLYGON", "MULTIPOLYGON")))) {
    stop("The hatch layer must contain polygons.", call. = FALSE)
  }
  
  # which codes are hatched, and in which order
  props <- list(angles = angles, spacing = spacing, colour = colour,
                width = width, linetype = linetype)
  lv <- levels
  if (is.null(lv)) {
    named <- Filter(function(x) !is.null(names(x)), props)
    if (length(named) > 0) lv <- names(named[[1]])
  }
  if (is.null(lv)) {
    lv <- if (is.factor(codes)) base::levels(codes) else sort(unique(codes[!is.na(codes)]))
  }
  lv <- as.character(lv)
  codes <- as.character(codes)
  
  pick <- function(x, what) {
    out <- if (!is.null(names(x))) unname(x[lv]) else rep_len(x, length(lv))
    if (anyNA(out)) {
      stop("Names of `hatch_", what, "` must cover all hatch codes: ",
           paste(lv, collapse = ", "), call. = FALSE)
    }
    out
  }
  ang <- pick(angles, "angles")
  sp  <- pick(spacing, "spacing")
  col <- pick(colour, "colour")
  wd  <- pick(width, "width")
  lt  <- pick(linetype, "linetype")
  
  # planar geometry: lines are straight in the map's own coordinates
  old <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(old)), add = TRUE)
  
  src <- sf::st_transform(sf::st_make_valid(src), crs)
  cx <- mean(xlim); cy <- mean(ylim)
  R  <- sqrt(diff(xlim)^2 + diff(ylim)^2) / 2
  map_w <- diff(xlim)
  
  # Each code is told apart by an invisible alpha difference (1, 0.998, ...), so
  # its legend key can be drawn at its own angle.
  ids <- 1 - 0.002 * (seq_along(lv) - 1)
  
  key <- local({
    angles_ <- ang; ids_ <- ids
    function(data, params, size) {
      a <- data$alpha
      if (is.null(a) || is.na(a)) a <- ids_[1]
      i  <- which.min(abs(ids_ - a))
      th <- angles_[i] * pi / 180
      u  <- c(cos(th), sin(th))
      n  <- c(-sin(th), cos(th))
      k  <- -4:4
      px <- 0.5 + k * 0.28 * n[1]
      py <- 0.5 + k * 0.28 * n[2]
      cl <- data$colour;    if (is.null(cl) || is.na(cl)) cl <- "black"
      lw <- data$linewidth; if (is.null(lw) || is.na(lw)) lw <- 0.5
      ty <- data$linetype;  if (is.null(ty) || is.na(ty)) ty <- 1
      grid::gTree(
        children = grid::gList(grid::segmentsGrob(
          px - 1.5 * u[1], py - 1.5 * u[2], px + 1.5 * u[1], py + 1.5 * u[2],
          gp = grid::gpar(col = cl, lwd = lw * ggplot2::.pt, lty = ty)
        )),
        vp = grid::viewport(clip = "on")
      )
    }
  })
  
  layers <- list()
  for (j in seq_along(lv)) {
    sel <- which(codes == lv[j])
    if (length(sel) == 0) next
    poly <- sf::st_union(sf::st_geometry(src[sel, ]))
    
    step <- sp[j] * map_w
    th <- ang[j] * pi / 180
    u <- c(cos(th), sin(th))
    n <- c(-sin(th), cos(th))
    kmax <- ceiling(R / step)
    
    lines <- sf::st_sfc(lapply(-kmax:kmax, function(k) {
      p0 <- c(cx, cy) + k * step * n
      sf::st_linestring(rbind(p0 - R * u, p0 + R * u))
    }), crs = sf::st_crs(src))
    
    hit <- sf::st_intersection(lines, poly)
    hit <- hit[!sf::st_is_empty(hit)]
    hit <- hit[sf::st_geometry_type(hit) %in% c("LINESTRING", "MULTILINESTRING")]
    if (length(hit) == 0) next
    
    lines_sf <- sf::st_sf(
      .hatch = factor(rep(lv[j], length(hit)), levels = lv),
      geometry = hit
    )
    
    layers[[length(layers) + 1]] <- ggplot2::geom_sf(
      data = lines_sf, mapping = ggplot2::aes(alpha = .hatch),
      colour = col[j], linewidth = wd[j], linetype = lt[j],
      key_glyph = key, show.legend = if (legend) NA else FALSE
    )
  }
  if (length(layers) == 0) return(NULL)
  
  scale <- ggplot2::scale_alpha_manual(
    values = stats::setNames(ids, lv), limits = lv, labels = lv,
    name = title, drop = FALSE, guide = if (legend) "legend" else "none"
  )
  list(layers = layers, scale = scale)
}

