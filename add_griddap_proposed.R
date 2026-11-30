# ------------------------------------------------------------------------
# PROPOSED REWRITE -- NOT PART OF THE PACKAGE BUILD
#
# This file sits at the repo root on purpose. It is a proposal covering
# suggestions 1 and 2 from plotdap-suggestions.md:
#
#   1. ggplot2 method of add_griddap(): draw the grid with geom_raster()
#      instead of raster::rasterToPolygons() + geom_sf().
#   2. bbox_set(): accept xlim/ylim in longitude/latitude and convert them
#      to the plot's CRS (and actually use them -- see note in bbox_set()).
#
# Because geom_raster() layers are plain data frames (not sf), three other
# functions that compute bounding boxes / tooltips from layer data have to
# learn about them too, so revised versions of these are included here:
#
#   - print.ggplotdap()       (R/plotdap.R)
#   - bbox_set()              (R/bbox_set.R)
#   - add_plotdap_tooltips()  (R/bbox_set.R)
#
# plus six new internal helpers (.grid_layer_raster(), .grid_layer_polygon(),
# .layer_bbox(), .layers_range(), .transform_limits(), .resolve_limits()).
#
# Nothing changes for method = "base": that path already plots the
# RasterLayer directly with raster::plot().
#
# Backward compatibility: one new argument, `render`, defaults to "raster".
# render = "polygon" gives exactly the old behaviour. All other arguments
# and their defaults are unchanged, so rerddapXtracto::plotBBox() and
# existing user scripts keep working.
#
# Do not source this file alongside the package -- it redefines exported
# functions. Copy the pieces into R/add_griddap.R, R/plotdap.R and
# R/bbox_set.R when ready, then run devtools::document().
# ------------------------------------------------------------------------


#' Add rerddap::griddap() data to a plotdap map
#'
#' \code{add_griddap} adds the data from an 'rerddap::griddap() call to
#' a 'plotdap' map
#' @param plot a \link{plotdap} object.
#' @param grid a \link[rerddap]{griddap} object.
#' @param var a formula defining a variable, or function of variables to visualize.
#' @param fill either a character string of length 1 matching a name in the
#' package \code{cmocean} or a vector of color codes.
#' This defines the colorscale used to encode values
#' of \code{var}.
#' @param maxpixels integer > 0. Maximum number of cells to use for the plot.
#' If maxpixels < ncell(x), the grid is resampled before plotting.
#' The default is small so the default plot is fast; larger values
#' give finer resolution.
#' @param time how to resolve multiple time frames. Choose one of the following:
#' \itemize{
#'   \item A function to apply to each observation at a particular location
#'   (\link{mean} is the default).
#'   \item A character string (of length 1) matching a time value.
#' }
#' @param animate whether to animate over the \code{time} variable (if it exists).
#' Currently only implemented for \code{method='ggplot2'} and requires the
#' gganimate package.
#' @param cumulative - if animation should be cumulative -default FALSE
#' @param render how the grid is drawn when \code{method='ggplot2'}
#' (ignored for \code{method='base'}). \code{"raster"} (the default) draws
#' the grid as an image with \code{geom_raster()}, which is much faster and
#' allows a larger \code{maxpixels}. \code{"polygon"} converts every cell to
#' a polygon and draws it with \code{geom_sf()}, as in plotdap 1.2.x and earlier.
#' @param ... arguments passed along to \code{geom_raster()} when
#' \code{render = "raster"}, or to \code{geom_sf()} when
#' \code{render = "polygon"} (if \code{method='ggplot2'}, otherwise ignored).
#' @return A plotdap object
#' @export
#' @rdname add_griddap
#' @examples
#'
#' # base plotting tends to be faster,
#' # but is less extensible plotdap("base")
#'
#' # actual datasets in data folder to meet execution timings
#'
#'
#'  # murSST <- rerddap::griddap(
#'  #  ' jplMURSST41', latitude = c(35, 40), longitude = c(-125, -120.5),
#'  #   time = c('last', 'last'), fields = 'analysed_sst'
#'  # )
#'
#'  # QMwind <- rerddap::griddap(
#'  #  'erdQMwindmday', time = c('2016-11-16', '2017-01-16'),
#'  #  latitude = c(30, 50), longitude = c(210, 240),
#'  #  fields = 'x_wind'
#'  #  )
#'
#' p <- plotdap(crs = "+proj=robin")
#' p <- add_griddap(p, murSST, ~analysed_sst)
#'
#' # the pre-1.3 polygon rendering
#' # p <- add_griddap(plotdap(), murSST, ~analysed_sst, render = "polygon")
#'
#'  # p <- plotdap(mapTitle = "Average wind over time")
#'  # p <- add_griddap(p, QMwind, ~x_wind)
#'
#' # p <- plotdap("base", crs = "+proj=robin")
#' # p <- add_griddap(p, murSST, ~analysed_sst)
#'
#' # layer tables on top of grids
#' require(magrittr)
#' p <- plotdap("base") %>%
#'   add_griddap(murSST, ~analysed_sst) %>%
#'   add_tabledap(sardines, ~subsample_count)
#'
#' # multiple time periods
#' p <- plotdap("base", mapTitle = "Average wind over time")
#' p <- add_griddap(p, QMwind, ~x_wind)
#'

add_griddap <- function(plot, grid, var, fill = "viridis",
                        maxpixels = 10000, time = mean, animate = FALSE,
                        cumulative = FALSE, render = c("raster", "polygon"),
                        ...) {
  if (!is.grid(grid))
    stop("The `grid` argument must be a `griddap()` object", call. = FALSE)
  if (!lazyeval::is_formula(var))
    stop("The `var` argument must be a formula", call. = FALSE)
  if (!is.function(time) && !is.character(time))
    stop("The `time` argument must be a function or a character string",
         call. = FALSE)
  render <- match.arg(render)

  # ---- everything from here to the color scale is unchanged ----

  # create raster object from filename;
  # otherwise create a sensible raster from data
  r <- get_raster(grid, var)

  # checks for naming and numeric lat/lon
  latlon_is_valid(r)
  # adjust to ensure everthing is on standard lat/lon scale
  r <- latlon_adjust(r)

  # if necessary, reduce a RasterBrick to a RasterLayer
  # http://gis.stackexchange.com/questions/82390/summarize-values-from-a-raster-brick-by-latitude-bands-in-r
  if (body(time) == 'UseMethod("mean")') {
    time <- function(x) mean(x, na.rm = TRUE)
  }
  if (raster::nlayers(r) > 1) {
    if (is.function(time)) {
      r <- raster::calc(r, time)
    } else {
      nm <- make.names(time)
      if (!nm %in% names(r)) {
        warning(
          "The `time` argument doesn't match any of time values.\n",
          sprintf(
            "Valid options include: '%s'",
            paste(unique(grid$data$time), collapse = "', '")
          ),
          call. = FALSE
        )
      }
      r <- r[[nm]]
    }

    if (raster::nlayers(r) > 1 && !animate) {
      stop(
        "The `time` argument hasn't reduced the raster down to a single layer.\n",
        "Either set `animate=TRUE` or provide a suitable value to `time`.",
        call. = FALSE
      )
    }
  }

  # simplify raster, if necessary
  n <- raster::ncell(r)
  if (n > maxpixels) {
    message("grid object contains more than ", maxpixels, " pixels")
    message("increase `maxpixels` for a finer resolution")
    rnew <- raster::raster(
      nrow = floor(raster::nrow(r) * sqrt(maxpixels / n)),
      ncol = floor(raster::ncol(r) * sqrt(maxpixels / n)),
      crs = raster::crs(r),
      ext = raster::extent(r)
    )
    if (inherits(r, "RasterBrick")) {
      for (i in seq_len(raster::nlayers(r))) {
        junk <- raster::resample(r[[i]], rnew, method = 'bilinear')
        if (i == 1) {
          temp <- junk
        } else {
          temp <- raster::addLayer(temp, junk)
        }
      }
      r <- raster::brick(temp)
    } else {
      r <- raster::resample(r, rnew, method = 'bilinear')
    }
  }

  # assumes we apply sf::st_crs() to plot on initiation
  # Projecting here means the raster cells form a regular grid in the
  # plot's CRS, which is what geom_raster() needs.
  if (inherits(plot$crs, "crs")) {
    crs_string <- plot$crs$proj4string
    if (!is.na(plot$crs$epsg)) {
      epsg_string <- paste0("+init=epsg:", plot$crs$epsg)
      crs_string <- paste(epsg_string, crs_string)
    }
    r <- raster::projectRaster(r, crs = crs_string)
  }

  # color scale
  if (length(fill) == 1) {
     if (fill == 'viridis') {
       cols <- viridis::viridis(256)
     } else {
       cols <- cmocean::cmocean(fill)(256)
     }
  }  else {
     cols <- fill
  }

  # ---- ggplot2 method: the changed part ----
  if (is_ggplotdap(plot)) {
    var_name <- lazyeval::f_text(var)

    grid_layers <- if (identical(render, "raster")) {
      .grid_layer_raster(r, var_name, cols, ...)
    } else {
      .grid_layer_polygon(r, var_name, cols, ...)
    }

    if (animate) {
      try_gganimate()
      plot$animate <- TRUE
      # one frame per raster layer (time step)
      plot$nper <- raster::nlayers(r)
      plot$ggplot <- plot$ggplot +
        gganimate::transition_manual(variable, cumulative = cumulative) +
        ggplot2::labs(title = "{current_frame}")
    }

    return(do.call(add_ggplot, c(list(plot), grid_layers)))
  }

  # ---- base method: unchanged ----
  if (animate) {
    warning(
      "Animations are currently only implemented for `method='ggplot2'`",
      call. = FALSE
    )
  }

  # TODO: more props!
  grid <- structure(
    r, props = list(
      name = lazyeval::f_text(var),
      values = raster::values(r),
      color = cols
    )
  )

  # Throw a warning if the grid extent overlaps with another grid?
  plot$layers <- c(
    plot$layers, list(grid)
  )

  plot
}


# ------------------------------------------------------------------------
# Internal helpers for add_griddap() (ggplot2 method)
# ------------------------------------------------------------------------

# New default: one row per cell centre, drawn as an image by geom_raster().
# r is already projected to the plot CRS, so x/y are plot coordinates and
# coord_sf() (with default_crs = NULL) uses them as-is.
.grid_layer_raster <- function(r, var_name, cols, ...) {
  cell_df <- raster::as.data.frame(r, xy = TRUE)
  layer_cols <- setdiff(names(cell_df), c("x", "y"))
  # long format: one row per cell per time step, same columns
  # ("variable" + var_name) as the polygon version so animation is unchanged.
  # var_name is an argument here, so it must be injected with !! --
  # {{var_name}} would capture the caller's expression, not its value.
  cell_df <- tidyr::gather(cell_df, key = "variable", value = !!var_name,
                           tidyr::all_of(layer_cols))
  # NA cells (land, or outside the projection after projectRaster()) are
  # kept: geom_raster() needs the full regular grid of x/y values, and
  # dropping whole NA columns triggers its "uneven intervals" warning.
  # na.rm = TRUE (unless the user passes their own via ...) stops the
  # "Removed rows containing missing values" warning; na.value = NA in the
  # scale draws any remaining NA cells as transparent.
  geom_args <- utils::modifyList(list(na.rm = TRUE), list(...))

  list(
    do.call(ggplot2::geom_raster, c(
      list(
        data = cell_df,
        mapping = ggplot2::aes(x = .data$x, y = .data$y, fill = .data[[var_name]])
      ),
      geom_args
    )),
    scale_fill_gradientn(name = var_name, colors = cols, na.value = NA)
  )
}

# Old behaviour, kept for render = "polygon".
.grid_layer_polygon <- function(r, var_name, cols, ...) {
  s <- sf::st_as_sf(raster::rasterToPolygons(r))
  vars <- setdiff(names(s), "geometry")
  sg <- sf::st_as_sf(tidyr::gather(s, key = "variable", value = !!var_name,
                                   tidyr::all_of(vars)))
  list(
    geom_sf(data = sg,
            mapping = ggplot2::aes(fill = .data[[var_name]], colour = .data[[var_name]]),
            ...),
    scale_fill_gradientn(name = var_name, colors = cols),
    scale_colour_gradientn(colors = cols)
  )
}


# ------------------------------------------------------------------------
# Bounding-box / limits helpers (used by print.ggplotdap() and bbox_set())
# ------------------------------------------------------------------------

# Bounding box of one layer's data, in the plot CRS.
#   - sf data (background map, tabledap points, polygon grids, contours):
#     transformed to the plot CRS first. Contour layers are stored in
#     EPSG:4326, so on a projected map their bbox used to be in degrees
#     while every other layer was in metres.
#   - geom_raster data frames (x/y cell centres in the plot CRS): only
#     cells with data count (as with the old polygons, which dropped NA
#     cells), widened by half a cell so the full cells are inside the limits.
#   - anything else (e.g. a geom_text() added with add_ggplot()): NULL,
#     so it is ignored instead of making sf::st_bbox() fail.
.layer_bbox <- function(layer_data, crs) {
  if (inherits(layer_data, "sf")) {
    if (inherits(crs, "crs") && !is.na(crs) &&
        !is.na(sf::st_crs(layer_data)) && sf::st_crs(layer_data) != crs) {
      layer_data <- sf::st_transform(layer_data, crs)
    }
    return(sf::st_bbox(layer_data))
  }
  if (is.data.frame(layer_data) && all(c("x", "y") %in% names(layer_data))) {
    layer_data <- layer_data[stats::complete.cases(layer_data), , drop = FALSE]
    if (nrow(layer_data) == 0) return(NULL)
    half_cell <- function(v) {
      steps <- diff(sort(unique(v)))
      if (length(steps) == 0) 0 else min(steps) / 2
    }
    dx <- half_cell(layer_data$x)
    dy <- half_cell(layer_data$y)
    return(c(
      xmin = min(layer_data$x) - dx, ymin = min(layer_data$y) - dy,
      xmax = max(layer_data$x) + dx, ymax = max(layer_data$y) + dy
    ))
  }
  NULL
}

# Combined x/y range over a list of layer data, in the plot CRS.
.layers_range <- function(layer_data_list, crs) {
  bbs <- Filter(Negate(is.null), lapply(layer_data_list, .layer_bbox, crs = crs))
  list(
    xlim = Reduce(range, lapply(bbs, "[", c("xmin", "xmax"))),
    ylim = Reduce(range, lapply(bbs, "[", c("ymin", "ymax")))
  )
}

# Transform an xlim/ylim box from one CRS to another. The box edges are
# densified (n points per edge) so curved edges in the target projection
# are captured, not just the four corners. Points that fall outside the
# target projection's valid area (Inf/NaN) are dropped.
.transform_limits <- function(xlim, ylim, from, to, n = 50) {
  xs <- seq(xlim[1], xlim[2], length.out = n)
  ys <- seq(ylim[1], ylim[2], length.out = n)
  ring <- rbind(
    cbind(xs, ylim[1]), cbind(xlim[2], ys),
    cbind(rev(xs), ylim[2]), cbind(xlim[1], rev(ys))
  )
  pts <- sf::st_sfc(sf::st_multipoint(ring), crs = from)
  xy <- sf::st_coordinates(sf::st_transform(pts, to))
  ok <- is.finite(xy[, "X"]) & is.finite(xy[, "Y"])
  if (!any(ok)) {
    stop("xlim/ylim lie outside the area valid for the map projection",
         call. = FALSE)
  }
  list(xlim = range(xy[ok, "X"]), ylim = range(xy[ok, "Y"]))
}

# Work out the final limits for coord_sf(), in the plot CRS.
#   user_xlim/user_ylim: what the user passed to bbox_set(), in lon/lat
#                         (either may be NULL).
#   data_xlim/data_ylim: the range of the data, already in the plot CRS.
.resolve_limits <- function(user_xlim, user_ylim, data_xlim, data_ylim, crs) {
  # nothing supplied: behave exactly as before
  if (is.null(user_xlim) && is.null(user_ylim)) {
    return(list(xlim = data_xlim, ylim = data_ylim))
  }

  # match latlon_adjust(): grids/tables entirely in (180, 360) were
  # shifted to (-180, 0), so shift limits given on that scale too
  if (!is.null(user_xlim) && all(dplyr::between(user_xlim, 180, 360))) {
    user_xlim <- user_xlim - 360
  }

  lonlat <- !inherits(crs, "crs") || is.na(crs) || isTRUE(sf::st_is_longlat(crs))
  if (lonlat) {
    return(list(xlim = user_xlim %||% data_xlim, ylim = user_ylim %||% data_ylim))
  }

  # projected map: fill in whichever limit was not supplied from the data
  # (converted to lon/lat), then convert the lon/lat box to the plot CRS
  wgs84 <- sf::st_crs(4326)
  if (is.null(user_xlim) || is.null(user_ylim)) {
    data_ll <- .transform_limits(data_xlim, data_ylim, from = crs, to = wgs84)
    user_xlim <- user_xlim %||% data_ll$xlim
    user_ylim <- user_ylim %||% data_ll$ylim
  }
  .transform_limits(user_xlim, user_ylim, from = wgs84, to = crs)
}


# ------------------------------------------------------------------------
# Revised print.ggplotdap()  (R/plotdap.R)
# Only change: bounding boxes come from .layers_range(), which understands
# geom_raster data frames and transforms sf layers to the plot CRS.
# ------------------------------------------------------------------------

#' Print a ggplot plotdap object
#'
#' @param x a ggplotdap object
#' @param ... currently unused
#' @export
print.ggplotdap <- function(x, ...) {
  # find a sensible x/y range from the data layers
  gg <- x$ggplot
  dots <- list(...)
  layer_data <- lapply(gg$layers, function(y) y$layer_data(gg$data))
  if (isTRUE(dots$landmask)) {
    gg$layers[1:2] <- rev(gg$layers[1:2])
    layer_data[1:2] <- rev(layer_data[1:2])
    lims <- .layers_range(layer_data[1], x$crs)
    x$ggplot <- gg
  } else {
    lims <- .layers_range(layer_data[-1], x$crs)
  }
  x <- suppressMessages(add_ggplot(
    x, coord_sf(
      crs = x$crs, datum = x$datum,
      xlim = lims$xlim, ylim = lims$ylim
    )
  ))

  if (isTRUE(x$animate)) {
    print(gganimate::animate(x$ggplot, nframes = x$nper,
                             fps = 1, duration = x$nper))
  } else {
    print(x$ggplot)
  }
  invisible(x)
}


# ------------------------------------------------------------------------
# Revised bbox_set()  (R/bbox_set.R)
# ------------------------------------------------------------------------

#' change bounding box in plotdap object
#'
#' \code{bbox_set}changes the bounding box in an plotdap object.
#' Particularly needed if using gganimate::animate()
#' @export
#' @param plotobj valid plotdap object
#' @param landmask optional: if true land is plotted over the data
#' @param xlim optional: new longitude limits of the bounding box, in degrees,
#' otherwise taken from the plotdap object. Longitudes on a (180, 360) scale
#' are converted to (-180, 0) to match how plotdap stores the data.
#' @param ylim optional: new latitude limits of the bounding box, in degrees,
#' otherwise taken from the plotdap object
#' @param interactive optional: if true  creates an interactive version of the graphic
#' @return a ggplot object with reset limits. If interactive is true,  then returns a
#'            ggplot object that will work with the `plotly` package.
#' @details \code{xlim} and \code{ylim} are always given in longitude/latitude,
#' whatever projection the map uses; they are converted to the map's
#' coordinate reference system before being applied.
#'
#' @examples
#' p <- plotdap()
#' p <- add_tabledap(p, sardines, ~subsample_count)
#' xlim = c(-125, -115)
#' ylim <- c(30., 50.)
#' p <- bbox_set(p, xlim = xlim, ylim = ylim)

bbox_set <- function(plotobj, landmask = TRUE, xlim = NULL, ylim = NULL, interactive = FALSE) {
  if (!inherits(plotobj, "ggplotdap")) {
    stop("object passed not a plotdap object")
  }
  if (!is.null(xlim)){
    if (length(xlim) != 2) {
      stop("xlim does not contain two items")
    }
    if (xlim[1] > xlim[2]) {
      stop("xlim improperly ordered")
    }
  }
  if (!is.null(ylim)){
    if (length(ylim) != 2) {
      stop("ylim does not contain two items")
    }
    if (ylim[1] > ylim[2]) {
      stop("ylim improperly ordered")
    }
  }
  gg <- plotobj$ggplot
  # NOTE: unchanged order. add_plotdap_tooltips() edits layer 2 in place
  # (ggplot2 layers are environments), which is why the edit survives the
  # `plotobj$ggplot <- gg` below. Fragile, but outside the scope of this change.
  if (interactive) {plotobj <- add_plotdap_tooltips(plotobj)}
  layer_data <- lapply(gg$layers, function(y) y$layer_data(gg$data))
  if (landmask) {
    gg$layers[1:2] <- rev(gg$layers[1:2])
    layer_data[1:2] <- rev(layer_data[1:2])
    data_lims <- .layers_range(layer_data[1], plotobj$crs)
    plotobj$ggplot <- gg
  } else {
    data_lims <- .layers_range(layer_data[-1], plotobj$crs)
  }

  # The old code validated xlim/ylim and then overwrote them with the data
  # range, so user-supplied limits never took effect. They are now used,
  # interpreted as lon/lat and converted to the plot CRS.
  lims <- .resolve_limits(xlim, ylim, data_lims$xlim, data_lims$ylim,
                          plotobj$crs)

  plotobj$ggplot <- plotobj$ggplot + ggplot2::coord_sf(
                 crs = plotobj$crs, datum = plotobj$datum,
                  xlim = lims$xlim, ylim = lims$ylim
                 )
  plotobj$ggplot
}


# ------------------------------------------------------------------------
# Revised add_plotdap_tooltips()  (R/bbox_set.R)
# sf layers: unchanged. geom_raster layers: tooltip from the cell centres,
# converted to lon/lat when the map is projected.
# ------------------------------------------------------------------------

# Add tooltip data to plotdap object (modifies layer 2)
add_plotdap_tooltips <- function(plotdap_obj) {

  # Get the data from layer 2
  plot_data <- plotdap_obj$ggplot$layers[[2]]$data

  if (inherits(plot_data, "sf")) {
    # Extract centroid coordinates
    coords <- sf::st_coordinates(sf::st_centroid(plot_data$geometry))
    plot_data$lon <- coords[, "X"]
    plot_data$lat <- coords[, "Y"]
    var_name <- setdiff(names(plot_data), c("variable", "geometry", "lon", "lat"))[1]
  } else {
    # geom_raster() layer: x/y are cell centres in the plot CRS
    crs <- plotdap_obj$crs
    if (inherits(crs, "crs") && !is.na(crs) && !isTRUE(sf::st_is_longlat(crs))) {
      pts <- sf::st_as_sf(plot_data[c("x", "y")], coords = c("x", "y"), crs = crs)
      coords <- sf::st_coordinates(sf::st_transform(pts, 4326))
      plot_data$lon <- coords[, "X"]
      plot_data$lat <- coords[, "Y"]
    } else {
      plot_data$lon <- plot_data$x
      plot_data$lat <- plot_data$y
    }
    var_name <- setdiff(names(plot_data), c("x", "y", "variable", "lon", "lat"))[1]
  }

  # Create tooltip text
  plot_data$hover_text <- paste0(
    "Lon: ", round(plot_data$lon, 3), "\n",
    "Lat: ", round(plot_data$lat, 3), "\n",
    var_name, ": ", round(plot_data[[var_name]], 3)
  )

  # Update the layer
  plotdap_obj$ggplot$layers[[2]]$data <- plot_data
  plotdap_obj$ggplot$layers[[2]]$mapping$text <- quote(hover_text)

  # Return modified object
  return(plotdap_obj)
}

utils::globalVariables("hover_text")
