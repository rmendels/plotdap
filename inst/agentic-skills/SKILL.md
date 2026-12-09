---
name: plotdap
description: Help users write correct R code with plotdap to map and animate rerddap tabledap()/griddap() output. Use when users call plotdap(), add_tabledap(), add_griddap(), add_griddap_vectors(), add_bathymetry(), add_ggplot(), add_griddap_contours(), griddap_select_time(), or bbox_set(), or need help with map projections (crs), color scales (cmocean/viridis), animation over time (gganimate), wind/current arrows, glider/drifter/animal tracks, bathymetry, anomaly maps, or layering multiple ERDDAP(TM) datasets on one map.
metadata:
  author: Roy Mendelssohn (@rmendels)
  version: "1.2"
license: MIT
---

plotdap maps and animates data pulled via `rerddap`'s `tabledap()`/`griddap()` functions in a one-line-per-layer pipeline, in either `ggplot2` or base graphics.

## Workflow: Write the Script, Get Approval, Then Run It

These rules apply to every request, including a quick "just show me a map of ...". **Never produce a map, plot, number or data summary on your own without first showing the code that makes it.**

1. **Write the complete R script first.** It must run on its own in a fresh R session:
   - `library()` calls for every package used (`plotdap`, `rerddap`, `magrittr`, ...).
   - The ERDDAP server URL (`url = "https://.../erddap/"`, even for the default server), the dataset ID, and every constraint written out: variables, longitude/latitude limits, depth, and explicit times. Don't use `'last'` or a relative time unless the user asks for "the latest" data. In that case also save the times actually returned (`unique(x$data$time)`).
   - All plotdap calls, then code that saves the result to a named file: `ggplot2::ggsave()` or `png()`/`dev.off()` for a map, `gganimate::anim_save()` for an animation, `saveRDS()` or `write.csv()` for data.
   - Code that saves each fetched data object right after it is fetched: `saveRDS(sst, "<script-name>_sst.rds")`. Data on ERDDAP can change: near-real-time data is replaced by reprocessed versions, and values are revised. The `rerddap` cache can also be cleared. The saved object lets the result be rebuilt later from exactly the data used. For a `griddap()` result, also copy its `.nc` file (`file.copy(sst$summary$filename, "<script-name>_sst.nc")`), because the object only points to the file in the cache.
   - At the end, a record of where the data came from and of the environment, written to `<script-name>_provenance.txt`:
     - for each fetched object, the request URL (`attr(x, "url")`);
     - the dataset's `date_created` and `date_modified` global attributes from `rerddap::info(<dataset id>, url = <server>)$alldata$NC_GLOBAL`, when the server provides them;
     - the date and time the data was fetched;
     - `capture.output(sessionInfo())`.
   - A header comment giving the fetch date, and saying that to rebuild the result from the saved data, replace each fetch call with `readRDS()` of the saved file.
2. **Save the script** under a descriptive name in the user's project (for example `scripts/sst_monterey_2024-06.R`, or next to the user's other code), before anything is run. Tell the user the path.
3. **Show the script and ask for approval.** Briefly say what it will fetch, about how much data, and which files it will write. Don't run it, or any part of it, until the user says yes.
4. **Run the saved file** after approval, with `Rscript <path>` or `source("<path>")`. Never run a different, edited or one-off version. Report the files it wrote, including the saved data and the provenance record.
5. **To change anything, edit the saved script first.** This covers a different color scale, area, time or projection, and fixing an error. Show the change, get approval again, then run the file again. The saved script must always be the exact code behind the latest result.

If R can't be run where you are, still write and save the script, and give the user the command that runs it.

## Core Pattern: plotdap() → add_*() → (add_ggplot() | print)

`plotdap()` builds the base map and picks the graphics engine; each `add_*()` call adds one layer; layers pipe together, and printing (or `add_ggplot()` for further customization) renders the result. **Layers are drawn in the order they are added** — the first data layer is at the bottom.

```r
library(plotdap)
library(rerddap)
library(magrittr)

murSST <- griddap('jplMURSST41',
  latitude = c(35, 40), longitude = c(-125, -120.5),
  time = c('last', 'last'), fields = 'analysed_sst')

p <- plotdap() %>%
  add_griddap(murSST, ~analysed_sst)
p   # print renders it
```

**Wrong pattern:** picking `method` per-layer. `method` is set once, in `plotdap()`, and every subsequent `add_*()`/`add_ggplot()` call in the chain follows it — there's no per-layer override.

## ggplot2 vs base

Set once, in `plotdap(method = ...)`:

| | `"ggplot2"` (default) | `"base"` |
|---|---|---|
| Speed | fast; grids are drawn as images, so large `maxpixels` is fine | fast |
| Extensible via `add_ggplot()` | yes | no (ignored) |
| `animate = TRUE` | supported (needs `gganimate`) | not supported — warns and ignores |
| `bbox_set()` | works (needs a `ggplotdap` object) | errors — "object passed not a plotdap object" |
| Vectors, tracks, bathymetry, anomalies | supported | supported |

```r
plotdap("base") %>% add_griddap(murSST, ~analysed_sst)   # static only
```

## add_tabledap(): Point Data

`table` must be a `rerddap::tabledap()` object; `var` is a one-sided formula. Latitude/longitude columns must be named one of `lat`/`lats`/`latitude` and `lon`/`lons`/`longitude` — anything else throws "Couldn't automatically determine latitude/longitude column."

```r
sardines <- tabledap('FRDCPSTrawlLHHaulCatch',
  fields = c('latitude', 'longitude', 'time', 'scientific_name', 'subsample_count'),
  'time>=2010-01-01', 'time<=2012-01-01',
  'scientific_name="Sardinops sagax"')

p <- plotdap() %>%
  add_tabledap(sardines, ~subsample_count, color = 'algae')

# transform on the fly — var is a formula, so expressions work
p2 <- plotdap() %>% add_tabledap(sardines, ~log2(subsample_count))
```

## Tracks: add_tabledap(group = )

For gliders, drifters, Argo floats, ships or animal tags, pass `group` — a formula naming the column that identifies each platform. Each track is drawn as a line, joined in `time` order (if there is a `time` column, otherwise in row order), with its color varying along the track by `var`. `size` sets the line width. Without `group` you get unconnected points.

```r
gliders <- tabledap('<glider dataset id>',
  fields = c('trajectory', 'time', 'latitude', 'longitude', 'temperature'),
  'time>=2024-01-01')

p <- plotdap() %>%
  add_tabledap(gliders, ~temperature, group = ~trajectory, color = 'thermal')

# animated, growing tracks — needs cumulative = TRUE
p_anim <- plotdap() %>%
  add_tabledap(gliders, ~temperature, group = ~trajectory,
               animate = TRUE, cumulative = TRUE)
```

`group` must be a formula (`~trajectory`), not a string. Animating tracks without `cumulative = TRUE` warns: each frame would contain only one point per track, so no lines are drawn.

## add_griddap(): Gridded Data

`grid` must be a `rerddap::griddap()` object (nc or csv). If the grid has more than one time step, `time` must reduce it to a single layer — a function applied per-pixel (`mean` by default) or a character string exactly matching one of the grid's time values (e.g. `"2016-12-16T00:00:00Z"`) — **unless** `animate = TRUE`.

```r
QMwind <- griddap('erdQMwindmday',
  time = c('2016-11-16', '2017-01-16'),
  latitude = c(30, 50), longitude = c(210, 240), fields = 'x_wind')

# multiple time steps averaged down to one layer (default: mean)
p <- plotdap(mapTitle = "Average wind over time") %>%
  add_griddap(QMwind, ~x_wind)

# one time step
p1 <- plotdap() %>% add_griddap(QMwind, ~x_wind, time = "2016-12-16T00:00:00Z")

# or subset the grid to one time step first (accepts "2016-12-16", a Date or POSIXct)
wind_dec <- griddap_select_time(QMwind, "2016-12-16")
if (!is.null(wind_dec)) {
  p1 <- plotdap() %>% add_griddap(wind_dec, ~x_wind)
}

# animate instead of reducing — ggplot2 method + gganimate required
p_anim <- plotdap() %>%
  add_griddap(QMwind, ~x_wind, animate = TRUE)
```

`maxpixels` (default 10000) controls resolution: larger grids are resampled down to about that many cells, with a message saying so. The default is small so default plots are quick; values of 100000 or more are practical with the ggplot2 method.

`render = "polygon"` (ggplot2 method only) draws each cell as a polygon, as plotdap 1.2.x did. It is much slower; the default `"raster"` is almost always what you want.

`griddap_select_time(grid, time)` returns a copy of `grid` holding only that time step. `time` can be the exact time string, a date alone (`"2016-12-16"` or a `Date`, matching the time step on that day) or a `POSIXct`. If `time` is not in the grid, or a date matches several time steps (e.g. hourly data), it gives a message listing the grid's times (`unique(grid$data$time)`) and returns `NULL` invisibly, with no error — so check for `NULL` before plotting. `grid$summary$filename` still points to the full original file.

**Wrong pattern:** passing a multi-time-step grid with the default `time = mean` and expecting an animation — without `animate = TRUE` it silently collapses to one averaged frame. Multi-timestep grid + `animate = FALSE` (default) + `time` that doesn't fully reduce it → hard `stop()`: `"The 'time' argument hasn't reduced the raster down to a single layer."`

## Anomaly Maps: add_griddap(baseline = )

`baseline` turns the map into `var - baseline`. It can be a single number, or another `griddap()` result (a climatology, or the same dataset for an earlier period). A `griddap` baseline with several time steps is averaged over time, and is interpolated onto the data's grid if the grids differ. Use `baseline_var` when the baseline dataset names the variable differently.

Unless you set `fill`, anomalies use the diverging cmocean `'balance'` palette with color limits symmetric about zero (white = no difference), and the legend reads "<var> anomaly".

```r
# December minus the mean of all three months
p <- plotdap(mapTitle = "Dec 2016 x_wind anomaly") %>%
  add_griddap(QMwind, ~x_wind, time = "2016-12-16T00:00:00Z", baseline = QMwind)

# minus a fixed value
p2 <- plotdap() %>% add_griddap(murSST, ~analysed_sst, baseline = 12)

# monthly anomalies, animated: the same baseline is subtracted from every frame
p3 <- plotdap() %>%
  add_griddap(QMwind, ~x_wind, time = identity, animate = TRUE, baseline = QMwind)

# baseline stored under a different variable name
p4 <- plotdap() %>%
  add_griddap(sst_now, ~sst, baseline = sst_clim, baseline_var = ~sst_mean)
```

## Vector Fields: add_griddap_vectors()

Draws arrows (winds, currents) from the eastward (`u`) and northward (`v`) components. **Both components must be in the same `griddap()` result** — request both fields in one call. Usually added on top of an `add_griddap()` layer showing speed or another variable.

```r
wind <- griddap('erdQMwindmday',
  time = c('2016-11-16', '2017-01-16'),
  latitude = c(30, 50), longitude = c(210, 240),
  fields = c('x_wind', 'y_wind'))

p <- plotdap(crs = "+proj=robin") %>%
  add_griddap(wind, ~sqrt(x_wind^2 + y_wind^2), fill = 'speed') %>%
  add_griddap_vectors(wind, ~x_wind, ~y_wind)

# fewer, longer arrows
p2 <- plotdap("base") %>%
  add_griddap_vectors(wind, ~x_wind, ~y_wind, maxarrows = 150, scale = 1.5)
```

- `maxarrows` (default 400): roughly how many arrows. The grid is thinned by averaging blocks of cells, so each arrow is a block average.
- `scale` (default 1): multiplies arrow length. At 1, the longest arrow is about 90% of the spacing between arrows. Length shows relative speed within the plot, not a fixed unit; there is no reference arrow or arrow legend.
- `time`: as in `add_griddap()`; vectors must reduce to a single time (no animation).
- `color`, `linewidth`, `head_length` (cm) style the arrows; the arrows are a single color.
- Directions are correct on any projection (arrows are computed in lon/lat, then projected).

## Bathymetry: add_bathymetry()

Adds ocean depth, fetched from ETOPO1 (`'etopo180'` on the CoastWatch ERDDAP) by default. `type = "contour"` (default) draws depth lines at `depths` (metres, positive down); `type = "shade"` colors the ocean by depth (land left uncolored, default palette cmocean `'deep'`). This is the only plotdap function that downloads data itself, so it needs a network connection. If the server can't be reached, it prints a message ("could not get metadata for 'etopo180' … the server may be unavailable") and returns the map unchanged, without bathymetry — it does not error, so check for that message if the depth layer is missing.

The area to fetch comes from the layers already on the map, or from `xlim`/`ylim` (degrees). Because layers draw in call order:

- **Contours over data:** add your data first, then `add_bathymetry()` (area is taken from the data).
- **Shading under data:** call `add_bathymetry(type = "shade", xlim = , ylim = )` **first**, then add data. With no layers yet, `xlim`/`ylim` are required.

```r
# contours over SST
p <- plotdap() %>%
  add_griddap(murSST, ~analysed_sst) %>%
  add_bathymetry(depths = c(200, 1000, 3000))

# shading under survey points
p2 <- plotdap() %>%
  add_bathymetry(type = "shade", xlim = c(-126, -116), ylim = c(30, 42)) %>%
  add_tabledap(sardines, ~subsample_count, color = 'thermal')

# fetch once, reuse (avoids downloading again)
topo <- griddap(info('etopo180'), latitude = c(30, 42), longitude = c(-126, -116),
                stride = 2, fields = 'altitude')
p3 <- plotdap() %>% add_bathymetry(bathy = topo, type = "shade")
```

Other arguments: `maxpixels` (default 1e5) thins the download with an ERDDAP stride; `dataset`, `url`, `field` point at another topography source (elevation must be negative below sea level); `color`/`linewidth` style contours; `fill` sets the shading palette. The fetched area covers only `xlim`/`ylim`, so pick limits that cover all your data.

## Layering Multiple Datasets

All `add_*()` calls pipe together onto the same map, drawn in call order:

```r
p <- plotdap("base") %>%
  add_griddap(murSST, ~analysed_sst) %>%
  add_tabledap(sardines, ~subsample_count)
```

Each grid and each table layer gets its own color bar (e.g. bathymetry shading plus an SST grid, or two tabledap layers).

## Color Scales

`color` (tabledap) / `fill` (griddap) take either a single [cmocean](https://matplotlib.org/cmocean/) palette name (e.g. `'algae'`, `'thermal'`, `'balance'`), `'viridis'`, or an explicit vector of hex colors.

```r
add_tabledap(p, sardines, ~subsample_count, color = 'thermal')
add_griddap(p, murSST, ~analysed_sst, fill = c('#132B43', '#56B1F7'))
```

## Map Projections

Pass a proj4 string or EPSG code to `plotdap(crs = ...)`; every layer added afterward is transformed to it.

```r
p <- plotdap(crs = "+proj=robin") %>%
  add_griddap(murSST, ~analysed_sst)

p_polar <- plotdap(
  crs = "+proj=laea +y_0=0 +lon_0=155 +lat_0=-90 +ellps=WGS84 +no_defs")
```

## Customizing with add_ggplot()

Only affects `method = "ggplot2"` plots — appends arbitrary ggplot2 layers/themes/scales to the internal plot. Maps have no axis titles by default; add them here if wanted.

```r
p <- plotdap() %>%
  add_griddap(murSST, ~analysed_sst) %>%
  add_ggplot(ggplot2::theme_bw(),
             ggplot2::labs(x = "Longitude", y = "Latitude"))
```

## Contour Lines: add_griddap_contours()

Adds isolines computed from a griddap **data.frame** (not the plotdap object's raster) on top of an existing `add_griddap()` layer. Must run **before** `add_ggplot()`/printing — it appends directly to the plotdap object's internal ggplot, and later `add_ggplot()` calls stack on top of it, not the reverse. ggplot2 method only.

`lon_col`/`lat_col` default to `"longitude"`/`"latitude"`; check `names(dat$data)` — some `griddap()` results use `lon`/`lat` instead, and then you must pass them.

```r
dat <- griddap(info('jplMURSST41'),
  latitude = c(30, 50), longitude = c(-140, -110),
  time = c('2020-06-15', '2020-06-15'), fields = 'analysed_sst')

p <- plotdap() %>% add_griddap(dat, ~analysed_sst)

# default: 10 evenly-spaced levels
p %>% add_griddap_contours(dat$data, "analysed_sst") %>% add_ggplot()

# explicit levels; columns named lat/lon in this result
p %>% add_griddap_contours(dat$data, "analysed_sst",
  breaks = c(10, 12, 14, 16, 18, 20), lon_col = "lon", lat_col = "lat") %>%
  add_ggplot()
```

For depth contours use `add_bathymetry()` instead.

## Resetting the Bounding Box: bbox_set()

Zooms the map, draws land over the data (`landmask = TRUE`, the default), and/or prepares an interactive plot. Requires a `ggplotdap` object (i.e. `method = "ggplot2"`); passing a base-graphics plotdap object throws `"object passed not a plotdap object"`.

- `xlim`/`ylim` are **longitude/latitude in degrees**, whatever the projection; they are converted to the map's CRS. Longitudes on a 180–360 scale are shifted to match the data. Give one or both.
- **It returns a plain ggplot object, not a plotdap object** — call it last, once, on the plotdap object. You cannot add more plotdap layers to its result or call `bbox_set()` on it again.
- Name the arguments. The second positional argument is `landmask`; `bbox_set(p, xlim, ylim)` (the pre-1.1.1 form) is still accepted, but `xlim = , ylim = ` is clearer.

```r
p <- plotdap() %>% add_tabledap(sardines, ~subsample_count)
p_zoom <- bbox_set(p, xlim = c(-125, -115), ylim = c(30, 50))

# interactive tooltips (lon, lat, value) with plotly — tooltip = "text" is required
p_int <- bbox_set(p, xlim = c(-125, -115), ylim = c(30, 50), interactive = TRUE)
plotly::ggplotly(p_int, tooltip = "text")
```

With a grid layer, plotly prints a long warning beginning `'heatmap' objects don't have these attributes: 'mode'` when the plot is displayed. It is a known `plotly` issue with rasters on `coord_sf()` maps and is harmless; `suppressWarnings()` around `ggplotly()` does not silence it (plotly re-checks at display time). In interactive grid maps the graticule lines are hidden, since plotly would draw them over the data.

## Bundled Example Datasets

`murSST`, `QMwind`, `sardines` — pre-fetched `griddap()`/`tabledap()` results used throughout the package's own examples so they run offline/quickly. `QMwind` contains only `x_wind`, so it cannot be used for `add_griddap_vectors()`; `sardines` has no platform ID, so it cannot be used for tracks.

## Common Mistakes

| Mistake | Fix |
|---|---|
| Naming lat/lon columns something other than `lat`/`lats`/`latitude` or `lon`/`lons`/`longitude` | `add_tabledap()` can't find them and warns; rename the columns first |
| Expecting `animate = TRUE` to work with `method = "base"` | Animation requires `method = "ggplot2"` (and the `gganimate` package) — base silently warns and ignores it |
| Multi-time-step grid, `animate = FALSE`, `time` that doesn't reduce it to one layer | `stop()`: set `animate = TRUE`, or give `time` a reducing function/matching time string |
| `time = "2016-12-16"` when the grid's times are `"2016-12-16T00:00:00Z"` | `add_griddap(time = )` must match a time value exactly. A mismatch warns "The `time` argument doesn't match any of time values" (listing the valid ones), then fails with "invalid layer names". Use `griddap_select_time(grid, "2016-12-16")` first, which also accepts a date alone |
| Passing the result of `griddap_select_time()` straight to `add_griddap()` | It returns `NULL` (with a message) when the time isn't in the grid; check `is.null()` first |
| Calling `bbox_set()` on a `method = "base"` plot | `bbox_set()` only works on `ggplotdap` (ggplot2-method) objects |
| Adding layers to, or calling `bbox_set()` on, the result of `bbox_set()` | It returns a plain ggplot (a second `bbox_set()` errors "object passed not a plotdap object"); finish all `add_*()` calls first, then call `bbox_set()` once |
| `ggplotly()` without `tooltip = "text"` after `bbox_set(interactive = TRUE)` | Pass `tooltip = "text"` to get the lon/lat/value tooltips |
| Calling `add_ggplot()` before `add_griddap_contours()` | Contours must be added first — they append to the internal ggplot directly, so later `add_ggplot()` calls layer on top of them, not vice versa |
| `add_griddap_contours()` errors `lon_col %in% names(data) is not TRUE` | Pass `lon_col`/`lat_col` matching `names(dat$data)` (often `"lon"`/`"lat"`) |
| u and v from two separate `griddap()` calls | `add_griddap_vectors()` takes one grid containing both fields — request `fields = c(u, v)` together |
| `add_tabledap(..., group = "trajectory")` | `group` must be a formula: `group = ~trajectory` |
| Animated tracks with `cumulative = FALSE` | Use `cumulative = TRUE` so tracks grow; otherwise no lines are drawn |
| `add_bathymetry(type = "shade")` added after the data | Shading covers whatever is under it — add it first, with `xlim`/`ylim` |
| `add_bathymetry()` on an empty map without `xlim`/`ylim` | Error: no layers to take the area from; give `xlim` and `ylim` |
| Expecting an anomaly map to use your usual palette | With `baseline`, `fill` defaults to `'balance'`; pass `fill` to override |
| Setting `crs` per-layer | `crs` is set once in `plotdap()`; all layers added afterward inherit it |
| Ambiguous longitude range (all values between 0 and 180) | plotdap can't tell if it's a 0-360 or -180-180 dataset in that range and warns, defaulting to -180/180 — pass unambiguous longitudes if the dataset is actually 0-360 |

## Quick Reference

| Task | Function |
|---|---|
| Start a map, pick engine/projection | `plotdap(method = "ggplot2"/"base", crs = ...)` |
| Add point data | `add_tabledap(plot, table, var, ...)` |
| Add tracks (glider, drifter, float, ship, tag) | `add_tabledap(plot, table, var, group = ~id)` |
| Add gridded data | `add_griddap(plot, grid, var, ...)` |
| Keep one time step of a grid | `griddap_select_time(grid, time)` — `NULL` plus a message if `time` isn't in it |
| Map an anomaly | `add_griddap(plot, grid, var, baseline = <number or griddap>)` |
| Add wind/current arrows | `add_griddap_vectors(plot, grid, ~u, ~v, ...)` |
| Add depth contours or shading | `add_bathymetry(plot, type = "contour"/"shade", ...)` |
| Add contour lines of a grid variable | `add_griddap_contours(plot, data, var, ...)` |
| Customize with raw ggplot2 | `add_ggplot(plot, ...)` |
| Zoom / land mask / interactive tooltips | `bbox_set(plotobj, xlim = , ylim = , landmask = , interactive = )` — returns a ggplot; call last |
| Animate over time | `add_tabledap()`/`add_griddap(..., animate = TRUE)` — ggplot2 method only |
