
<!-- README.md is generated from README.Rmd. Please edit that file -->

# plotdap

The `plotdap` package makes it easy to map data acquired via the
`rerddap` functions `tabledap()` or `griddap()`.

## Installation

You can install the released version of plotdap from
[CRAN](https://CRAN.R-project.org) with:

``` r
install.packages("plotdap")
```

The development version is available from Github and can be installed
with:

``` r
devtools::install_github('rmendels/plotdap')
```

## Functions

**plotdap** has nine main functions and can produce plots in both base
graphics and `ggplot2` graphics, though certain features only work with
`ggplot2`:

- `plotdap()` sets up the base map:

  - `plotdap(method = c("ggplot2", "base"), mapData = maps::map("world", plot = FALSE, fill = TRUE), crs = NULL, datum = sf::st_crs(4326), mapTitle = NULL, mapFill = "gray80", mapColor = "gray90", ...)`

- `add_tabledap()` adds the results from a `rerddap::tabledap()` call,
  as points or, with `group`, as tracks (gliders, drifters, floats,
  ships, tagged animals):

  - `add_tabledap(plot, table, var, color = c("#132B43", "#56B1F7"), size = 1.5, shape = 19, animate = FALSE, cumulative = FALSE, group = NULL, ...)`

- `add_griddap()` adds the results from a `rerddap::griddap()` call,
  or, with `baseline`, the anomaly from a number or another grid:

  - `add_griddap(plot, grid, var, fill = "viridis", maxpixels = 10000, time = mean, animate = FALSE, cumulative = FALSE, render = c("raster", "polygon"), baseline = NULL, baseline_var = NULL, ...)`

- `add_griddap_contours()` adds contour lines of a variable in a
  `rerddap::griddap()` result:

  - `add_griddap_contours(p, data, var, n_breaks = 10L, breaks = NULL, lon_col = "longitude", lat_col = "latitude", color = "black", linewidth = 0.3, alpha = 1, crs = 4326L)`

- `add_griddap_vectors()` adds arrows for vector fields such as winds
  or currents, from the u and v components in a `rerddap::griddap()`
  result:

  - `add_griddap_vectors(plot, grid, u, v, time = mean, maxarrows = 400, scale = 1, color = "black", linewidth = 0.4, head_length = 0.15, ...)`

- `add_bathymetry()` adds ocean depth as contour lines or shading,
  fetched from ETOPO1 on ERDDAP or from a `rerddap::griddap()` result
  you supply:

  - `add_bathymetry(plot, type = c("contour", "shade"), depths = c(200, 1000, 2000, 3000, 4000), xlim = NULL, ylim = NULL, bathy = NULL, dataset = "etopo180", url = "https://coastwatch.pfeg.noaa.gov/erddap/", field = "altitude", maxpixels = 1e+05, color = "grey40", linewidth = 0.3, fill = "deep")`

- `add_ggplot()` allows customization of the plot when `ggplot2` is
  used:

  - `add_ggplot(plot, ...)`

- `bbox_set()` resets the bounding box and prepares the object for
  interactive plotting:

  - `bbox_set(plotobj, landmask = TRUE, xlim = NULL, ylim = NULL, interactive = FALSE)`

- `griddap_select_time()` returns a copy of a `rerddap::griddap()`
  result with only one time period, so it can be mapped without
  reducing several time periods to one:

  - `griddap_select_time(grid, time)`

## Examples

Extensive examples are gven in the vignette, which can also be viewed
at:

<https://rmendels.github.io/Using_plotdap.html>

## Using plotdap with an AI agent

**plotdap** includes a skill file for AI coding agents such as Claude
Code. A skill tells the agent how to use **plotdap** correctly. The file
is installed with the package, and you can find it with:

``` r
system.file("agentic-skills", "SKILL.md", package = "plotdap")
```

For Claude Code, copy it to your skills folder:

``` r
skill_dir <- file.path(path.expand("~"), ".claude", "skills", "plotdap")
dir.create(skill_dir, recursive = TRUE, showWarnings = FALSE)
file.copy(system.file("agentic-skills", "SKILL.md", package = "plotdap"),
          skill_dir, overwrite = TRUE)
```

Other agents have their own place for skills; see their documentation.

The skill is written so that results can be reproduced. It tells the agent
never to just return a map or a number. Instead the agent must:

- write a complete R script that runs on its own, with the ERDDAP server,
  dataset, constraints and times written out;
- save the script in your project and show it to you for approval before
  running anything;
- run only the saved script, and change the script first for any change;
- save the data it fetched and a record of where the data came from (the
  request URLs, the dataset's dates, when the data was fetched and the R
  session information).

Read the script before you approve it. Data on ERDDAP servers can change
over time, so keep the saved data and the record with your results.

## Other

Generative AI tools have been used to assist in the development and 
maintenance of this package, including code 
generation, refactoring, testing, code review and documentation. 
All AI-assisted contributions are subject to human review and validation. 
The package authors retain responsibility for the correctness, quality and licensing 
of the code.
