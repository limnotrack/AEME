# Plot phytoplankton growth and its limitation factors in depth and time

Reads GLM-AED output with
[`read_model_outputs()`](https://limnotrack.com/AEME/reference/read_model_outputs.md)
and draws, for each phytoplankton group, depth-time contours of gross
primary production (GPP), the temperature function (`fT`) and each
growth-limitation factor (`fI` light, `fNit` nitrogen, `fPho` phosphorus
and, where the group has a silica requirement, `fSil`), plus a map of
which factor is the most limiting.

## Usage

``` r
plot_phyto_limitation(
  aeme,
  lake_dir,
  groups = c("cyano", "green", "diatom"),
  dates = NULL,
  out = NULL,
  dz = 0.5,
  summary_depth = 5,
  title = NULL,
  file = NULL,
  width = 14,
  height = NULL
)
```

## Arguments

- aeme:

  An [Aeme](https://limnotrack.com/AEME/reference/Aeme.md) object. Used
  to locate the GLM-AED output directory when `lake_dir` is not
  supplied.

- lake_dir:

  Character. Path to the lake model directory (the folder containing the
  `glm_aed` directory). Derived from `aeme` when missing.

- groups:

  Character vector of phytoplankton groups to plot, matching the
  `PHY_<group>` variables in the output. Defaults to
  `c("cyano", "green", "diatom")`. Groups with no limitation variables
  in the output are dropped with a message.

- dates:

  Date vector or `NULL`. Dates to plot; the range of `dates` is used,
  with every day in between. `NULL` plots every date in the output.

- out:

  Optional list as returned by
  [`read_model_outputs()`](https://limnotrack.com/AEME/reference/read_model_outputs.md)
  for `model = "glm_aed"`. Supply to avoid re-reading the output; it
  must contain the `PHY_<group>_*` variables. Defaults to `NULL`.

- dz:

  Numeric. Vertical resolution (m) of the regular depth grid the output
  is interpolated to. Defaults to `0.5`.

- summary_depth:

  Numeric. Depth (m) of the surface layer used for the seasonal
  limitation summary. Defaults to `5`.

- title:

  Character. Plot title. `NULL` (default) gives a title with the plotted
  date range.

- file:

  Character or `NULL`. If supplied, the plot is also saved to this path
  with
  [`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html).

- width, height:

  Numeric. Size (inches) used when saving to `file`. `height` defaults
  to 1.9 inches per row of panels.

## Value

A patchwork object with one column per group and one row per variable
(GPP, `fT`, each limiting factor, most limiting factor); legends are
shared across groups. The summary table – the percentage of days each
factor is the minimum in the top `summary_depth` metres, by season (DJF,
MAM, JJA, SON; southern hemisphere) – is attached as
`attr(, "summary")`.

## Details

In AED, `GPP = R_growth x fT x min(fI, fNit, fPho, fSil)` (with an
additional N-fixation term for cyanobacteria), so the factor that is the
minimum at a given depth and day is the one limiting growth there; `fT`
scales growth on top. Factors near 0 are strongly limiting. AED writes
`PHY_<group>_gpp_c` as a negative (uptake) flux; it is plotted as a
positive value.

The per-factor variables (`PHY_<group>_fI`, `_fNit`, `_fPho`, `_fSil`,
`_fT`) are only written by AED when its diagnostic output is switched on
(`diag_level = 10`).

The model is sampled at the output time step, so `fI` reflects the light
at the output time of day (e.g. a midday snapshot), not a daily mean;
the daily-mean light limitation is stronger.

## See also

[`plot_phytos()`](https://limnotrack.com/AEME/reference/plot_phytos.md),
[`plot_aed_succession()`](https://limnotrack.com/AEME/reference/plot_aed_succession.md),
[`read_model_outputs()`](https://limnotrack.com/AEME/reference/read_model_outputs.md)

## Examples

``` r
if (FALSE) { # \dontrun{
p <- plot_phyto_limitation(aeme)
p
attr(p, "summary")

# re-use output that is already loaded
out <- read_model_outputs(lake_dir = lake_dir, model = "glm_aed")
plot_phyto_limitation(lake_dir = lake_dir, out = out,
                      dates = as.Date(c("2001-07-01", "2004-06-30")))
} # }
```
