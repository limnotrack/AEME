# Phytoplankton share observations in AEME format

Converts a table of phytoplankton group shares from samples (for example
the share of biovolume from cell counts) into AEME observations of the
derived share variables in `phyto_share`, at three resolutions, so that
they can be compared with a simulation and used as calibration targets
(for example in `aemetools`).

## Usage

``` r
phyto_share_obs(
  data,
  date_col = "date",
  group_col = "group",
  share_col = "share",
  lake_id_col = NULL,
  resolution = c("day", "month", "season"),
  min_sd = 0.05
)
```

## Arguments

- data:

  data frame with one row per sample and group.

- date_col, group_col, share_col:

  names of the columns holding the sampling date (`Date` or `POSIXct`),
  the group and the share (0 to 1). Groups are `"cyano"`, `"green"` or
  `"diatom"`, or the model names `"PHY_cyano"`, `"PHY_green"` or
  `"PHY_diatom"`.

- lake_id_col:

  name of a column holding the lake identifier. If `NULL` (default),
  every row is for one lake.

- resolution:

  character; any of `"day"`, `"month"` and `"season"`. Default is all
  three.

- min_sd:

  numeric; floor on the uncertainty of a share. Default 0.05.

## Value

A data frame in AEME observation format (see
[`lake_obs_to_aeme()`](https://limnotrack.com/AEME/reference/lake_obs_to_aeme.md)),
with the columns `Date`, `var_aeme`, `depth` (`NA`, as the variables
have no depth), `value`, `sd`, `lake_id` and `unit`.

## Details

Samples on the same date (for example from two sites) are averaged
first, so each sampling date counts once. Then, for each resolution:

- `"day"`: one value per sampling date, for `PHY_<group>_shr`;

- `"month"`: the mean over the sampled dates in each month, for
  `PHY_<group>_shrm`;

- `"season"`: the mean over the sampled dates in each austral season
  (summer is December to February, named for the year it ends in), for
  `PHY_<group>_shrs`.

The model holds its monthly and seasonal values on every day of the
period, so any date inside the period matches. Each monthly and seasonal
observation is dated on the first sampled date in its period, so that it
falls on a day the lake was sampled and lines up with other observations
from that day. This matters for tools that pick the model output dates
from the observations of the variables a derived variable is calculated
from.

The `sd` column is the uncertainty of each value, in share units:
`sqrt(se^2 + min_sd^2)`, where `se` is the standard error of the mean
over the dates in the period (the standard deviation between the dates,
divided by the square root of their number). A period with a single date
has no standard deviation, so the pooled value of the variable at that
resolution is used. `min_sd` is a floor for the noise that the model and
the sampling share regardless of how many samples there are. Use it to
weight the targets, for example as `1 / sd`.

## See also

[`lake_obs_to_aeme()`](https://limnotrack.com/AEME/reference/lake_obs_to_aeme.md),
[`add_obs()`](https://limnotrack.com/AEME/reference/add_obs.md)

## Examples

``` r
samples <- data.frame(
  date  = as.Date(rep(c("2005-01-20", "2005-02-10", "2005-07-05"), each = 3)),
  group = rep(c("cyano", "green", "diatom"), 3),
  share = c(0.3, 0.5, 0.2,  0.2, 0.5, 0.3,  0.05, 0.25, 0.7)
)
obs <- phyto_share_obs(samples)
obs
#>                   Date        var_aeme depth value         sd lake_id unit
#> 1  2005-01-20 12:00:00   PHY_cyano_shr    NA  0.30 0.05000000  lake_1    1
#> 2  2005-01-20 12:00:00  PHY_cyano_shrm    NA  0.30 0.05000000  lake_1    1
#> 3  2005-01-20 12:00:00  PHY_cyano_shrs    NA  0.25 0.07071068  lake_1    1
#> 4  2005-01-20 12:00:00  PHY_diatom_shr    NA  0.20 0.05000000  lake_1    1
#> 5  2005-01-20 12:00:00 PHY_diatom_shrm    NA  0.20 0.05000000  lake_1    1
#> 6  2005-01-20 12:00:00 PHY_diatom_shrs    NA  0.25 0.07071068  lake_1    1
#> 7  2005-01-20 12:00:00   PHY_green_shr    NA  0.50 0.05000000  lake_1    1
#> 8  2005-01-20 12:00:00  PHY_green_shrm    NA  0.50 0.05000000  lake_1    1
#> 9  2005-01-20 12:00:00  PHY_green_shrs    NA  0.50 0.05000000  lake_1    1
#> 10 2005-02-10 12:00:00   PHY_cyano_shr    NA  0.20 0.05000000  lake_1    1
#> 11 2005-02-10 12:00:00  PHY_cyano_shrm    NA  0.20 0.05000000  lake_1    1
#> 12 2005-02-10 12:00:00  PHY_diatom_shr    NA  0.30 0.05000000  lake_1    1
#> 13 2005-02-10 12:00:00 PHY_diatom_shrm    NA  0.30 0.05000000  lake_1    1
#> 14 2005-02-10 12:00:00   PHY_green_shr    NA  0.50 0.05000000  lake_1    1
#> 15 2005-02-10 12:00:00  PHY_green_shrm    NA  0.50 0.05000000  lake_1    1
#> 16 2005-07-05 12:00:00   PHY_cyano_shr    NA  0.05 0.05000000  lake_1    1
#> 17 2005-07-05 12:00:00  PHY_cyano_shrm    NA  0.05 0.05000000  lake_1    1
#> 18 2005-07-05 12:00:00  PHY_cyano_shrs    NA  0.05 0.08660254  lake_1    1
#> 19 2005-07-05 12:00:00  PHY_diatom_shr    NA  0.70 0.05000000  lake_1    1
#> 20 2005-07-05 12:00:00 PHY_diatom_shrm    NA  0.70 0.05000000  lake_1    1
#> 21 2005-07-05 12:00:00 PHY_diatom_shrs    NA  0.70 0.08660254  lake_1    1
#> 22 2005-07-05 12:00:00   PHY_green_shr    NA  0.25 0.05000000  lake_1    1
#> 23 2005-07-05 12:00:00  PHY_green_shrm    NA  0.25 0.05000000  lake_1    1
#> 24 2005-07-05 12:00:00  PHY_green_shrs    NA  0.25 0.05000000  lake_1    1

if (FALSE) { # \dontrun{
# Add to a lake, simulate the shares over the sampled 0 to 8 m, and calibrate
# against them (see aemetools::calib_aeme())
options(AEME.phyto_share_depth = 8)
aeme <- add_obs(aeme, lake = obs)
vars <- c("PHY_cyano_shrm", "PHY_green_shrm", "PHY_diatom_shrm")
aemetools::calib_aeme(aeme, model = "glm_aed", param = param, path = path,
                      vars_sim = vars,
                      FUN_list = stats::setNames(rep(list(aemetools::rmse), 3), vars),
                      ctrl = ctrl)
} # }
```
