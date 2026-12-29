#' Phytoplankton group shares (derived variables)
#'
#' Nine derived output variables give the share of total phytoplankton made up
#' by each of three groups, at three time resolutions. They exist so that
#' phytoplankton *composition* can be compared with, and calibrated against,
#' count-based observations, which are shares of biovolume rather than
#' concentrations.
#'
#' | Group | Daily | Monthly | Seasonal |
#' |---|---|---|---|
#' | Cyanobacteria (`PHY_cyano`) | `PHY_cyano_shr` | `PHY_cyano_shrm` | `PHY_cyano_shrs` |
#' | Green algae (`PHY_green`) | `PHY_green_shr` | `PHY_green_shrm` | `PHY_green_shrs` |
#' | Diatoms (`PHY_diatom`) | `PHY_diatom_shr` | `PHY_diatom_shrm` | `PHY_diatom_shrs` |
#'
#' The share is `PHY_<group>` divided by the sum of the three groups present in
#' the output, so the three shares add to 1. Each group is first averaged over
#' the surface layer at every time step: the epilimnion (`HYD_epidep`, as for
#' the TLI variables) or, if the option `AEME.phyto_share_depth` is a number, the
#' layers shallower than that depth in metres. Set it to match the depth
#' sampled in the field, for example `options(AEME.phyto_share_depth = 8)` for a
#' 0 to 8 m integrated sample. The layer mean is not weighted by layer
#' thickness, as for the TLI variables.
#'
#' The three resolutions differ in how the share is aggregated, and in which
#' observations they should be compared with:
#'
#' * `_shr` (daily): the share on each day. Compare with the share in a sample
#'   taken on that day.
#' * `_shrm` (monthly): the share of the month, which is the sum of the group
#'   over the days of the month divided by the sum of the total. It is held on
#'   every day of the month, as the annual TLI values are held on every day of
#'   the year. Compare with the mean of the samples in that month.
#' * `_shrs` (seasonal): as monthly, for the austral season, where summer is
#'   December to February and is named for the year it ends in. Compare with
#'   the mean of the samples in that season.
#'
#' Observations are built with [phyto_share_obs()], which dates the monthly
#' and seasonal values so that they fall inside the period the model holds
#' them over.
#'
#' Shares are in the same basis as the model output: for GLM-AED this is the
#' group biomass as AEME reads it, which is not the same as biovolume. A share
#' of biovolume is a first-order guide to a share of carbon or chlorophyll-a,
#' not an equivalent.
#'
#' @name phyto_share
#' @seealso [phyto_share_obs()], [add_deriv_output()]
#' @noRd
NULL

# Groups and the suffix of each resolution
.phyto_share_groups <- c(cyano = "PHY_cyano", green = "PHY_green", diatom = "PHY_diatom")
.phyto_share_suffix <- c(day = "shr", month = "shrm", season = "shrs")

#' Name of a phytoplankton share variable
#' @noRd
phyto_share_var <- function(group, period = c("day", "month", "season")) {
  period <- match.arg(period)
  paste0("PHY_", group, "_", .phyto_share_suffix[[period]])
}

#' Season key (`"<year>-<DJF|MAM|JJA|SON>"`); December belongs to the next year
#' @noRd
phyto_season_key <- function(date) {
  m <- as.integer(format(date, "%m"))
  y <- as.integer(format(date, "%Y")) + (m == 12L)
  s <- c("DJF", "DJF", "MAM", "MAM", "MAM", "JJA", "JJA", "JJA",
         "SON", "SON", "SON", "DJF")[m]
  paste0(y, "-", s)
}

#' Mean over the surface layer of a depth-resolved variable, per time step
#'
#' Epilimnion by default, or the layers above `AEME.phyto_share_depth` metres.
#' Falls back to the shallowest layer when none qualifies (see `epi_idx()`).
#' @noRd
phyto_layer_mean <- function(out_list, var) {
  depths <- out_list$LKE_depths
  x      <- out_list[[var]]
  fixed  <- getOption("AEME.phyto_share_depth", NULL)
  epi    <- out_list$HYD_epidep
  safe_apply(ncol(x), function(c) {
    idx <- if (is.null(fixed)) {
      epi_idx(depths[, c], epi[c])
    } else {
      i <- which(depths[, c] <= fixed)
      if (length(i) == 0) which.min(depths[, c]) else i
    }
    v <- mean(x[idx, c], na.rm = TRUE)
    if (is.nan(v)) NA_real_ else v
  })
}

#' Share of one phytoplankton group at one resolution
#' @param out_list model output list.
#' @param group `"cyano"`, `"green"` or `"diatom"`.
#' @param period `"day"`, `"month"` or `"season"`.
#' @return numeric vector, one value per time step, or `NULL` if the output
#'   lacks the group or the depth information.
#' @noRd
calc_phyto_share <- function(out_list, group, period) {
  vars    <- unname(.phyto_share_groups)
  target  <- .phyto_share_groups[[group]]
  present <- vars[vars %in% names(out_list)]
  req <- c(target, "LKE_depths", if (is.null(getOption("AEME.phyto_share_depth"))) "HYD_epidep")
  if (!check_vars(out_list, req)) {
    return(NULL)
  }
  date <- out_list$Date
  if (period != "day" && is.null(date)) {
    return(NULL)
  }

  # surface-layer mean of every group present, one column per group
  m <- vapply(present, function(v) phyto_layer_mean(out_list, v),
              numeric(ncol(out_list[[target]])))
  if (!is.matrix(m)) m <- matrix(m, ncol = length(present), dimnames = list(NULL, present))
  g   <- m[, target]
  tot <- rowSums(m)

  if (period == "day") {
    out <- g / tot
    out[!is.finite(out) | tot <= 0] <- NA_real_
    return(as.numeric(out))
  }

  key <- if (period == "month") {
    format(as.Date(date), "%Y-%m")
  } else {
    phyto_season_key(as.Date(date))
  }
  out <- rep(NA_real_, length(g))
  for (k in unique(key)) {
    i  <- which(key == k & is.finite(g) & is.finite(tot))
    if (length(i) == 0 || sum(tot[i]) <= 0) next
    out[key == k] <- sum(g[i]) / sum(tot[i])
  }
  out
}

# One calculator per variable, in the form the derived registry expects
.phyto_share_calcs <- local({
  grid <- expand.grid(group = names(.phyto_share_groups),
                      period = names(.phyto_share_suffix),
                      stringsAsFactors = FALSE)
  f <- lapply(seq_len(nrow(grid)), function(i) {
    g <- grid$group[i]; p <- grid$period[i]
    force(g); force(p)
    function(out_list, hyps) calc_phyto_share(out_list, g, p)
  })
  names(f) <- mapply(phyto_share_var, grid$group, grid$period)
  f
})

#' Phytoplankton share observations in AEME format
#'
#' Converts a table of phytoplankton group shares from samples (for example the
#' share of biovolume from cell counts) into AEME observations of the derived
#' share variables in `phyto_share`, at three resolutions, so that they can be
#' compared with a simulation and used as calibration targets (for example in
#' `aemetools`).
#'
#' Samples on the same date (for example from two sites) are averaged first,
#' so each sampling date counts once. Then, for each resolution:
#'
#' * `"day"`: one value per sampling date, for `PHY_<group>_shr`;
#' * `"month"`: the mean over the sampled dates in each month, for
#'   `PHY_<group>_shrm`;
#' * `"season"`: the mean over the sampled dates in each austral season
#'   (summer is December to February, named for the year it ends in), for
#'   `PHY_<group>_shrs`.
#'
#' The model holds its monthly and seasonal values on every day of the period,
#' so any date inside the period matches. Each monthly and seasonal
#' observation is dated on the first sampled date in its period, so that it
#' falls on a day the lake was sampled and lines up with other observations
#' from that day. This matters for tools that pick the model output dates from
#' the observations of the variables a derived variable is calculated from.
#'
#' The `sd` column is the uncertainty of each value, in share units:
#' `sqrt(se^2 + min_sd^2)`, where `se` is the standard error of the mean over
#' the dates in the period (the standard deviation between the dates, divided
#' by the square root of their number). A period with a single date has no
#' standard deviation, so the pooled value of the variable at that resolution
#' is used. `min_sd` is a floor for the noise that the model and the sampling
#' share regardless of how many samples there are. Use it to weight the
#' targets, for example as `1 / sd`.
#'
#' @param data data frame with one row per sample and group.
#' @param date_col,group_col,share_col names of the columns holding the sampling
#'   date (`Date` or `POSIXct`), the group and the share (0 to 1). Groups are
#'   `"cyano"`, `"green"` or `"diatom"`, or the model names `"PHY_cyano"`,
#'   `"PHY_green"` or `"PHY_diatom"`.
#' @param lake_id_col name of a column holding the lake identifier. If `NULL`
#'   (default), every row is for one lake.
#' @param resolution character; any of `"day"`, `"month"` and `"season"`.
#'   Default is all three.
#' @param min_sd numeric; floor on the uncertainty of a share. Default 0.05.
#'
#' @return A data frame in AEME observation format (see [lake_obs_to_aeme()]),
#'   with the columns `Date`, `var_aeme`, `depth` (`NA`, as the variables have
#'   no depth), `value`, `sd`, `lake_id` and `unit`.
#' @seealso [lake_obs_to_aeme()], [add_obs()]
#' @export
#'
#' @examples
#' samples <- data.frame(
#'   date  = as.Date(rep(c("2005-01-20", "2005-02-10", "2005-07-05"), each = 3)),
#'   group = rep(c("cyano", "green", "diatom"), 3),
#'   share = c(0.3, 0.5, 0.2,  0.2, 0.5, 0.3,  0.05, 0.25, 0.7)
#' )
#' obs <- phyto_share_obs(samples)
#' obs
#'
#' \dontrun{
#' # Add to a lake, simulate the shares over the sampled 0 to 8 m, and calibrate
#' # against them (see aemetools::calib_aeme())
#' options(AEME.phyto_share_depth = 8)
#' aeme <- add_obs(aeme, lake = obs)
#' vars <- c("PHY_cyano_shrm", "PHY_green_shrm", "PHY_diatom_shrm")
#' aemetools::calib_aeme(aeme, model = "glm_aed", param = param, path = path,
#'                       vars_sim = vars,
#'                       FUN_list = stats::setNames(rep(list(aemetools::rmse), 3), vars),
#'                       ctrl = ctrl)
#' }
phyto_share_obs <- function(data, date_col = "date", group_col = "group",
                            share_col = "share", lake_id_col = NULL,
                            resolution = c("day", "month", "season"),
                            min_sd = 0.05) {
  resolution <- match.arg(resolution, several.ok = TRUE)
  for (nm in c(date_col, group_col, share_col, lake_id_col)) {
    if (!nm %in% names(data)) {
      cli::cli_abort("Column {.val {nm}} not found in {.arg data}.")
    }
  }
  if (!inherits(data[[date_col]], c("Date", "POSIXct"))) {
    cli::cli_abort("Column {.val {date_col}} must be of class Date or POSIXct.")
  }
  if (!is.numeric(data[[share_col]])) {
    cli::cli_abort("Column {.val {share_col}} must be numeric.")
  }

  grp <- sub("^PHY_", "", as.character(data[[group_col]]))
  bad <- setdiff(unique(grp), names(.phyto_share_groups))
  if (length(bad) > 0) {
    cli::cli_abort(c("Unknown group{?s}: {.val {bad}}.",
                     "i" = "Use {.val {names(.phyto_share_groups)}}."))
  }
  df <- data.frame(
    lake_id = if (is.null(lake_id_col)) "lake_1" else as.character(data[[lake_id_col]]),
    date    = as.Date(data[[date_col]]),
    group   = grp,
    share   = data[[share_col]],
    stringsAsFactors = FALSE
  )
  df <- df[is.finite(df$share), ]

  # one value per lake, date and group
  day <- stats::aggregate(share ~ lake_id + date + group, df, mean)

  period_key <- function(d, res) {
    switch(res,
           day    = format(d, "%Y-%m-%d"),
           month  = format(d, "%Y-%m"),
           season = phyto_season_key(d))
  }

  out <- lapply(resolution, function(res) {
    d <- day
    d$key <- period_key(d$date, res)
    a <- stats::aggregate(share ~ lake_id + group + key, d,
                          function(x) c(mean = mean(x), n = length(x),
                                        s = if (length(x) > 1) stats::sd(x) else NA_real_))
    a <- do.call(data.frame, a)
    names(a) <- sub("^share\\.", "", names(a))
    # first sampled date of each lake and period
    first <- stats::aggregate(date ~ lake_id + key, d, min)
    a <- merge(a, first, by = c("lake_id", "key"), sort = FALSE)
    pooled <- tapply(a$s^2, a$group, function(v) {
      v <- v[is.finite(v)]
      if (length(v) == 0) 0 else sqrt(mean(v))
    })
    s <- ifelse(is.finite(a$s), a$s, pooled[a$group])
    data.frame(lake_id = a$lake_id,
               Date    = a$date,
               var     = unname(mapply(phyto_share_var, a$group, MoreArgs = list(period = res))),
               depth   = NA_real_,
               value   = a$mean,
               sd      = sqrt((s / sqrt(a$n))^2 + min_sd^2),
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out)
  out <- out[order(out$var, out$Date), ]

  var_map <- data.frame(var_aeme = unique(out$var), name = unique(out$var),
                        unit = "1", stringsAsFactors = FALSE)
  lake_obs_to_aeme(data = out,
                   datetime_col_name = "Date",
                   lake_id_col = "lake_id",
                   depth_col_name = "depth",
                   var_col_name = "var",
                   value_col_name = "value",
                   sd_col_name = "sd",
                   var_map = var_map)
}
