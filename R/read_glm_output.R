#' Read GLM netCDF output
#'
#' @inheritParams ncdf4::ncvar_get
#' @param vars_sim Variables to extract in the AEME format e.g. "HYD_temp"
#' @param depths Depths to extract. If NULL, extract all model layer depths. 
#' Defaults to NULL.
#' @param dates Dates to extract. If NULL, extract all dates. Defaults to NULL.
#' @param date_index Date index to extract. If NULL, extract all dates. Defaults
#' to NULL.
#' @param incl_fluxes Logical indicating whether to include flux variables.
#' Defaults to TRUE.
#' @param output_hour Hour of the day to extract (0-23). Defaults to 0.
#' @param file File path to netCDF file. Only used if `nc` is NULL.
#' @param phyto_pars Data frame with phytoplankton parameters from AED.
#' @param load_all logical; also load every other variable present in the
#'   netCDF file, beyond the declared `vars_sim` set. Each such variable is
#'   keyed by its AEME `var_aeme` name if [key_naming] has a translation for
#'   it, or by its raw GLM/netCDF name otherwise. Variables shaped like
#'   GLM's usual `(time)` or `(z, time)` output are loaded the same way as
#'   any declared variable; variables with other dimensions (e.g. `nzones`,
#'   `particle`, `sed_layers`, `lon`, `lat`) are loaded as a
#'   [new_grouped_var()] object instead of being forced into the depth x
#'   time convention. Default `TRUE`.
#' @param raw_output logical; if `TRUE`, return output as close to the raw
#'   netCDF file as possible instead of AEME's standardised format: `(z,
#'   time)` variables are left on GLM's own, time-varying model layer
#'   midpoints (no interpolation onto a common depth grid), variables
#'   requested via `vars_sim` are keyed by their raw GLM/netCDF name (e.g.
#'   `"temp"`) rather than the translated AEME `var_aeme` name (e.g.
#'   `"HYD_temp"`), and no AED unit-conversion factors are applied.
#'   `depths` must not be supplied when `raw_output = TRUE`, since raw
#'   output has no common depth grid to interpolate onto. Default `FALSE`.
#'
#' @param extra_vars character; which of the variables swept up by
#'   `load_all` (those beyond the declared `vars_sim` set -- sediment,
#'   diagnostic and flux output) to read. `NULL` (default) reads all of them.
#'   `"none"` reads none. Otherwise a vector of names -- AEME names from
#'   [glm_extra_vars] (e.g. `"SED_temp"`), raw netCDF names (e.g.
#'   `"sed_temp"`), and/or the group keywords `"sediment"` and `"diag"`
#'   (every variable that would be stored in that sub-list). Variables not
#'   requested are never read from the file, which keeps ensemble output small.
#'   Names that are not in the file give a warning. Ignored if
#'   `load_all = FALSE`.
#' @param sed_layers integer; for variables with a `sed_layers` dimension
#'   (`sed_temp`), keep only these sediment layers (indices, 1 = shallowest).
#'   `NULL` (default) keeps all.
#' @param zone_summary logical; also add a lake-wide series for each requested
#'   sediment-zone variable (name ending `_Z`), the mean over zones weighted by
#'   the time-varying zone area (`zarea`). Stored in `$sediment` as
#'   `<name>_lake` (e.g. `SDF_Fsed_oxy_Z_lake`, or `SED_Fsed_oxy_lake` by AEME
#'   name), in the variable's own per-m2 units. Zones with no area (`NA` in
#'   `zarea`) are ignored. Naming a `_lake` series in `extra_vars` builds just
#'   that series, without `zone_summary = TRUE` (the zone array behind it is
#'   then not kept unless also requested). Default `FALSE`.
#'
#' @returns List with AEME output variables. Also includes `z`, GLM's own
#'   raw layer-height matrix (height of each layer's top boundary above the
#'   lake bottom, per timestep, before conversion to `LKE_depths`) -- unlike
#'   GOTM-WET/Simstrat-AED2, GLM's layer structure genuinely changes over
#'   time, so this is kept alongside the derived depth grid rather than
#'   discarded after use.
#' @export
#'
#' @importFrom ncdf4 ncvar_get ncatt_get
#' @importFrom lubridate hour
#' @importFrom dplyr filter mutate pull

read_glm_output <- function(nc = NULL, vars_sim = NULL, depths = NULL,
                            dates = NULL, date_index = NULL, incl_fluxes = TRUE,
                            output_hour = 0, file, phyto_pars = NULL,
                            load_all = TRUE, raw_output = FALSE,
                            extra_vars = NULL, sed_layers = NULL,
                            zone_summary = FALSE) {

  if (isTRUE(raw_output) && !is.null(depths)) {
    cli::cli_abort("'depths' cannot be supplied when 'raw_output = TRUE' -- raw output uses each timestep's native GLM layer depths.")
  }

  if (is.null(nc)) {
    nc <- open_nc_safe(file, model = "glm_aed")
    on.exit(ncdf4::nc_close(nc))
  }
  out_list <- list()
  # glm DOES NOT output initial profiles
  hours_since  <- ncdf4::ncvar_get(nc, "time")
  if (length(hours_since) == 0) {
    out <- empty_model_output(reason = "Empty time dimension")
    return(out)
  }
  date_start <- as.POSIXct(gsub("hours since ", "",
                                ncdf4::ncatt_get(nc,'time','units')$value),
                           tz = "UTC")
  glm_dates <- as.POSIXct(hours_since * 3600 + date_start, tz = "UTC")
  if (is.null(date_index)) {
    if (!is.null(dates)) {
      date_index <- which(as.Date(glm_dates) %in% as.Date(dates))
      if (length(date_index) == 0) {
        cli::cli_abort("No output for GLM at specified dates")
      }
    } else {
      date_index <- seq_along(glm_dates)
    }
  }
  # `date_index` is usually a positional axis reconstructed by
  # aeme_time_axis() from start/stop/spin_up/output_time_step, not read from
  # this file. If it overshoots the records GLM actually wrote -- e.g. an
  # hourly output_time_step against a run that is still daily, or a `stop`
  # that is not an exact multiple of the output step -- keep the positions
  # that do exist rather than discarding every variable. Only bail when the
  # overlap is empty.
  n_out <- length(glm_dates)
  if (any(date_index < 1 | date_index > n_out)) {
    dropped <- sum(date_index < 1 | date_index > n_out)
    date_index <- date_index[date_index >= 1 & date_index <= n_out]
    if (length(date_index) == 0) {
      cli::cli_alert_warning(
        "date_index does not overlap the {n_out} GLM output record{?s}. Returning empty output."
      )
      return(empty_model_output(
        reason = "date_index does not overlap available GLM output dates"
      ))
    }
    cli::cli_warn(c(
      "!" = "GLM output holds {n_out} record{?s} but {dropped} requested index position{?s} fell outside it -- those step{?s} were dropped.",
      "i" = "Was the GLM run rebuilt and re-run after changing {.field output_time_step}?"
    ))
  }
  dates <- .collapse_output_date(glm_dates[date_index])

  # Extract layer-top heights (above the lake bottom) and blank out the
  # inactive layers. GLM's `z` array is padded above the active layer count
  # (`NS`) with either NC_FILL_DOUBLE or -- worse -- a stale value carried
  # over from an earlier step, so mask by `NS` when it is available and fall
  # back to the fill-value magnitude otherwise.
  # Read only the requested time steps (see .nc_get_time_subset()): `z` is
  # layers x time and, with every GLM variable below, is the bulk of the file.
  mod_layers <- .nc_get_time_subset(nc, "z", date_index)
  if (is.null(dim(mod_layers))) {
    mod_layers <- matrix(mod_layers, nrow = 1L)
  }
  mod_layers[!is.na(mod_layers) & abs(mod_layers) > 1e6] <- NA
  if ("NS" %in% names(nc$var)) {
    ns <- ncdf4::ncvar_get(nc, "NS")[date_index]
    row_mat <- matrix(seq_len(nrow(mod_layers)), nrow = nrow(mod_layers),
                      ncol = ncol(mod_layers))
    ns_mat  <- matrix(ns, nrow = nrow(mod_layers), ncol = ncol(mod_layers),
                      byrow = TRUE)
    mod_layers[!is.na(ns_mat) & row_mat > ns_mat] <- NA
  }
  midpoints <- apply(mod_layers, 2, \(x) {
    x - diff(c(0, x)) / 2
  })

  # GLM writes the `lake_level` variable only on a daily cadence, so on a
  # sub-daily output run it is NA at every non-midnight step. The surface
  # height is the top of the uppermost active layer, i.e. max(z) -- identical
  # to `lake_level` wherever GLM does write it (verified: mean/sd of the
  # difference are 0), and defined at every step.
  lake_level <- apply(mod_layers, 2, \(x) {
    if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
  })
  # Adjust midpoints to be relative to lake level
  Lmat <- matrix(lake_level, nrow = nrow(midpoints), ncol = length(lake_level),
                 byrow = TRUE)
  midpoints <- Lmat - midpoints
  out_list[["LKE_lvlwtr"]] <- lake_level

  if (is.null(depths)) {
    if (isTRUE(raw_output)) {
      # raw mode: report each timestep's own GLM model layer midpoints,
      # rather than interpolating onto a shared standardised grid
      out_depths <- round(midpoints, 2)
    } else {
      max_depth <- max(lake_level, na.rm = TRUE)
      data("model_layer_structure", package = "AEME", envir = environment())
      depth_fraction <- model_layer_structure |>
        dplyr::filter(z < max_depth) |>
        dplyr::mutate(deps = z / max_depth) |>
        dplyr::pull(deps) |>
        matrix(ncol = 1)
      depth_mat <- depth_fraction %*% t(lake_level)
      out_depths <- round(depth_mat, 2)
    }
  } else {
    out_depths <- matrix(rep(depths, length(dates)),
                         nrow = length(depths),
                         ncol = length(dates))
  }
  
  # Extract flux variables
  if (incl_fluxes) {
    # GLM only computes its `daily_*` diagnostics (surface energy fluxes,
    # evaporation, areas, in/out/overflow volumes, surface temp, lake level)
    # once per simulated day and stamps them at the day's closing midnight.
    # On a sub-daily output run every other step is therefore NA. Carry each
    # day's single written value across all of that day's steps so these
    # series are usable; on a daily run `.glm_fill_daily()` is a no-op.
    glm_sel <- glm_dates[date_index]
    fd <- function(v) .glm_fill_daily(v, glm_sel)

    out_list[["LKE_Qe"]] <- fd(ncdf4::ncvar_get(nc, "daily_qe")[date_index])
    out_list[["LKE_Qh"]] <- fd(ncdf4::ncvar_get(nc, "daily_qh")[date_index])
    out_list[["LKE_Qlw"]] <- fd(ncdf4::ncvar_get(nc, "daily_qlw")[date_index])
    out_list[["LKE_Qsw"]] <- fd(ncdf4::ncvar_get(nc, "daily_qsw")[date_index])
    out_list[["LKE_vol"]] <- ncdf4::ncvar_get(nc, "lake_volume")[date_index]
    out_list[["LKE_evpvol"]] <- -fd(ncdf4::ncvar_get(nc, "evaporation")[date_index])
    out_list[["LKE_evpflx"]] <- -ncdf4::ncvar_get(nc, "evap_mass_flux")[date_index]
    out_list[["LKE_A0"]] <- fd(ncdf4::ncvar_get(nc, "surface_area")[date_index])
    out_list[["LKE_evprte"]] <- abs(out_list[["LKE_evpvol"]] /
                                      out_list[["LKE_A0"]])
    out_list[["LKE_inflow"]] <- fd(ncdf4::ncvar_get(nc, "tot_inflow_vol")[date_index]) # / A0
    overflow <- fd(ncdf4::ncvar_get(nc, "overflow_vol")[date_index])
    out_list[["LKE_overflow"]] <- overflow
    tot_outflow <- fd(ncdf4::ncvar_get(nc, "tot_outflow_vol")[date_index])
    out_list[["LKE_outflow"]] <- tot_outflow
    out_list[["LKE_outftot"]] <- tot_outflow + overflow
    out_list[["LKE_precip"]] <- ncdf4::ncvar_get(nc, "precipitation")[date_index]
    out_list[["LKE_pcpvol"]] <- out_list[["LKE_precip"]] * out_list[["LKE_A0"]]
    out_list[["HYD_surft"]] <- fd(ncdf4::ncvar_get(nc, "surface_temp")[date_index])
  }
  
  if ("LKE_photic" %in% vars_sim | "LKE_efold" %in% vars_sim) {
    rad <- .nc_get_time_subset(nc, "radn", date_index)
    rad <- interp_static_grid(var = rad,
                              midpoints = midpoints,
                              out_depths = out_depths)
    
    suppressWarnings({
      out_list[["LKE_efold"]] <- sapply(seq_len(ncol(rad)), \(t) {
        ok <- complete.cases(rad[, t], out_depths[, t])
        if (sum(ok) < 2 || length(unique(rad[ok, t])) < 2) return(NA)
        ref_rad <- (1/exp(1) * max(rad[, t]))
        approx(rad[, t], out_depths[, t], xout = ref_rad)$y
      })
      out_list[["LKE_photic"]] <- sapply(seq_len(ncol(rad)), \(t) {
        ok <- complete.cases(rad[, t], out_depths[, t])
        if (sum(ok) < 2 || length(unique(rad[ok, t])) < 2) return(NA)
        ref_rad <- (0.01 * max(rad[, t]))
        approx(rad[, t], out_depths[, t], xout = ref_rad)$y
      })
    })
    vars_sim <- vars_sim[!vars_sim %in% c("LKE_photic", "LKE_efold")]
  }
  
  out_list <- lapply(out_list, as.vector)
  out_list[["Date"]] <- dates
  # Add depths as a matrix. LKE_depths is always depth-below-surface at
  # each layer's *midpoint* (raw mode: out_depths <- round(midpoints, 2),
  # computed above) -- NOT the raw z boundary-height-above-bottom values,
  # which use a different reference frame, a half-layer offset, and no
  # lake-level adjustment. z (raw boundary heights) is kept separately
  # below for anyone who wants GLM's own native layer definition.
  out_list[["LKE_depths"]] <- out_depths
  out_list[["z"]] <- mod_layers
  
  
  if (!is.null(vars_sim)) {
    model_vars <- get_model_vars(vars_sim = vars_sim, model = "glm_aed")
    model_vars_vec <- get_model_vars(vars_sim = vars_sim, model = "glm_aed", 
                                     as_vector = TRUE)
    
    nc_vars <- names(nc$var)
    vars_chk <- data.frame(
      vars = model_vars_vec,
      present = model_vars_vec %in% nc_vars
      ) |> 
      dplyr::left_join(model_vars, by = c("vars" = "glm_aed")) |> 
      dplyr::rename(conv_factor = conversion_aed)
    
    if (!isTRUE(raw_output) && any(grepl("PHY", model_vars_vec))) {
      phyto_vars <- model_vars_vec[grepl("PHY", model_vars_vec)]
      phyto_vars <- phyto_vars[phyto_vars != "PHY_tchla"]
      phyto_vars <- gsub("PHY_", "", phyto_vars)
      if (!is.null(phyto_pars)) {
        Xcc <- phyto_pars |>
          dplyr::filter(p_name == "Xcc")
        for (pv in phyto_vars) {
          vars_chk$conv_factor[vars_chk$vars == paste0("PHY_", pv)] <- 12.0 / Xcc[[pv]]
        }
      }
    }

    out_vars <- lapply(model_vars_vec, \(v) {
      if(vars_chk$present[vars_chk$vars == v] == FALSE) {
        # cli::cli_alert_warning("Variable {.val {v}} not found in GLM output.
        #                        Returning NULL for this variable.")
        return(NULL)
      }
      # AED unit-conversion factors are an AEME-specific transform, only
      # applied when standardising output -- raw output stays in GLM/AED's
      # own units, matching the netCDF file exactly
      if (isTRUE(raw_output)) {
        conv_factor <- 1
      } else {
        conv_factor <- vars_chk$conv_factor[vars_chk$vars == v]
        if (is.na(conv_factor)) {
          conv_factor <- 1
        }
      }
      if (grepl("_Z$", v)) {
        # sediment-zone variable: same labelled form as the load_all sweep
        # (date-subset, with its zone coordinates), not a bare array
        dim_objs <- Filter(\(d) d$len > 1, nc$var[[v]]$dim)
        return(.read_glm_grouped_var(
          nc = nc, v = v, dim_objs = dim_objs,
          dim_names = vapply(dim_objs, \(d) d$name, character(1)),
          date_index = date_index, dates = dates))
      }
      # Only the requested time steps are read from disk; the result is
      # already subset along time.
      var_out <- .nc_get_time_subset(nc, v, date_index)
      n_dim <- max(1L, length(dim(var_out)))
      if (n_dim == 3) {
        # already subset to date_index
      } else if (n_dim == 2) {
        var <- var_out * conv_factor
        out <- .glm_depth_profile(var = var, midpoints = midpoints,
                                  out_depths = out_depths,
                                  raw_output = raw_output)
        return(out)
      } else if (n_dim == 1) {
        # ncdf4::ncvar_get() can return a single-dimension variable with a
        # length-1 dim attribute still attached (class "array", not a
        # plain vector), which survives `[` indexing -- strip it so
        # downstream code's is.null(dim(x)) checks correctly treat this as
        # an ordinary 1D time series (matches the as.vector() normalisation
        # already applied to the fixed-name flux variables above)
        var_out <- as.vector(var_out * conv_factor)
        return(var_out)
      } else {
        cli::cli_abort(paste("Variable", v, "has unsupported number of dimensions"))
      }
    })

    if (isTRUE(raw_output)) {
      # raw mode: key by the native GLM/netCDF variable name (e.g. "temp")
      # instead of the translated AEME var_aeme name (e.g. "HYD_temp")
      names(out_vars) <- unname(model_vars_vec)
    }

    out_list <- c(out_list, out_vars)
  }

  # ---- Load every remaining variable present in the file ----
  # Variables already handled above (by the fixed-name blocks and, if
  # vars_sim was supplied, the declared/translated loop) are skipped;
  # everything else in the file is loaded too -- keyed by its var_aeme
  # name if key_naming has a translation, otherwise by its raw GLM name.
  if (isTRUE(load_all)) {
    already_extracted <- c("time", "z", "lake_level")
    if (incl_fluxes) {
      already_extracted <- c(
        already_extracted,
        "daily_qe", "daily_qh", "daily_qlw", "daily_qsw", "lake_volume",
        "evaporation", "evap_mass_flux", "surface_area", "tot_inflow_vol",
        "overflow_vol", "tot_outflow_vol", "precipitation", "surface_temp"
      )
    }
    if ("LKE_photic" %in% vars_sim | "LKE_efold" %in% vars_sim) {
      already_extracted <- c(already_extracted, "radn")
    }
    if (!is.null(vars_sim)) {
      already_extracted <- c(already_extracted, model_vars_vec)
    }

    data("key_naming", package = "AEME", envir = environment())
    glm_to_var_aeme <- stats::setNames(key_naming$var_aeme, key_naming$glm_aed)

    nc_vars <- names(nc$var)
    remaining_vars <- setdiff(nc_vars, already_extracted)
    # `<name>_lake` series asked for by name (as opposed to `zone_summary`)
    lake_req <- character()
    if (!is.null(extra_vars)) {
      lake_req <- grep("_lake$", .resolve_glm_extra_vars(extra_vars)$raw,
                       value = TRUE)
      remaining_vars <- .select_glm_extra_vars(nc, remaining_vars, extra_vars,
                                               already_extracted)
    }
    extras <- list(diag = list(), sediment = list())

    for (v in remaining_vars) {
      key <- unname(glm_to_var_aeme[v])
      if (is.na(key) || !nzchar(key)) key <- v
      if (key %in% names(out_list)) next

      # AED unit-conversion factors are an AEME-specific transform, only
      # applied when standardising output -- raw output stays in GLM/AED's
      # own units, matching the netCDF file exactly
      if (isTRUE(raw_output)) {
        conv_factor <- 1
      } else {
        conv_idx <- match(v, key_naming$glm_aed)
        conv_factor <- if (!is.na(conv_idx)) key_naming$conversion_aed[conv_idx] else NA
        if (is.na(conv_factor)) conv_factor <- 1
      }

      # Where the variable ends up: depth/time variables stay flat in
      # out_list; anything with other dimensions (or none) is routed to the
      # "diag"/"sediment" sub-lists, keyed by its raw netCDF name
      grp <- "core"

      result <- tryCatch({
        # ncdf4::ncvar_get() drops length-1 dimensions by default (e.g. a
        # single-column GLM run's degenerate lon/lat), so the array it
        # actually returns won't have those axes even though the file's
        # dimension metadata still lists them for every variable -- match
        # that behaviour here rather than comparing against the raw
        # (pre-squeeze) dimension list
        dim_objs  <- Filter(\(d) d$len > 1, nc$var[[v]]$dim)
        dim_names <- vapply(dim_objs, \(d) d$name, character(1))

        # Guard against accidentally loading a genuinely huge variable in
        # full (e.g. a real particle-tracking run, where `particle` can be
        # declared with length in the millions even though it's unused --
        # length 1 -- in most runs)
        n_elem <- prod(vapply(dim_objs, \(d) d$len, numeric(1)))
        if (length(n_elem) == 0) n_elem <- 1

        if (n_elem > 5e6) {
          cli::cli_warn(c("!" = "Skipping variable {.val {v}}: {n_elem} values ({paste(dim_names, collapse = ' x ')}) is too large to load automatically."))
          NULL
        } else if (setequal(dim_names, "time")) {
          # See the analogous as.vector() fix above -- a single-dimension
          # netCDF variable can come back with a length-1 dim attribute
          # still attached, which survives `[` indexing. Many GLM 1-D
          # diagnostics are written once per day (like the flux block
          # above), so carry each day's value across a sub-daily axis --
          # `.glm_fill_daily()` is a no-op for variables written every step.
          var_out <- .nc_get_time_subset(nc, v, date_index)
          as.vector(.glm_fill_daily(as.vector(var_out), glm_dates[date_index]) *
                      conv_factor)
        } else if (setequal(dim_names, c("z", "time"))) {
          # Subset along time on disk, keeping the file's axis order, then
          # put layers first as before
          var_out <- .nc_get_time_subset(nc, v, date_index)
          if (dim_names[1] != "z") var_out <- t(var_out)
          var <- var_out * conv_factor
          .glm_depth_profile(var = var, midpoints = midpoints,
                             out_depths = out_depths,
                             raw_output = raw_output)
        } else if (length(dim_names) == 0) {
          # Scalar (every dimension has length 1)
          grp <- "diag"
          as.vector(ncdf4::ncvar_get(nc, v)) * conv_factor
        } else {
          grp <- .glm_extra_group(v, dim_names)
          .read_glm_grouped_var(nc = nc, v = v, dim_objs = dim_objs,
                                dim_names = dim_names, date_index = date_index,
                                dates = dates, sed_layers = sed_layers)
        }
      }, error = function(e) {
        cli::cli_warn(c("!" = "Could not read variable {.val {v}} from GLM output: {conditionMessage(e)}"))
        NULL
      })

      if (!is.null(result)) {
        if (grp == "core") {
          out_list[[key]] <- result
        } else {
          extras[[grp]][[v]] <- result
        }
      }
    }
    if (isTRUE(zone_summary) || length(lake_req)) {
      lake <- .glm_zone_summary(nc = nc, zone_vars = extras[["sediment"]],
                                date_index = date_index)
      if (!isTRUE(zone_summary)) lake <- lake[intersect(names(lake), lake_req)]
      # a zone array read only to build a requested `_lake` series is not kept
      if (!isTRUE(zone_summary)) {
        asked <- .resolve_glm_extra_vars(extra_vars)
        if (!length(asked$groups)) {
          drop <- setdiff(sub("_lake$", "", names(lake)), asked$raw)
          extras[["sediment"]][drop] <- NULL
        }
      }
      extras[["sediment"]] <- c(extras[["sediment"]], lake)
    }
    # Sub-lists sit beside the core variables; absent when empty
    for (g in c("diag", "sediment")) {
      if (length(extras[[g]])) out_list[[g]] <- extras[[g]]
    }
  }

  if (isTRUE(raw_output)) {
    # "Date"/"LKE_depths"/"z"/"ok"/"reason" are the output list's own
    # structural keys, not plotted variables -- key_naming does have a real
    # "Date" -> "time" translation (used elsewhere for a genuinely different
    # purpose), so leaving them in this sweep would rename "Date" itself out
    # from under every consumer that expects a stable key
    out_names <- setdiff(names(out_list), c("Date", "LKE_depths", "z", "ok", "reason",
                                            "diag", "sediment"))
    var_names <- get_model_vars(out_names, model = "glm_aed", as_vector = TRUE)
    for (i in seq_along(var_names)) {
      if (!is.na(var_names[i]) && nzchar(var_names[i])) {
        names(out_list)[names(out_list) == names(var_names)[i]] <- var_names[i]
      }
    }
  }
  out_list <- c(out_list, list(ok = TRUE, reason = NULL))

  var_units <- var_long_name <- NULL
  if (isTRUE(raw_output)) {
    raw_vars <- setdiff(names(out_list), c("Date", "LKE_depths", "z", "ok", "reason",
                                           "diag", "sediment"))
    # diag/sediment variables are keyed by their raw netCDF name already
    raw_vars <- c(raw_vars, names(out_list[["diag"]]), names(out_list[["sediment"]]))
    meta <- lapply(raw_vars, \(v) .nc_var_meta(nc, v))
    var_units <- stats::setNames(vapply(meta, `[[`, "", "units"), raw_vars)
    var_long_name <- stats::setNames(vapply(meta, `[[`, "", "long_name"), raw_vars)
  }

  return(.new_aeme_output(out_list, model = "glm_aed", raw = raw_output,
                          var_units = var_units, var_long_name = var_long_name))
}

#' Decide which output sub-list a non-`(time)`/`(z, time)` GLM variable
#' belongs in
#' @param v character; raw netCDF variable name.
#' @param dim_names character; its (non-degenerate) dimension names.
#' @return `"sediment"` for variables on sediment dimensions or with
#'   sediment-style names (`SDF_*`, `*_Z`), otherwise `"diag"`.
#' @noRd
.glm_extra_group <- function(v, dim_names) {
  if (any(dim_names %in% c("nzones", "zone", "sed_layers")) ||
      grepl("^SDF_|_Z$|^sed", v)) {
    "sediment"
  } else {
    "diag"
  }
}

#' Carry GLM's once-per-day diagnostics across a sub-daily output axis
#'
#' GLM writes its `daily_*` variables (and `lake_level` / `surface_temp` /
#' `surface_area`) once per simulated day, stamped at the day's closing
#' midnight, so on a sub-daily run they are `NA` at every other step. This
#' groups each step with the day GLM accounts it to -- the steps at `HH:00`
#' for `HH > 0` plus the following `00:00` -- and fills the whole group with
#' that day's single written value.
#'
#' @param x numeric vector, already subset to `date_index`.
#' @param glm_dates POSIXct/Date vector, the timestamps of `x` (same length).
#' @return `x` with intra-day gaps filled. A no-op when `x` has no `NA` (the
#'   daily-output case) or the lengths disagree.
#' @noRd
.glm_fill_daily <- function(x, glm_dates) {
  if (length(x) != length(glm_dates) || !anyNA(x)) return(x)
  grp <- as.character(as.Date(as.POSIXct(glm_dates, tz = "UTC") - 1,
                              tz = "UTC"))
  agg <- tapply(x, grp, function(v) {
    v <- v[!is.na(v)]
    if (length(v)) v[[length(v)]] else NA_real_
  })
  filled <- as.numeric(agg[grp])
  ifelse(is.na(x), filled, x)
}

#' Return a `(z, time)` variable either interpolated onto a standardised
#' depth grid, or as-is on its native GLM layer midpoints
#' @param var matrix; the variable, already subset to `date_index`.
#' @param midpoints matrix; native GLM layer midpoints (depth below surface).
#' @param out_depths matrix; target depth grid (ignored when
#'   `raw_output = TRUE`, since `var` is already on `midpoints`).
#' @param raw_output logical.
#' @return matrix, interpolated or raw.
#' @noRd
.glm_depth_profile <- function(var, midpoints, out_depths, raw_output) {
  if (isTRUE(raw_output)) {
    var
  } else {
    interp_static_grid(var = var, midpoints = midpoints, out_depths = out_depths)
  }
}

#' Read a GLM-AED output variable with dimensions other than `(time)` or
#' `(z, time)` into a [new_grouped_var()], preserving each dimension's
#' actual coordinate/index values
#' @param nc open ncdf4 object.
#' @param v character; the netCDF variable name.
#' @param dim_objs list; `nc$var[[v]]$dim`.
#' @param dim_names character; names of `dim_objs`, in order.
#' @inheritParams read_glm_output
#' @param dates Date vector; already resolved simulation dates
#'   (`glm_dates[date_index]`), used as the coordinate values for a `"time"`
#'   dimension.
#' @return An `aeme_grouped_var` object.
#' @noRd
.read_glm_grouped_var <- function(nc, v, dim_objs, dim_names, date_index, dates,
                                  sed_layers = NULL) {
  arr <- ncdf4::ncvar_get(nc, v)
  if (is.null(dim(arr)) && length(dim_names) == 1) {
    dim(arr) <- length(arr)
  }

  dim_values <- stats::setNames(
    lapply(dim_objs, \(d) {
      if (d$name == "time") return(dates)
      vals <- d$vals
      if (is.null(vals) || length(vals) != d$len) vals <- seq_len(d$len)
      vals
    }),
    dim_names
  )

  idx_list <- lapply(dim(arr), seq_len)
  time_pos <- which(dim_names == "time")
  if (length(time_pos) == 1) {
    idx_list[[time_pos]] <- date_index
  }
  layer_pos <- which(dim_names == "sed_layers")
  if (!is.null(sed_layers) && length(layer_pos) == 1) {
    keep <- as.integer(sed_layers)
    keep <- keep[keep >= 1 & keep <= dim(arr)[layer_pos]]
    if (length(keep) == 0) {
      cli::cli_abort("{.arg sed_layers} has no valid layer for {.val {v}} ({dim(arr)[layer_pos]} layer{?s}).")
    }
    idx_list[[layer_pos]] <- keep
    dim_values[[layer_pos]] <- dim_values[[layer_pos]][keep]
  }
  if (length(time_pos) == 1 || length(layer_pos) == 1) {
    arr <- do.call(`[`, c(list(arr), idx_list, list(drop = FALSE)))
  }

  new_grouped_var(value = arr, dim_names = dim_names, dim_values = dim_values)
}

#' Restrict the `load_all` sweep to the requested extra variables
#'
#' @param nc open ncdf4 object.
#' @param remaining_vars character; netCDF variables the sweep would read.
#' @param extra_vars character; the user's `extra_vars` (see
#'   [read_glm_output()]).
#' @param already_extracted character; netCDF variables read elsewhere (a
#'   request for one of these is fine and not warned about).
#' @return `remaining_vars`, filtered.
#' @noRd
.select_glm_extra_vars <- function(nc, remaining_vars, extra_vars,
                                   already_extracted = character()) {
  ev <- .resolve_glm_extra_vars(extra_vars)
  if (ev$none) return(character())
  if ("all" %in% ev$groups) return(remaining_vars)

  # `<name>_lake` is derived (zone_summary) from the `_Z` variable itself
  want <- sub("_lake$", "", ev$raw)
  unknown <- setdiff(want, c(names(nc$var), already_extracted))
  if (length(unknown)) {
    cli::cli_warn(c(
      "!" = "Requested {.arg extra_vars} not in the GLM output: {.val {unknown}}.",
      "i" = "See {.code AEME::glm_extra_vars} for the available names."))
  }

  in_group <- rep(FALSE, length(remaining_vars))
  if (length(ev$groups)) {
    grp <- vapply(remaining_vars, \(v) {
      dim_names <- vapply(Filter(\(d) d$len > 1, nc$var[[v]]$dim),
                          \(d) d$name, character(1))
      if (length(dim_names) == 0) return("diag")
      if (setequal(dim_names, "time") || setequal(dim_names, c("z", "time"))) {
        return("core")
      }
      .glm_extra_group(v, dim_names)
    }, character(1))
    in_group <- grp %in% ev$groups
  }
  remaining_vars[remaining_vars %in% want | in_group]
}

#' Area-weighted lake-wide series for each sediment-zone variable
#'
#' @param nc open ncdf4 object.
#' @param zone_vars list; the `sediment` sub-list read so far.
#' @param date_index integer; time indices read.
#' @return named list of numeric vectors (`<name>_lake`), possibly empty.
#' @noRd
.glm_zone_summary <- function(nc, zone_vars, date_index) {
  is_zone <- vapply(names(zone_vars), \(n) {
    x <- zone_vars[[n]]
    grepl("_Z$", n) && inherits(x, "aeme_grouped_var") &&
      identical(x$dim_names, c("nzones", "time"))
  }, logical(1))
  if (!any(is_zone)) return(list())
  if (!"zarea" %in% names(nc$var)) {
    cli::cli_warn(c("!" = "No {.field zarea} in the GLM output: cannot compute {.arg zone_summary}."))
    return(list())
  }
  n_zones <- nrow(zone_vars[[which(is_zone)[1]]]$value)
  w <- ncdf4::ncvar_get(nc, "zarea")
  w <- matrix(w, nrow = n_zones)[, date_index, drop = FALSE]

  out <- lapply(names(zone_vars)[is_zone], \(n) {
    val <- zone_vars[[n]]$value
    ok <- !is.na(val) & !is.na(w)
    num <- colSums(ifelse(ok, val * w, 0))
    den <- colSums(ifelse(ok, w, 0))
    ifelse(den > 0, num / den, NA_real_)
  })
  stats::setNames(out, paste0(names(zone_vars)[is_zone], "_lake"))
}

#' Read GLM lake water level output
#' 
#' @inheritParams read_glm_output
#' @returns Data frame with Date and LKE_lvlwtr columns
#' @export
#' @importFrom ncdf4 ncvar_get ncatt_get
read_glm_wlev <- function(nc = NULL, file) {
  if (is.null(nc)) {
    nc <- open_nc_safe(file, model = "glm_aed")
    on.exit(ncdf4::nc_close(nc))
  }
  hours_since  <- ncdf4::ncvar_get(nc, "time")
  if (length(hours_since) == 0) {
    cli::cli_abort("No time dimension in GLM output")
  }
  date_start <- as.POSIXct(gsub("hours since ", "",
                                ncdf4::ncatt_get(nc,'time','units')$value),
                           tz = "UTC")
  glm_dates <- .collapse_output_date(as.POSIXct(hours_since * 3600 + date_start,
                                                tz = "UTC"))

  # GLM only writes `lake_level` on a daily cadence, so on a sub-daily output
  # run it is NA at every non-midnight step. Reconstruct the surface height
  # from the top of the uppermost active layer (max(z)) -- identical to
  # `lake_level` wherever GLM writes it, and defined at every step.
  lake_level <- ncdf4::ncvar_get(nc, "lake_level")
  if (anyNA(lake_level)) {
    z <- ncdf4::ncvar_get(nc, "z")
    z[!is.na(z) & abs(z) > 1e6] <- NA
    if ("NS" %in% names(nc$var)) {
      ns <- ncdf4::ncvar_get(nc, "NS")
      row_mat <- matrix(seq_len(nrow(z)), nrow = nrow(z), ncol = ncol(z))
      ns_mat  <- matrix(ns, nrow = nrow(z), ncol = ncol(z), byrow = TRUE)
      z[!is.na(ns_mat) & row_mat > ns_mat] <- NA
    }
    zmax <- apply(z, 2, \(x) if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE))
    lake_level <- ifelse(is.na(lake_level), zmax, lake_level)
  }

  out <- data.frame(Date = glm_dates,
                    LKE_lvlwtr = lake_level)
  return(out)
}
