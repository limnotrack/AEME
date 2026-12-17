#' Plot phytoplankton growth and its limitation factors in depth and time
#'
#' Reads GLM-AED output with [read_model_outputs()] and draws, for each
#' phytoplankton group, depth-time contours of gross primary production (GPP),
#' the temperature function (`fT`) and each growth-limitation factor (`fI`
#' light, `fNit` nitrogen, `fPho` phosphorus and, where the group has a silica
#' requirement, `fSil`), plus a map of which factor is the most limiting.
#'
#' In AED, `GPP = R_growth x fT x min(fI, fNit, fPho, fSil)` (with an
#' additional N-fixation term for cyanobacteria), so the factor that is the
#' minimum at a given depth and day is the one limiting growth there; `fT`
#' scales growth on top. Factors near 0 are strongly limiting. AED writes
#' `PHY_<group>_gpp_c` as a negative (uptake) flux; it is plotted as a positive
#' value.
#'
#' The per-factor variables (`PHY_<group>_fI`, `_fNit`, `_fPho`, `_fSil`,
#' `_fT`) are only written by AED when its diagnostic output is switched on
#' (`diag_level = 10`).
#'
#' The model is sampled at the output time step, so `fI` reflects the light
#' at the output time of day (e.g. a midday snapshot), not a daily mean; the
#' daily-mean light limitation is stronger.
#'
#' @param aeme An [Aeme-class] object. Used to locate the GLM-AED output
#'   directory when `lake_dir` is not supplied.
#' @param lake_dir Character. Path to the lake model directory (the folder
#'   containing the `glm_aed` directory). Derived from `aeme` when missing.
#' @param groups Character vector of phytoplankton groups to plot, matching the
#'   `PHY_<group>` variables in the output. Defaults to
#'   `c("cyano", "green", "diatom")`. Groups with no limitation variables in
#'   the output are dropped with a message.
#' @param dates Date vector or `NULL`. Dates to plot; the range of `dates` is
#'   used, with every day in between. `NULL` plots every date in the output.
#' @param out Optional list as returned by [read_model_outputs()] for
#'   `model = "glm_aed"`. Supply to avoid re-reading the output; it must
#'   contain the `PHY_<group>_*` variables. Defaults to `NULL`.
#' @param dz Numeric. Vertical resolution (m) of the regular depth grid the
#'   output is interpolated to. Defaults to `0.5`.
#' @param summary_depth Numeric. Depth (m) of the surface layer used for the
#'   seasonal limitation summary. Defaults to `5`.
#' @param title Character. Plot title. `NULL` (default) gives a title with the
#'   plotted date range.
#' @param file Character or `NULL`. If supplied, the plot is also saved to this
#'   path with [ggplot2::ggsave()].
#' @param width,height Numeric. Size (inches) used when saving to `file`.
#'   `height` defaults to 1.9 inches per row of panels.
#'
#' @return A patchwork object with one column per group and one row per
#'   variable (GPP, `fT`, each limiting factor, most limiting factor); legends
#'   are shared across groups. The summary table --
#'   the percentage of days each factor is the minimum in the top
#'   `summary_depth` metres, by season (DJF, MAM, JJA, SON; southern
#'   hemisphere) -- is attached as `attr(, "summary")`.
#' @seealso [plot_phytos()], [plot_aed_succession()], [read_model_outputs()]
#' @importFrom patchwork wrap_plots plot_annotation plot_spacer
#' @export
#'
#' @examples
#' \dontrun{
#' p <- plot_phyto_limitation(aeme)
#' p
#' attr(p, "summary")
#'
#' # re-use output that is already loaded
#' out <- read_model_outputs(lake_dir = lake_dir, model = "glm_aed")
#' plot_phyto_limitation(lake_dir = lake_dir, out = out,
#'                       dates = as.Date(c("2001-07-01", "2004-06-30")))
#' }
plot_phyto_limitation <- function(aeme, lake_dir,
                                  groups = c("cyano", "green", "diatom"),
                                  dates = NULL, out = NULL, dz = 0.5,
                                  summary_depth = 5, title = NULL,
                                  file = NULL, width = 14, height = NULL) {

  fact_lab <- c(fI = "Light", fNit = "Nitrogen", fPho = "Phosphorus",
                fSil = "Silica")
  # Limiting-factor colours: nitrogen from plot_nit() (ammonium green),
  # phosphorus from plot_phs() (phosphate vermilion); light and silica take
  # Okabe-Ito yellow and the plot_nit() purple, which neither plot uses for a
  # nutrient.
  col_lim <- c(Light = "#F0E442", Nitrogen = "#1b9e77", Phosphorus = "#D55E00",
               Silica = "#7570b3")
  # Group colours as in plot_phytos()
  col_grp <- c(cyano = "#56B4E9", green = "#009E73", crypto = "#CC79A7",
               diatom = "#E69F00")
  seq_col <- c("#d9e8f8", "#9cc4f0", "#4d96e6", "#1b64be", "#0e3d7e")
  group_lab <- c(cyano = "Cyanobacteria", green = "Green algae",
                 diatom = "Diatoms", crypto = "Cryptophytes")

  # ---- 1. Read output -------------------------------------------------------
  if (!is.null(dates)) {
    dates <- seq(min(as.Date(dates)), max(as.Date(dates)), by = "day")
  }
  if (is.null(out)) {
    if (missing(aeme) && missing(lake_dir)) {
      cli::cli_abort("Must provide either {.arg aeme} or {.arg lake_dir}.")
    }
    if (missing(lake_dir)) {
      aeme <- check_aeme(aeme)
      lake_dir <- get_lake_dir(aeme, get_aeme_path(aeme))
    }
    model <- "glm_aed"
    want <- c(outer(paste0("PHY_", groups),
                    c("gpp_c", "fT", names(fact_lab)), paste, sep = "_"))
    read <- function(extra_vars) {
      read_model_outputs(lake_dir = lake_dir, model = model, dates = dates,
                         load_all = TRUE, extra_vars = extra_vars)
    }
    # Reading only what is needed is much lighter; if a requested variable is
    # missing from the file (e.g. no fSil) fall back to reading everything.
    out <- tryCatch(suppressWarnings(read(want)), error = function(e) read(NULL))
  }

  datetime <- as.Date(out[["Date"]])
  depths <- out[["LKE_depths"]]
  if (is.null(datetime) || is.null(depths)) {
    cli::cli_abort("{.arg out} must be the list returned by {.fn read_model_outputs}.")
  }
  keep <- which(!duplicated(datetime))               # one record per day
  if (!is.null(dates)) {
    keep <- keep[datetime[keep] >= min(dates) & datetime[keep] <= max(dates)]
  }
  if (length(keep) == 0) cli::cli_abort("No output within the requested {.arg dates}.")
  dd <- datetime[keep]
  depths <- depths[, keep, drop = FALSE]
  max_z <- max(depths, na.rm = TRUE)
  grid <- seq(dz / 2, ceiling(max_z / dz) * dz, by = dz)

  # layers -> regular depth grid below the surface (NA below the lake bottom)
  to_grid <- function(v) {
    x <- out[[v]]
    if (is.null(x) || !is.matrix(x)) return(NULL)
    x <- x[, keep, drop = FALSE]
    x[!is.na(x) & abs(x) > 1e30] <- NA
    vapply(seq_along(keep), function(j) {
      d <- depths[, j]
      ok <- is.finite(d) & is.finite(x[, j])
      if (sum(ok) < 2) return(rep(NA_real_, length(grid)))
      g <- stats::approx(d[ok], x[ok, j], grid, rule = 2)$y
      g[grid > max(d[is.finite(d)])] <- NA
      g
    }, numeric(length(grid)))
  }
  to_df <- function(m) {
    data.frame(date = rep(dd, each = length(grid)),
               depth = rep(grid, length(dd)), value = as.vector(m))
  }

  # ---- 2. Gather each group's fields ---------------------------------------
  season_of <- c("DJF", "DJF", "MAM", "MAM", "MAM", "JJA", "JJA", "JJA",
                 "SON", "SON", "SON", "DJF")
  dat <- list()
  summ <- list()
  for (g in groups) {
    p <- paste0("PHY_", g)
    gpp <- to_grid(paste0(p, "_gpp_c"))
    fmat <- lapply(names(fact_lab), function(f) to_grid(paste0(p, "_", f)))
    names(fmat) <- names(fact_lab)
    fmat <- fmat[!vapply(fmat, is.null, logical(1))]
    # fSil is 1 throughout for groups with no silica requirement
    if ("fSil" %in% names(fmat) &&
        all(abs(fmat$fSil[is.finite(fmat$fSil)] - 1) < 1e-6)) fmat$fSil <- NULL
    if (length(fmat) == 0 || is.null(gpp)) {
      cli::cli_inform(c("i" = "No limitation output found for {.val {g}}; skipping.",
                        "i" = "AED writes the {.code f*} variables when {.code diag_level = 10}."))
      next
    }
    # most limiting factor: the minimum across factors in each cell
    arr <- simplify2array(fmat)                        # depth x time x factor
    idx <- apply(arr, c(1, 2), function(v)
      if (all(is.finite(v))) which.min(v) else NA_integer_)
    lim <- to_df(idx)
    lim$value <- factor(fact_lab[names(fmat)][lim$value], levels = fact_lab)
    names(lim)[3] <- "lim"

    top <- lim[lim$depth <= summary_depth & !is.na(lim$lim), ]
    if (nrow(top)) {
      top$season <- season_of[as.integer(format(top$date, "%m"))]
      tab <- as.data.frame.matrix(round(100 * prop.table(table(top$season, top$lim), 1)))
      tab[setdiff(fact_lab, names(tab))] <- NA_real_   # factor absent for group
      summ[[g]] <- cbind(group = g, season = rownames(tab), tab[fact_lab],
                         row.names = NULL)
    }
    dat[[g]] <- list(gpp = to_df(-gpp)  # AED writes GPP as negative uptake
                    , fT = to_grid(paste0(p, "_fT")),
                     f = lapply(fmat, to_df), lim = lim)
    if (!is.null(dat[[g]]$fT)) dat[[g]]$fT <- to_df(dat[[g]]$fT)
  }
  if (length(dat) == 0) {
    cli::cli_abort("No phytoplankton limitation variables found for {.val {groups}}.")
  }
  gn <- names(dat)

  # ---- 3. Panels: rows = variables, columns = groups ------------------------
  # GPP: cap the colour scale at the 99.5th percentile so a few extreme cells
  # do not wash out the rest of the field
  gpp_max <- max(vapply(dat, \(d) stats::quantile(d$gpp$value, 0.995, na.rm = TRUE),
                        numeric(1)))
  ft_max <- max(vapply(dat, \(d) if (is.null(d$fT)) 0 else
    max(d$fT$value, na.rm = TRUE), numeric(1)))

  rows <- c("gpp", if (ft_max > 0) "fT",
            names(fact_lab)[names(fact_lab) %in%
                              unlist(lapply(dat, \(d) names(d$f)))],
            "lim")
  row_lab <- c(gpp = "GPP", fT = "fT", fI = "fI (light)", fNit = "fNit (N)",
               fPho = "fPho (P)", fSil = "fSil (silica)", lim = "Most limiting")
  nr <- length(rows)
  ng <- length(gn)
  # one limiting-factor legend, taken from the group in which most factors
  # occur (a key is blank for a factor that never limits in its own panel)
  lim_leg <- which.max(vapply(dat, \(d) nlevels(droplevels(d$lim$lim)), numeric(1)))

  scale_for <- function(r) {
    if (r == "gpp") {
      scale_fill_gradientn(colours = seq_col, na.value = "white",
                           limits = c(0, gpp_max), oob = scales::squish,
                           name = "GPP")
    } else if (r == "fT") {
      scale_fill_gradientn(colours = seq_col, na.value = "white",
                           limits = c(0, ft_max), name = "fT")
    } else if (r == "lim") {
      scale_fill_manual(values = col_lim[fact_lab[names(fact_lab) %in% rows]],
                        drop = FALSE, na.value = "white", na.translate = FALSE,
                        name = "Limiting\nfactor")
    } else {
      scale_fill_gradientn(colours = seq_col, na.value = "white",
                           limits = c(0, 1), name = "f\n(0 = limiting)")
    }
  }
  get_d <- function(d, r) {
    if (r == "gpp") d$gpp else if (r == "fT") d$fT else if (r == "lim") d$lim
    else d$f[[r]]
  }

  panels <- list()
  for (ri in seq_len(nr)) {
    for (gi in seq_len(ng)) {
      r <- rows[ri]
      d <- get_d(dat[[gi]], r)
      if (is.null(d)) { panels[[length(panels) + 1]] <- plot_spacer(); next }
      aes_fill <- if (r == "lim") aes(fill = .data$lim) else aes(fill = .data$value)
      pl <- ggplot(d, aes(.data$date, .data$depth)) +
        geom_raster(aes_fill, na.rm = TRUE) +
        scale_for(r) +
        scale_y_reverse(expand = c(0, 0)) +
        scale_x_date(expand = c(0, 0), date_labels = "%b %Y") +
        labs(x = NULL, y = if (gi == 1) paste0(row_lab[[r]], "\ndepth (m)") else NULL,
             title = if (ri == 1) {
               if (gn[gi] %in% names(group_lab)) group_lab[[gn[gi]]] else gn[gi]
             }) +
        theme_minimal(base_size = 10) +
        theme(panel.grid = element_blank(),
              axis.text = element_text(colour = "#666666"),
              axis.title.y = element_text(colour = "#191919", size = 9),
              plot.title = element_text(
                face = "bold", size = 11,
                colour = if (gn[gi] %in% names(col_grp)) col_grp[[gn[gi]]] else "#191919"),
              legend.key.height = unit(0.45, "cm"),
              legend.key.width = unit(0.35, "cm"),
              legend.title = element_text(size = 9),
              plot.margin = margin(1, 4, 1, 2))
      if (r == "lim" && gi != lim_leg) pl <- pl + guides(fill = "none")
      if (gi > 1) pl <- pl + theme(axis.text.y = element_blank())
      if (ri < nr) pl <- pl + theme(axis.text.x = element_blank())
      panels[[length(panels) + 1]] <- pl
    }
  }

  # ---- 4. Assemble ----------------------------------------------------------
  if (is.null(title)) {
    title <- sprintf("Phytoplankton growth limitation (%s to %s)",
                     format(min(dd)), format(max(dd)))
  }
  fig <- wrap_plots(panels, ncol = ng, byrow = TRUE, guides = "collect") +
    plot_annotation(
      title = title,
      caption = paste("GPP = R_growth x fT x min(fI, fNit, fPho, fSil); GPP in",
                      "mmol C/m3/d (AED's negative uptake sign flipped).",
                      "fI is the light factor at the output time step, not a daily mean."),
      theme = theme(plot.title = element_text(size = 14, colour = "#191919"),
                    plot.caption = element_text(colour = "#666666", size = 8)))

  summ <- if (length(summ)) do.call(rbind, unname(summ)) else NULL
  attr(fig, "summary") <- summ
  if (!is.null(file)) {
    if (is.null(height)) height <- 1.9 * nr
    ggsave(file, fig, width = width, height = height, dpi = 130, bg = "white")
  }
  fig
}
