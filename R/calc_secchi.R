#' Secchi depth coefficient
#'
#' The product of the vertical light attenuation coefficient (Kd, 1/m) and the
#' Secchi depth (m) is approximately constant. The default of 1.7 is the
#' Poole & Atkins (1929) value, also used by [suggest_kw_regime()]. Override it
#' for a lake with `options(AEME.secchi_coef = 1.4)`.
#'
#' @returns numeric(1)
#' @noRd
secchi_coef <- function() {
  coef <- getOption("AEME.secchi_coef", 1.7)
  if (!is.numeric(coef) || length(coef) != 1 || !is.finite(coef) || coef <= 0) {
    cli::cli_abort("Option {.code AEME.secchi_coef} must be a positive number.")
  }
  coef
}

#' Secchi depth from the light extinction output
#'
#' Converts model light output to Secchi depth, `secchi_coef() / Kd`, so the
#' simulated variable is directly comparable to observed `RAD_secchi`.
#'
#' Kd is taken from, in order of preference:
#' 1. `LKE_efold` (GLM, GOTM): the depth at which the shortwave profile falls
#'    to 1/e of the surface value, so Kd = 1 / efold. This reflects the light
#'    actually modelled, including any bgc-driven extinction.
#' 2. `RAD_extc` (DYRESM, Simstrat, GLM): the model's extinction coefficient.
#'    A layered coefficient is integrated downward until the optical depth
#'    reaches `secchi_coef()`, which equals `secchi_coef() / Kd` when Kd is
#'    uniform.
#'
#' The result is capped at the lake depth (a Secchi disc cannot be seen below
#' the bottom) when `LKE_lvlwtr` is available.
#' @noRd
calc_RAD_secchi <- function(out_list, hyps) {
  coef <- secchi_coef()
  efold <- out_list[["LKE_efold"]]
  extc <- out_list[["RAD_extc"]]
  
  secchi <- NULL
  if (!is.null(efold) && any(is.finite(efold) & efold > 0)) {
    efold <- as.vector(efold)
    efold[!is.finite(efold) | efold <= 0] <- NA_real_
    secchi <- coef * efold
  } else if (!is.null(extc)) {
    depths <- out_list[["LKE_depths"]]
    if (is.null(depths)) return(NULL)
    if (is.null(dim(extc))) {
      # One Kd per time step
      kd <- as.vector(extc)
      kd[!is.finite(kd) | kd <= 0] <- NA_real_
      secchi <- coef / kd
    } else {
      secchi <- safe_apply(ncol(extc), function(c) {
        d <- depths[, c]
        k <- extc[, c]
        ok <- is.finite(d) & is.finite(k)
        if (sum(ok) < 1) return(NA_real_)
        o <- order(d[ok])
        d <- d[ok][o]
        k <- pmax(k[ok][o], 0)
        # Optical depth at each layer midpoint; the first layer is
        # attenuated from the surface (0 m) to its midpoint.
        tau <- cumsum(k * diff(c(0, d)))
        if (max(tau) <= 0) return(NA_real_)
        if (max(tau) < coef) {
          # Not reached within the water column: extrapolate with the
          # bottom Kd (the cap below limits this to the lake depth)
          return(d[length(d)] + (coef - max(tau)) / max(k[length(k)], 1e-6))
        }
        approx(c(0, tau), c(0, d), xout = coef, ties = "ordered")$y
      })
    }
  }
  if (is.null(secchi)) return(NULL)
  
  level <- out_list[["LKE_lvlwtr"]]
  if (!is.null(level) && length(level) == length(secchi)) {
    secchi <- pmin(secchi, as.vector(level))
  }
  as.vector(secchi)
}
