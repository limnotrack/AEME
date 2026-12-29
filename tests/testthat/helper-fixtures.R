# Session-cached model-run fixtures
#
# Many tests only need *some* finished model output to exercise plotting,
# summarising or reading code, but each used to copy the example lake, build
# and run the models itself. `aeme_run_fixture()` builds and runs each shared
# configuration once per test session and hands every caller a copy of the
# resulting Aeme object (S4 objects have value semantics, so tests can modify
# their copy freely without affecting the cache).
#
# Use a fixture when a test needs the output of a *default-ish* run. Tests that
# vary the build/run configuration itself (time, parameters, inflows, ...)
# should keep building their own object.
#
# Available fixtures (models are filtered to those runnable on this platform):
#   "physical" - glm_aed + gotm_wet, no biogeochemistry, simulating the default
#                physical variables plus HYD_thmcln.
#   "bgc"      - glm_aed + gotm_wet, with biogeochemistry, additionally
#                simulating HYD_thmcln, phytoplankton, oxygen, N, P, zooplankton
#                and TLI.

.fixture_cache <- new.env(parent = emptyenv())

.fixture_spec <- list(
  physical = list(
    use_bgc = FALSE,
    vars_sim = c("HYD_temp", "HYD_thmcln")
  ),
  bgc = list(
    use_bgc = TRUE,
    vars_sim = c("HYD_temp", "HYD_thmcln", "PHY_tchla", "PHY_cyano",
                 "PHY_green", "CHM_oxy", "NIT_tn", "PHS_tp", "ZOO_zoo1",
                 "LKE_tli3")
  )
)

#' Build and run a shared model configuration once per session
#'
#' @param name Fixture name; one of `names(.fixture_spec)`.
#' @param model Models to run. Reduced to those runnable on this platform.
#'
#' @return A list with `aeme` (an `Aeme` object with output loaded; a copy of
#'   the cached object) and `model` (the models actually run). Skips the
#'   calling test if no requested model can run on this platform.
aeme_run_fixture <- function(name = c("physical", "bgc"),
                             model = c("glm_aed", "gotm_wet")) {
  name <- match.arg(name)
  model <- filter_platform_models(model)
  if ("glm_aed" %in% model) skip_if_no_glm()
  if (length(model) == 0L) {
    testthat::skip("No requested model can run on this platform")
  }
  key <- paste(name, paste(model, collapse = "+"), sep = ":")

  if (is.null(.fixture_cache[[key]])) {
    spec <- .fixture_spec[[name]]
    path <- file.path(tempdir(), paste0("fixture_", gsub("[^a-z_]", "_", key)))
    dir.create(path, showWarnings = FALSE, recursive = TRUE)
    aeme <- yaml_to_aeme(
      path = system.file("extdata/lake/", package = "AEME"), "aeme.yaml"
    )
    model_controls <- get_model_controls(use_bgc = spec$use_bgc) |>
      set_vars_sim(spec$vars_sim)
    aeme <- build_aeme(path = path, aeme = aeme, model = model,
                       model_controls = model_controls, ext_elev = 5,
                       use_bgc = spec$use_bgc)
    aeme <- run_aeme(aeme = aeme, model = model, verbose = FALSE, path = path,
                     model_controls = model_controls,
                     parallel = length(model) > 1L,
                     ncore = getOption("ncore"))
    # run_aeme() only warns when a model run fails, which would let every test
    # using the fixture pass vacuously on empty output. Only hand out models
    # that actually produced output, and skip if none did.
    out <- output(aeme)[["ens_001"]]
    ok <- vapply(model, function(m) length(out[[m]]) > 0L, logical(1))
    if (any(ok) && !all(ok)) {
      message("Fixture '", name, "': no output from ",
              paste(model[!ok], collapse = ", "), "; continuing without it.")
    }
    # Cached even when empty so a failing fixture isn't rerun by every test
    .fixture_cache[[key]] <- list(aeme = aeme, model = model[ok])
  }
  fx <- .fixture_cache[[key]]
  if (length(fx$model) == 0L) {
    testthat::skip(paste0("Fixture '", name, "': no model produced output"))
  }
  fx
}
