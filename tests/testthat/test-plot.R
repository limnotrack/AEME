test_that("plotting model met tile", {
  aeme_file <- system.file("extdata/aeme.rds", package = "AEME")
  aeme <- readRDS(aeme_file)
  p1 <- plot_met_tile(aeme = aeme)
  testthat::expect_true(ggplot2::is_ggplot(p1))

  p2 <- plot_met_tile(aeme = aeme, var_aeme = c("MET_tmpair", "MET_pprain"))
  testthat::expect_true(ggplot2::is_ggplot(p2))
  p3 <- plot_met_tile(aeme = aeme, var_aeme = c("MET_pprain"),
                      use_hydro_year = FALSE)
  testthat::expect_true(ggplot2::is_ggplot(p3))

})

test_that("plotting hypsograph", {
  aeme_file <- system.file("extdata/aeme.rds", package = "AEME")
  aeme <- readRDS(aeme_file)
  p1 <- plot_hyps(aeme = aeme)
  testthat::expect_true(ggplot2::is_ggplot(p1))
  p2 <- plot_hyps(aeme = aeme, y = "depth", add_surface = TRUE)
  testthat::expect_true(ggplot2::is_ggplot(p1))
  testthat::expect_error({
    p3 <- plot_hyps(aeme = aeme, y = "elevation", add_surface = TRUE)
  })
  p4 <- plot_hyps(aeme = aeme, y = "depth", add_surface = TRUE,
                  incl_ext_elev = TRUE)
  testthat::expect_true(ggplot2::is_ggplot(p4))
})

test_that("plotting observations", {
  aeme_file <- system.file("extdata/aeme.rds", package = "AEME")
  aeme <- readRDS(aeme_file)
  p1 <- plot_obs(aeme = aeme, var_sim = c("HYD_temp", "LKE_lvlwtr"))
  testthat::expect_true(ggplot2::is_ggplot(p1))
  p2 <- plot_obs(aeme = aeme, var_sim = "LKE_lvlwtr", add_line = TRUE)
  testthat::expect_true(ggplot2::is_ggplot(p2))
  testthat::expect_error({
    p3 <- plot_obs(aeme = aeme, var_sim = "HYD_thmcln")
  })
})

test_that("plotting inflows and outflows", {
  aeme_file <- system.file("extdata/aeme.rds", package = "AEME")
  aeme <- readRDS(aeme_file)
  p1 <- plot_flows(aeme = aeme)
  testthat::expect_true(ggplot2::is_ggplot(p1))
  p2 <- plot_flows(aeme = aeme, flow = "inflow", var_sim = "temp")
  testthat::expect_true(ggplot2::is_ggplot(p2))
  testthat::expect_error({
    p3 <- plot_flows(aeme = aeme, flow = "outflow", var_sim = "HYD_temp")
  })

  # Same checks again on an object that has been run
  aeme <- aeme_run_fixture("physical")$aeme

  p1 <- plot_flows(aeme = aeme)
  testthat::expect_true(ggplot2::is_ggplot(p1))
  p2 <- plot_flows(aeme = aeme, flow = "inflow", var_sim = "temp")
  testthat::expect_true(ggplot2::is_ggplot(p2))
  testthat::expect_error({
    p3 <- plot_flows(aeme = aeme, flow = "outflow", var_sim = "HYD_temp")
  })
})

test_that("plotting model output works", {
  fx <- aeme_run_fixture("bgc")
  aeme <- fx$aeme
  model <- fx$model

  # Input/structure plots (don't depend on model output)
  plake <- plot(aeme, "lake")
  testthat::expect_true(ggplot2::is_ggplot(plake))

  pinput <- plot(aeme, "input")
  testthat::expect_true(ggplot2::is_ggplot(pinput))

  poutf <- plot(aeme, "outflows")
  testthat::expect_true(ggplot2::is_ggplot(poutf))

  pinf <- plot(aeme, "inflows")
  testthat::expect_true(ggplot2::is_ggplot(pinf))

  pwbal <- plot(aeme, "water_balance")
  testthat::expect_true(ggplot2::is_ggplot(pwbal))

  # Plotting before running should error
  aeme_unrun <- aeme
  output(aeme_unrun) <- list()
  testthat::expect_error({
    plot_output(aeme = aeme_unrun, model = model,
                var_sim = "HYD_temp", level = TRUE,
                print_plots = FALSE, var_lims = c(0, 30), ylim = c(0, 16))
  })

  p1 <- plot(aeme, "output")
  testthat::expect_true(ggplot2::is_ggplot(p1))

  p0 <- plot_output(aeme = aeme, var_sim = "temp")
  p0 <- plot_output(aeme = aeme, var_sim = "oxy")

  p1 <- plot_output(aeme = aeme, model = model, var_sim = "HYD_temp",
                    level = TRUE, print_plots = FALSE, point_size = 1,
                    var_lims = c(0, 30), ylim = c(0, 16), facet = FALSE)

  plot_output(aeme = aeme, model = model, var_sim = "HYD_dens")
  plot_output(aeme = aeme, model = model, var_sim = "CHM_oxy", var_lims = c(0, 14))
  plot_output(aeme = aeme, model = model, var_sim = "PHY_tchla")
  plot_output(aeme = aeme, model = model, var_sim = "PHY_cyano")
  plot_output(aeme = aeme, model = model, var_sim = "PHY_green")
  plot_output(aeme = aeme, model = model, var_sim = "NIT_tn")
  plot_output(aeme = aeme, model = model, var_sim = "PHS_tp")
  testthat::expect_true(is.list(p1))
  testthat::expect_true(ggplot2::is_ggplot(p1[[1]]))

  p2 <- plot_output(aeme = aeme, model = model, var_sim = "LKE_evpflx",
                    print_plots = FALSE, cumulative = TRUE, facet = FALSE)
  testthat::expect_true(ggplot2::is_ggplot(p2))

  p3 <- plot_output(aeme = aeme, model = model, var_sim = "LKE_lvlwtr",
                    facet = FALSE)
  testthat::expect_true(ggplot2::is_ggplot(p3))
  p4 <- plot_wlev(aeme = aeme, model = model)
  testthat::expect_true(ggplot2::is_ggplot(p4))

  df <- get_var(aeme = aeme, model = model, var_sim = "HYD_temp")
  testthat::expect_true(is.data.frame(df))
  plist <- plot_var(df = df, facet = FALSE)
  testthat::expect_true(ggplot2::is_ggplot(plist[[1]]))
  p4 <- plot_var(df = df, facet = TRUE)
  testthat::expect_true(ggplot2::is_ggplot(p4))
})

test_that("plotting model summary output works", {
  fx <- aeme_run_fixture("bgc")
  aeme <- fx$aeme
  model <- fx$model
  obs_vars <- list_obs_vars(aeme)
  testthat::expect_true(is.vector(obs_vars))

  get_output_vars(aeme, model)
  aeme_summ <- summary(aeme)

  testthat::expect_s4_class(aeme_summ, "AemeSummary")
  testthat::expect_true(is.data.frame(output(aeme_summ)))
  p1 <- plot(aeme_summ, "HYD_temp")
  testthat::expect_true(ggplot2::is_ggplot(p1))
  p2 <- plot(aeme_summ, "HYD_thmcln")
  testthat::expect_true(ggplot2::is_ggplot(p2))
  # a summary is not an Aeme
  testthat::expect_error(plot_output(aeme = aeme_summ, model = model,
                                     var_sim = "HYD_temp"),
                         class = "aeme_error_aeme_summary")
})

# The observation-removal tests below only change what is *plotted against*,
# not what the models simulate, so they reuse the cached run rather than
# rebuilding and rerunning.
test_that("plotting model output works with no lake observations", {
  fx <- aeme_run_fixture("physical")
  aeme <- fx$aeme
  model <- fx$model

  obs <- observations(aeme)
  obs$lake <- NULL
  observations(aeme) <- obs

  p1 <- plot_output(aeme = aeme, model = model, var_sim = "HYD_temp",
                    level = TRUE, print_plots = FALSE,
                    var_lims = c(0, 30), ylim = c(0, 16))
  testthat::expect_true(ggplot2::is_ggplot(p1))
})

test_that("plotting model output works with no lake & level observations", {
  fx <- aeme_run_fixture("physical")
  aeme <- fx$aeme
  model <- fx$model

  obs <- observations(aeme)
  obs$lake <- NULL
  obs$level <- NULL
  observations(aeme) <- obs

  p1 <- plot_output(aeme = aeme, model = model, var_sim = "HYD_temp",
                    level = TRUE, print_plots = FALSE,
                    var_lims = c(0, 30), ylim = c(0, 16))
  testthat::expect_true(ggplot2::is_ggplot(p1))

  p2 <- plot_wbal(aeme = aeme)
  testthat::expect_true(ggplot2::is_ggplot(p2))

  p3 <- plot_wbal_annual(aeme = aeme)
  testthat::expect_true(ggplot2::is_ggplot(p3))
})

test_that("plotting model residuals for 2d and 1d variables", {
  fx <- aeme_run_fixture("physical")
  aeme <- fx$aeme
  model <- fx$model

  p1 <- plot_resid(aeme = aeme, model = model, var_sim = "HYD_temp")
  testthat::expect_true(ggplot2::is_ggplot(p1))

  p2 <- plot_resid(aeme = aeme, model = model, var_sim = "HYD_thmcln")
  testthat::expect_true(ggplot2::is_ggplot(p2))
})

test_that("plotting phytoplankton model output works", {
  fx <- aeme_run_fixture("bgc")
  aeme <- fx$aeme
  model <- fx$model

  p1 <- plot_ts(aeme = aeme, model = model, var_sim = "HYD_temp", obs_size = 1)
  testthat::expect_true(ggplot2::is_ggplot(p1))
  p1 <- plot_ts(aeme = aeme, model = model, var_sim = "HYD_temp",
                depth_range = c(0, 1))
  testthat::expect_true(ggplot2::is_ggplot(p1))

  p2 <- plot_phytos(aeme = aeme, model = model)
  testthat::expect_true(ggplot2::is_ggplot(p2))

  p3 <- plot_nit(aeme = aeme, model = model)
  testthat::expect_true(ggplot2::is_ggplot(p3))

  p4 <- plot_phs(aeme = aeme, model = model)
  testthat::expect_true(ggplot2::is_ggplot(p4))
})

test_that("plotting water balance components", {
  aeme_file <- system.file("extdata/aeme.rds", package = "AEME")
  aeme <- readRDS(aeme_file)
  aeme <- aeme |> 
    set_time(stop = "2022-06-30")
  path <- tempdir()
  model_controls <- get_model_controls(use_bgc = TRUE)
  model_controls <- model_controls |>
    dplyr::mutate(simulate = dplyr::case_when(
      var_aeme == "ZOO_zoo1" ~ TRUE,
      .default = simulate
    ))
  model <- c("glm_aed")
  model <- filter_platform_models(model)
  aeme <- build_aeme(path = path, aeme = aeme, model = model,
                     model_controls = model_controls,
                     ext_elev = 5, use_bgc = FALSE)
  
  wbal <- get_wbal_components(aeme = aeme)
  testthat::expect_true(is.list(wbal))
  p <- plot_wbal_comp(aeme = aeme)
  testthat::expect_true(ggplot2::is_ggplot(p))
  
  p1 <- plot_est_wbal(aeme = aeme, model = model, time_axis = "month")
  testthat::expect_true(ggplot2::is_ggplot(p1))
  
  p2 <- plot_weir_calibration(aeme = aeme)
  testthat::expect_true(ggplot2::is_ggplot(p2))
  
  # Run models
  aeme <- run_aeme(aeme = aeme, model = model, path = path,
                   parallel = TRUE, ncore = getOption("ncore"))
  
  wbal <- get_wbal_components(aeme = aeme)
  testthat::expect_true(is.list(wbal))
  p <- plot_wbal_comp(aeme = aeme)
  testthat::expect_true(ggplot2::is_ggplot(p))
  
  p <- plot_wbal_summaries(aeme = aeme)
  testthat::expect_true(ggplot2::is_ggplot(p))
  
  # remove inflows & outflows
  aeme <- aeme |> 
    remove_inflow(all = TRUE) |> 
    remove_outflow(all = TRUE)
  
  p1 <- plot_est_wbal(aeme = aeme, model = model, time_axis = "month")
  testthat::expect_true(ggplot2::is_ggplot(p1))
  
  p2 <- plot_weir_calibration(aeme = aeme)
  testthat::expect_true(ggplot2::is_ggplot(p2))
  
  
})
