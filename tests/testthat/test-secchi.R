test_that("calc_RAD_secchi converts e-folding depth to Secchi depth", {
  out <- list(LKE_efold = c(1, 2, NA, 0), LKE_lvlwtr = rep(10, 4))
  expect_equal(calc_RAD_secchi(out, NULL), c(1.7, 3.4, NA, NA))
  withr::local_options(AEME.secchi_coef = 1.4)
  expect_equal(calc_RAD_secchi(out, NULL)[1:2], c(1.4, 2.8))
})

test_that("calc_RAD_secchi is capped at lake depth", {
  out <- list(LKE_efold = 20, LKE_lvlwtr = 5)
  expect_equal(calc_RAD_secchi(out, NULL), 5)
})

test_that("calc_RAD_secchi integrates a layered extinction coefficient", {
  depths <- matrix(c(0.5, 1.5, 2.5, 3.5), ncol = 1)
  # Uniform Kd = 1 => secchi = 1.7 whichever layer order is used
  extc <- matrix(1, nrow = 4, ncol = 1)
  out <- list(RAD_extc = extc, LKE_depths = depths, LKE_lvlwtr = 4)
  expect_equal(calc_RAD_secchi(out, NULL), 1.7, tolerance = 0.2)
  out$RAD_extc <- extc[4:1, , drop = FALSE]
  out$LKE_depths <- depths[4:1, , drop = FALSE]
  expect_equal(calc_RAD_secchi(out, NULL), 1.7, tolerance = 0.2)
  # A scalar Kd per time step
  expect_equal(calc_RAD_secchi(list(RAD_extc = c(0.85, 1.7), LKE_depths = depths), NULL),
               c(2, 1))
  expect_null(calc_RAD_secchi(list(), NULL))
})

test_that("RAD_secchi is a registered derived variable", {
  expect_true("RAD_secchi" %in% names(.deriv_registry))
  expect_true(all(c("LKE_efold", "RAD_extc") %in% get_deriv_inputs("RAD_secchi")))
})

test_that("derived variables are ordered after their dependencies", {
  ord <- resolve_dependencies(c("LKE_tli4", "LKE_tlise"))
  expect_lt(match("RAD_secchi", ord), match("LKE_tli4", ord))
  expect_lt(match("RAD_secchi", ord), match("LKE_tlise", ord))
})
