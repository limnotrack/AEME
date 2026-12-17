phyto_test_out <- function() {
  d <- seq(as.Date("2020-11-15"), as.Date("2021-03-15"), by = "day")
  n <- length(d)
  depths <- matrix(rep(c(0.5, 4, 12), n), nrow = 3)
  # one value per layer and day; the deepest layer (12 m) differs so the
  # layer selection can be tested
  grp <- function(top, deep) {
    matrix(rbind(rep(top, n), rep(top, n), rep(deep, n)), nrow = 3)
  }
  list(
    Date = d,
    LKE_depths = depths,
    HYD_epidep = rep(5, n),
    PHY_cyano  = grp(2, 50),
    PHY_green  = grp(6, 10),
    PHY_diatom = grp(2, 10)
  )
}

test_that("daily phytoplankton shares sum to one and use the epilimnion", {
  out <- phyto_test_out()
  shr <- vapply(c("cyano", "green", "diatom"),
                function(g) calc_phyto_share(out, g, "day"), numeric(length(out$Date)))
  expect_equal(unname(rowSums(shr)), rep(1, length(out$Date)))
  # epilimnion (0 to 5 m) holds layers 1 and 2 only: 2 / 6 / 2 -> 0.2 / 0.6 / 0.2
  expect_equal(unname(shr[1, ]), c(0.2, 0.6, 0.2))
})

test_that("AEME.phyto_share_depth selects a fixed surface layer", {
  out <- phyto_test_out()
  withr::local_options(AEME.phyto_share_depth = 20)
  # all three layers: cyano (2 + 2 + 50), green (6 + 6 + 10), diatom (2 + 2 + 10)
  expect_equal(calc_phyto_share(out, "cyano", "day")[1], (2 + 2 + 50) / (54 + 22 + 14))
  # HYD_epidep is not needed when a depth is set
  out$HYD_epidep <- NULL
  expect_false(is.null(calc_phyto_share(out, "cyano", "day")))
})

test_that("monthly and seasonal shares are ratios of sums held over the period", {
  out <- phyto_test_out()
  n <- length(out$Date)
  # cyano doubles from 1 January: ratio of sums is not the mean of daily shares
  jan <- as.integer(format(out$Date, "%m")) == 1L
  out$PHY_cyano[1:2, jan] <- 4
  mon <- calc_phyto_share(out, "cyano", "month")
  ym  <- format(out$Date, "%Y-%m")
  expect_equal(length(unique(mon[ym == "2021-01"])), 1)
  expect_equal(mon[ym == "2021-01"][1], 4 / (4 + 6 + 2))
  expect_equal(mon[ym == "2020-11"][1], 2 / (2 + 6 + 2))
  # the three groups add to one in every month
  tot <- Reduce(`+`, lapply(c("cyano", "green", "diatom"), function(g) calc_phyto_share(out, g, "month")))
  expect_equal(tot, rep(1, n))

  # December belongs to the summer that ends in the next year: Dec 2020 to
  # Feb 2021 is one season, and March 2021 is the next
  sea <- calc_phyto_share(out, "cyano", "season")
  summer <- out$Date >= as.Date("2020-12-01") & out$Date < as.Date("2021-03-01")
  expect_equal(length(unique(sea[summer])), 1)
  # the ratio of sums over Dec to Feb (Jan doubled) differs from March
  expect_false(isTRUE(all.equal(sea[summer][1], sea[out$Date == as.Date("2021-03-15")])))
  # November 2020 is spring (SON 2020), a different season from December
  expect_false(isTRUE(all.equal(sea[ym == "2020-11"][1], sea[ym == "2020-12"][1])))
})

test_that("season keys follow the austral seasons", {
  expect_equal(phyto_season_key(as.Date(c("2020-12-01", "2021-01-15", "2021-02-28",
                                         "2021-03-01", "2021-06-30", "2021-09-01"))),
               c("2021-DJF", "2021-DJF", "2021-DJF", "2021-MAM", "2021-JJA", "2021-SON"))
})

test_that("a missing group or depth information gives NULL, a zero total gives NA", {
  out <- phyto_test_out()
  out$PHY_diatom <- NULL
  expect_false(is.null(calc_phyto_share(out, "cyano", "day")))
  expect_null(calc_phyto_share(out, "diatom", "day"))
  out2 <- phyto_test_out()
  out2$LKE_depths <- NULL
  expect_null(calc_phyto_share(out2, "cyano", "day"))
  out3 <- phyto_test_out()
  for (v in c("PHY_cyano", "PHY_green", "PHY_diatom")) out3[[v]][] <- 0
  expect_true(all(is.na(calc_phyto_share(out3, "cyano", "day"))))
  expect_true(all(is.na(calc_phyto_share(out3, "cyano", "month"))))
})

test_that("share variables are registered and defined in key_naming", {
  vars <- names(.phyto_share_calcs)
  expect_length(vars, 9)
  expect_true(all(vars %in% names(.deriv_registry)))
  expect_true(all(vars %in% names(.deriv_deps)))
  data("key_naming", package = "AEME", envir = environment())
  kn <- key_naming[key_naming$var_aeme %in% vars, ]
  expect_equal(nrow(kn), 9)
  expect_true(all(kn$derived))
  expect_true(all(kn$units == "1"))
  # nothing else is matched by the existing group names
  expect_equal(check_aeme_vars("PHY_cyano"), "PHY_cyano")
})

test_that("shares come out of add_deriv_output()", {
  skip_if_not_installed("rLakeAnalyzer")
  out <- phyto_test_out()
  n <- length(out$Date)
  out$HYD_temp <- matrix(rep(c(20, 18, 10), n), nrow = 3)
  out$CHM_salt <- matrix(0, nrow = 3, ncol = n)
  hyps <- data.frame(elev = c(300, 295, 280), area = c(1e6, 5e5, 1e5))
  res <- add_deriv_output(out_list = out, hyps = hyps,
                          vars_sim = c("PHY_cyano_shr", "PHY_cyano_shrm", "PHY_diatom_shrs"))
  expect_true(all(c("PHY_cyano_shr", "PHY_cyano_shrm", "PHY_diatom_shrs") %in% names(res)))
  expect_length(res$PHY_cyano_shr, n)
  expect_equal(res$PHY_cyano_shr[1], 0.2)
})

test_that("phyto_share_obs builds AEME observations at three resolutions", {
  samples <- data.frame(
    date  = as.Date(rep(c("2005-01-20", "2005-01-20", "2005-02-10", "2005-07-05"), each = 3)),
    group = rep(c("cyano", "green", "diatom"), 4),
    share = c(0.3, 0.5, 0.2,  0.1, 0.5, 0.4,  0.2, 0.5, 0.3,  0.05, 0.25, 0.7)
  )
  obs <- phyto_share_obs(samples, min_sd = 0.05)
  expect_s3_class(obs, "data.frame")
  expect_true(all(c("Date", "var_aeme", "depth", "value", "sd") %in% names(obs)))
  expect_true(all(is.na(obs$depth)))
  expect_setequal(unique(obs$var_aeme), names(.phyto_share_calcs))

  # the two samples on 20 January are averaged first
  daily <- obs[obs$var_aeme == "PHY_cyano_shr", ]
  expect_equal(nrow(daily), 3)
  expect_equal(daily$value[as.Date(daily$Date) == as.Date("2005-01-20")], 0.2)

  # monthly values are dated on the first sampled date of the month
  mon <- obs[obs$var_aeme == "PHY_cyano_shrm", ]
  expect_equal(sort(as.Date(mon$Date)), as.Date(c("2005-01-20", "2005-02-10", "2005-07-05")))

  # summer 2005 (Dec 2004 to Feb 2005) averages the sampled dates in January
  # and February and is dated on the first of them
  sea <- obs[obs$var_aeme == "PHY_cyano_shrs", ]
  expect_equal(sort(as.Date(sea$Date)), as.Date(c("2005-01-20", "2005-07-05")))
  expect_equal(sea$value[as.Date(sea$Date) == as.Date("2005-01-20")], mean(c(0.2, 0.2)))

  # shares of the three groups on a date add to one
  one <- obs[obs$var_aeme %in% c("PHY_cyano_shr", "PHY_green_shr", "PHY_diatom_shr") &
               as.Date(obs$Date) == as.Date("2005-07-05"), ]
  expect_equal(sum(one$value), 1)

  # uncertainty is never below the floor, and a single date has a pooled value
  expect_true(all(obs$sd >= 0.05 - 1e-12))
  expect_true(all(is.finite(obs$sd)))
})

test_that("phyto_share_obs accepts model names and rejects unknown groups", {
  s <- data.frame(date = as.Date("2005-01-20"), group = c("PHY_cyano", "PHY_green", "PHY_diatom"),
                  share = c(0.2, 0.5, 0.3))
  expect_no_error(phyto_share_obs(s, resolution = "day"))
  s$group[1] <- "dinoflagellates"
  expect_error(phyto_share_obs(s), "Unknown group")
  expect_error(phyto_share_obs(s, date_col = "when"), "not found")
})
