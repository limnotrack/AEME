make_subset_nc <- function(nt = 50L, nz = 6L) {
  f <- tempfile(fileext = ".nc")
  d_lon <- ncdf4::ncdim_def("lon", "deg", 1)
  d_lat <- ncdf4::ncdim_def("lat", "deg", 1)
  d_z <- ncdf4::ncdim_def("z", "m", seq_len(nz))
  d_t <- ncdf4::ncdim_def("time", "hours since 2020-01-01 00:00:00",
                          seq_len(nt) * 24, unlim = TRUE)
  v_prof <- ncdf4::ncvar_def("temp", "C", list(d_lon, d_lat, d_z, d_t), NA)
  v_ts <- ncdf4::ncvar_def("flux", "W", list(d_lon, d_lat, d_t), NA)
  nc <- ncdf4::nc_create(f, list(v_prof, v_ts))
  prof <- array(seq_len(nz * nt) + 0.5, dim = c(1, 1, nz, nt))
  ts <- seq_len(nt) * 2
  ncdf4::ncvar_put(nc, v_prof, prof)
  ncdf4::ncvar_put(nc, v_ts, ts)
  ncdf4::nc_close(nc)
  list(file = f, prof = matrix(prof, nrow = nz), ts = ts)
}

test_that(".nc_get_time_subset matches a full read followed by a subset", {
  fx <- make_subset_nc()
  nc <- ncdf4::nc_open(fx$file)
  on.exit(ncdf4::nc_close(nc))
  patterns <- list(sparse = c(2, 9, 31, 47), dense = 10:30, single = 5L,
                   all = 1:50, last = 50L, unsorted_repeat = c(40, 3, 3, 12))
  for (chunk in c(365L, 7L, 1L)) {
    for (p in names(patterns)) {
      ix <- patterns[[p]]
      prof <- .nc_get_time_subset(nc, "temp", ix, chunk = chunk)
      expect_equal(unname(prof), fx$prof[, ix, drop = FALSE],
                   ignore_attr = TRUE, info = paste(p, chunk))
      expect_equal(dim(prof), c(nrow(fx$prof), length(ix)),
                   info = paste(p, chunk))
      ts <- .nc_get_time_subset(nc, "flux", ix, chunk = chunk)
      expect_equal(as.vector(ts), fx$ts[ix], info = paste(p, chunk))
    }
  }
})
