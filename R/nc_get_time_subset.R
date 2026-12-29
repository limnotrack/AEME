#' Read a netCDF variable at selected time steps only
#'
#' A drop-in for `ncdf4::ncvar_get(nc, v)` followed by a subset along the
#' time axis, that never holds the whole variable in memory. The requested
#' steps are read in blocks of at most `chunk` consecutive time steps (using
#' `start`/`count`), only the requested steps of each block are kept, and the
#' pieces are joined. Peak memory is one block plus the result, rather than
#' the full `(z, time)` array plus the result.
#'
#' The returned array has the same dimensions, in the same order, as
#' `ncvar_get()` would give (length-1 dimensions dropped), with the time axis
#' reduced to `length(date_index)` entries in the order of `date_index`.
#'
#' @param nc open ncdf4 object.
#' @param v character; netCDF variable name.
#' @param date_index integer; time positions to keep (may be unsorted or
#'   repeat). Must lie within the file's time dimension.
#' @param chunk integer; the most consecutive time steps read in one block.
#' @return numeric vector, matrix or array.
#' @noRd
.nc_get_time_subset <- function(nc, v, date_index, chunk = 365L) {
  dims <- nc$var[[v]]$dim
  if (length(dims) == 0) {
    # A variable sharing its name with a dimension (GLM's layer heights `z`)
    # is not listed in `nc$var`; it is laid out as (lon, lat, z, time).
    want <- c("lon", "lat", v, "time")
    if (all(want %in% names(nc$dim))) dims <- nc$dim[want]
  }
  dim_names <- vapply(dims, \(d) d$name, character(1))
  dim_len <- vapply(dims, \(d) as.numeric(d$len), numeric(1))
  tp <- which(dim_names == "time")

  # No usable time axis, or a single time step: read it whole and, if its
  # last axis is time, subset that axis in memory.
  if (length(tp) != 1 || dim_len[tp] <= 1) {
    out <- ncdf4::ncvar_get(nc, v)
    nt <- nc$dim[["time"]]$len
    d <- dim(out)
    if (is.null(d) && length(out) == nt) {
      out <- out[date_index]
    } else if (!is.null(d) && d[length(d)] == nt) {
      idx <- rep(list(quote(expr = )), length(d))
      idx[[length(d)]] <- date_index
      out <- do.call(`[`, c(list(out), idx, list(drop = FALSE)))
    }
    return(out)
  }

  u <- sort(unique(as.integer(date_index)))
  # Greedy blocks: a block spans at most `chunk` time steps.
  blk <- integer(length(u))
  b <- 1L
  b0 <- u[1]
  for (i in seq_along(u)) {
    if (u[i] - b0 >= chunk) {
      b <- b + 1L
      b0 <- u[i]
    }
    blk[i] <- b
  }

  # Position of the time axis once ncvar_get() has dropped length-1 dims.
  keep_dim <- dim_len > 1
  tpd <- sum(keep_dim[seq_len(tp)])

  pieces <- lapply(split(u, blk), \(ix) {
    start <- rep(1L, length(dims))
    count <- as.integer(dim_len)
    start[tp] <- min(ix)
    count[tp] <- max(ix) - min(ix) + 1L
    x <- ncdf4::ncvar_get(nc, v, start = start, count = count)
    sel <- ix - min(ix) + 1L
    if (count[tp] == 1L && sum(keep_dim) > 1L) {
      # ncvar_get() also drops a time axis of length 1: put it back so the
      # block is indexed like every other.
      d0 <- if (is.null(dim(x))) length(x) else dim(x)
      if (tpd > 1L) {
        dim(x) <- append(d0, 1L, after = tpd - 1L)
      } else {
        dim(x) <- c(1L, d0)
      }
    }
    d <- dim(x)
    if (is.null(d) || length(d) == 1L) return(as.vector(x)[sel])
    idx <- rep(list(quote(expr = )), length(d))
    idx[[tpd]] <- sel
    do.call(`[`, c(list(x), idx, list(drop = FALSE)))
  })

  # Join the blocks along the time axis.
  first <- pieces[[1]]
  if (is.null(dim(first))) {
    res <- unlist(pieces, use.names = FALSE)
  } else {
    d <- dim(first)
    d[tpd] <- length(u)
    res <- array(NA_real_, dim = d)
    pos <- 0L
    for (p in pieces) {
      n <- dim(p)[tpd]
      idx <- rep(list(quote(expr = )), length(d))
      idx[[tpd]] <- pos + seq_len(n)
      res <- do.call(`[<-`, c(list(res), idx, list(value = p)))
      pos <- pos + n
    }
  }

  # Back to the order (and any repeats) the caller asked for.
  m <- match(as.integer(date_index), u)
  if (!identical(m, seq_along(u))) {
    if (is.null(dim(res))) {
      res <- res[m]
    } else {
      idx <- rep(list(quote(expr = )), length(dim(res)))
      idx[[tpd]] <- m
      res <- do.call(`[`, c(list(res), idx, list(drop = FALSE)))
    }
  }
  res
}
