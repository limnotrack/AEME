#' Resolve Variable Dependencies
#' 
#' This function resolves the dependencies of a set of simulation variables 
#' based on predefined derivation dependencies.
#' It ensures that all necessary variables are included and orders them such 
#' that hydrological variables (`HYD_*`) are processed first.
#' @param vars_sim A character vector of variable names to simulate.
#' @param deps A named list where each name corresponds to a variable and its 
#' value is a character vector of variables it depends on.
#' @returns A character vector of resolved variable names, including 
#' dependencies, ordered with hydrological variables first.
#' @noRd
resolve_dependencies <- function(vars_sim, deps = .deriv_deps) {
  
  # Depth-first post-order: every variable is placed after its dependencies
  # (so e.g. LKE_tli4 is computed after RAD_secchi), keeping the requested
  # order otherwise.
  resolved <- character(0)
  visit <- function(v) {
    if (v %in% resolved) return(invisible())
    for (d in deps[[v]]) visit(d)
    resolved <<- c(resolved, v)
  }
  for (v in vars_sim) visit(v)
  
  # ---- enforce ordering: HYD_* comes first ----
  is_hyd <- grepl("^HYD_", resolved)
  resolved <- c(resolved[is_hyd], resolved[!is_hyd])
  
  return(resolved)
}
