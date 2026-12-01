# Experimental HiGHS interval implementations.
# Keep the existing highsVal() unchanged in the package.

highs_create_model <- function(mat, dir, rhs, types) {
  n <- ncol(mat)
  lhs <- rhs
  rhs[dir == ">="] <- Inf
  lhs[dir == "<="] <- -Inf
  if (length(types) == 1L) types <- rep(types, n)
  highs::highs_model(Q = NULL, L = numeric(n), lower = rep(0, n),
                     upper = rep(Inf, n), A = mat, lhs = lhs,
                     rhs = rhs, types = types, maximum = FALSE)
}

highs_wrapper_value <- function(solver) {
  solver$solve()
  if (solver$status_message() == "Optimal")
    solver$info()$objective_function_value else NA_real_
}

highs_low_value <- function(solver) {
  highs::hi_solver_run(solver)
  if (highs::hi_solver_status_message(solver) == "Optimal")
    highs::hi_solver_info(solver)$objective_function_value else NA_real_
}

# 2: Wrapper, changed coefficients only; known possible maximum() bug.
highs_val_2 <- function(prob) {
  solver <- highs::highs_solver(prob)
  old_obj <- numeric(highs::hi_model_get_nvars(prob))
  function(max, obj) {
    change <- which(obj != old_obj)
    if (length(change)) {
      solver$L(change, obj[change])
      old_obj[change] <<- obj[change]
    }
    solver$maximum(max)
    highs_wrapper_value(solver)
  }
}

# 3: Wrapper, sign change, changed coefficients only.
highs_val_3 <- function(prob) {
  solver <- highs::highs_solver(prob)
  old_obj <- numeric(highs::hi_model_get_nvars(prob))
  function(max, obj) {
    if (max) obj <- -obj
    change <- which(obj != old_obj)
    if (length(change)) {
      solver$L(change, obj[change])
      old_obj[change] <<- obj[change]
    }
    value <- highs_wrapper_value(solver)
    if (max) -value else value
  }
}

# 4: Reuse model, new solver per bound (sdcTable-style).
highs_val_4 <- function(prob, max, obj) {
  highs::hi_model_set_objective(prob, obj)
  highs::hi_model_set_sense(prob, maximum = max)
  highs_wrapper_value(highs::highs_solver(prob))
}

# 5: Reuse low-level solver; update all coefficients at once.
highs_val_5 <- function(solver, max, obj) {
  highs::hi_solver_set_objective(solver, seq_along(obj) - 1L, obj)
  highs::hi_solver_set_sense(solver, maximum = max)
  highs_low_value(solver)
}

# 6: Wrapper, sign change, update all coefficients; no closure state.
highs_val_6 <- function(solver, max, obj) {
  solver$L(seq_along(obj), if (max) -obj else obj)
  value <- highs_wrapper_value(solver)
  if (max) -value else value
}

# 7: Low-level solver, update coefficients individually.
highs_val_7 <- function(solver, max, obj) {
  for (k in seq_along(obj))
    highs::hi_solver_set_objective(solver, k - 1L, obj[k])
  highs::hi_solver_set_sense(solver, maximum = max)
  highs_low_value(solver)
}

# 8: Two low-level solvers, one for each optimization sense.
highs_val_8 <- function(solvers, max, obj) {
  solver <- solvers[[1L + max]]
  highs::hi_solver_set_objective(solver, seq_along(obj) - 1L, obj)
  highs_low_value(solver)
}

# 9: Low-level solver, clear basis before every solve (LP comparison).
highs_val_9 <- function(solver, max, obj) {
  highs::hi_solver_clear_basis(solver)
  highs_val_5(solver, max, obj)
}

# 10: Wrapper, full objective update, actual sense change (possible bug).
highs_val_10 <- function(solver, max, obj) {
  solver$L(seq_along(obj), obj)
  solver$maximum(max)
  highs_wrapper_value(solver)
}

# Drop-in interval loop after all constraint preparation in ComputeIntervals1.
# PackageVal is the original solver function (highsVal, LpVal, etc.).
# For non-HiGHS solvers the original alternating order is retained.
compute_interval_bounds <- function(a, x, primary3, check, f.con, f.dir,
                                    f.rhs, allInt, PackageVal,
                                    lpPackage = "highs", variant = 1L,
                                    interval_order = c("alternating", "grouped", "reverse"),
                                    verbose = FALSE) {
  interval_order <- match.arg(interval_order)
  stopifnot(length(variant) == 1L, variant %in% 1:10)
  lo <- up <- rep(NA_integer_, ncol(x))
  types <- c("C", "I")[1 + allInt]
  js <- which(check)
  if (lpPackage != "highs") {
    variant <- 1L
    interval_order <- "alternating"
  }
  if (!length(js)) return(list(lo = lo, up = up))
  if (variant != 1L) {
    prob <- highs_create_model(f.con, f.dir, f.rhs, types)
    if (variant == 2L) val <- highs_val_2(prob)
    if (variant == 3L) val <- highs_val_3(prob)
    if (variant %in% c(5L, 7L, 9L)) solver <- highs::hi_new_solver(prob)
    if (variant %in% c(6L, 10L)) solver <- highs::highs_solver(prob)
    if (variant == 8L) {
      solvers <- list(highs::hi_new_solver(prob), highs::hi_new_solver(prob))
      highs::hi_solver_set_sense(solvers[[2L]], TRUE)
    }
  }
  solve_bound <- function(max, obj) {
    if (all(obj == 0)) return(0)
    switch(as.integer(variant),
           PackageVal(max = max, obj = obj, mat = f.con, dir = f.dir,
                      rhs = f.rhs, types = types),
           val(max, obj), val(max, obj), highs_val_4(prob, max, obj),
           highs_val_5(solver, max, obj), highs_val_6(solver, max, obj),
           highs_val_7(solver, max, obj), highs_val_8(solvers, max, obj),
           highs_val_9(solver, max, obj), highs_val_10(solver, max, obj))
  }
  progress <- function(j) {
    if (verbose && j %% max(1, length(primary3) %/% 50) == 0) {
      cat("-")
      flush.console()
    }
  }
  if (interval_order == "alternating") {
    for (j in js) {
      progress(j)
      i <- primary3[j]
      obj <- as.vector(x[!a$yKnown, i])
      lo[i] <- solve_bound(FALSE, obj)
      up[i] <- solve_bound(TRUE, obj)
    }
  } else {
    for (max in c(FALSE, TRUE)) {
      for (j in if (max && interval_order == "reverse") rev(js) else js) {
        progress(j)
        i <- primary3[j]
        obj <- as.vector(x[!a$yKnown, i])
        if (max) up[i] <- solve_bound(TRUE, obj) else lo[i] <- solve_bound(FALSE, obj)
      }
    }
  }
  list(lo = lo, up = up)
}

