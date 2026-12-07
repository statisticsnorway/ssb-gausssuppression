# Experimental HiGHS interval implementations.
# Keep the existing highsVal() unchanged in the package.

highs_create_model <- function(mat, dir, rhs, types, lower = rep(0, ncol(mat))) {
  n <- ncol(mat)
  lhs <- rhs
  rhs[dir == ">="] <- Inf
  lhs[dir == "<="] <- -Inf
  if (length(types) == 1L) types <- rep(types, n)
  highs::highs_model(Q = NULL, L = numeric(n), lower = lower,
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

# 11: Reuse the augmented model, create a new solver per bound.
highs_val_11 <- function(prob, max, index, n) {
  obj <- numeric(n)
  obj[index] <- 1
  highs_val_4(prob, max, obj)
}

# 12: Reuse the augmented solver and update at most two coefficients.
# Keep minimization throughout to avoid the wrapper maximum() bug.
highs_val_12 <- function(solver, max, index, previous_index) {
  if (previous_index != 0L && previous_index != index)
    solver$L(previous_index, 0)
  solver$L(index, if (max) -1 else 1)
  value <- highs_wrapper_value(solver)
  if (max) -value else value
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
  stopifnot(length(variant) == 1L, variant %in% 1:13)
  lo <- up <- rep(NA_integer_, ncol(x))
  types <- c("C", "I")[1 + allInt]
  js <- which(check)
  if (lpPackage != "highs") {
    variant <- 1L
    interval_order <- "alternating"
  }
  if (!length(js)) return(list(lo = lo, up = up))
  if (variant == 13L) {
    # Variant 8 with extra rows for all attack cells.
    attack_matrix <- t(x[!a$yKnown, primary3[js], drop = FALSE])
    stopifnot(ncol(attack_matrix) == ncol(f.con))
    # Nonnegative rows are redundant because original variables are nonnegative.
    # Leave rows with negative coefficients unrestricted to preserve the LP.
    attack_lhs <- ifelse(Matrix::rowSums(attack_matrix < 0) > 0, -Inf, 0)
    prob <- highs_create_model(
      rbind(f.con, attack_matrix),
      c(f.dir, rep(">=", length(js))),
      c(f.rhs, attack_lhs), types
    )
    solvers <- list(highs::hi_new_solver(prob), highs::hi_new_solver(prob))
    highs::hi_solver_set_sense(solvers[[2L]], TRUE)
  } else if (variant %in% 11:12) {
    attack_matrix <- x[!a$yKnown, primary3[js], drop = FALSE]
    n_original <- ncol(f.con)
    stopifnot(nrow(attack_matrix) == n_original)
    zero_attack <- Matrix::colSums(attack_matrix != 0) == 0
    zero_obj <- logical(length(primary3))
    zero_obj[js] <- zero_attack
    n_attack <- length(js)
    n_augmented <- n_original + n_attack
    mat <- rbind(
      cbind(f.con, Matrix::Matrix(0, nrow(f.con), n_attack, sparse = TRUE)),
      cbind(t(attack_matrix), -Matrix::Diagonal(n_attack))
    )
    prob <- highs_create_model(
      mat, c(f.dir, rep("==", n_attack)),
      c(f.rhs, numeric(n_attack)),
      c(rep(types, n_original), rep("C", n_attack)),
      lower = c(numeric(n_original), rep(-Inf, n_attack))
    )
    attack_index <- integer(length(primary3))
    attack_index[js] <- n_original + seq_len(n_attack)
    previous_index <- 0L
    if (variant == 12L) solver <- highs::highs_solver(prob)
  } else if (variant != 1L) {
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
  solve_bound <- function(max, obj, j) {
    if (variant %in% 11:12 && zero_obj[j]) return(0)
    if (variant == 11L)
      return(highs_val_11(prob, max, attack_index[j], n_augmented))
    if (variant == 12L) {
      value <- highs_val_12(solver, max, attack_index[j], previous_index)
      previous_index <<- attack_index[j]
      return(value)
    }
    if (all(obj == 0)) return(0)
    if (variant == 13L) return(highs_val_8(solvers, max, obj))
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
      obj <- if (!variant %in% 11:12) as.vector(x[!a$yKnown, i]) else NULL
      lo[i] <- solve_bound(FALSE, obj, j)
      up[i] <- solve_bound(TRUE, obj, j)
    }
  } else {
    for (max in c(FALSE, TRUE)) {
      for (j in if (max && interval_order == "reverse") rev(js) else js) {
        progress(j)
        i <- primary3[j]
        obj <- if (!variant %in% 11:12) as.vector(x[!a$yKnown, i]) else NULL
        if (max) up[i] <- solve_bound(TRUE, obj, j) else lo[i] <- solve_bound(FALSE, obj, j)
      }
    }
  }
  list(lo = lo, up = up)
}

