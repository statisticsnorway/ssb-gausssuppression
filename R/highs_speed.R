# HiGHS interval computations.
# The basic method uses the existing highsVal function via PackageVal.

highs_create_model <- function(mat, dir, rhs, types) {
  n <- ncol(mat)
  lhs <- rhs
  rhs[dir == ">="] <- Inf
  lhs[dir == "<="] <- -Inf
  if (length(types) == 1L) types <- rep(types, n)
  highs::highs_model(Q = NULL, L = numeric(n), lower = numeric(n),
                     upper = rep(Inf, n), A = mat, lhs = lhs,
                     rhs = rhs, types = types, maximum = FALSE)
}

highsVal_reuse_solver <- function(solvers, max, obj) {
  solver <- solvers[[1L + max]]
  highs::hi_solver_set_objective(solver, seq_along(obj) - 1L, obj)
  highs::hi_solver_run(solver)
  if (highs::hi_solver_status_message(solver) == "Optimal") {
    highs::hi_solver_info(solver)$objective_function_value
  } else {
    NA_real_
  }
}

compute_interval_bounds <- function(a, x, primary3, check, f.con, f.dir,
                                    f.rhs, allInt, PackageVal,
                                    lpPackage = "highs", highs_method = "reuse_solver_primal",
                                    verbose = FALSE) {
  lo <- up <- rep(NA_integer_, ncol(x))
  types <- c("C", "I")[1 + allInt]
  js <- which(check)
  if (!length(js)) return(list(lo = lo, up = up))
  
  reuse_solver <- FALSE
  if (lpPackage == "highs") {
    highs_method <- match.arg(highs_method,
                              c("basic", "reuse_solver", "reuse_solver_primal"))
    reuse_solver <- highs_method != "basic"
    
    # Experimental override of method-specific HiGHS settings.
    if (reuse_solver) {
      control <- get0("GaussSuppression_input_highs_control", ifnotfound = NULL)
      if (is.null(control) && highs_method == "reuse_solver_primal") {
        control <- highs::highs_control(simplex_strategy = 4L)
      }
      prob <- highs_create_model(f.con, f.dir, f.rhs, types)
      solvers <- list(highs::hi_new_solver(prob), highs::hi_new_solver(prob))
      if (!is.null(control)) {
        for (s in solvers) {
          highs::hi_solver_set_options(s, control)
        }
      }
      highs::hi_solver_set_sense(solvers[[2L]], TRUE)
    }
  }
  
  for (j in js) {
    if (verbose && j %% max(1, length(primary3) %/% 50) == 0) {
      cat("-")
      flush.console()
    }
    i <- primary3[j]
    obj <- as.vector(x[!a$yKnown, i])
    if (all(obj == 0)) {
      lo[i] <- up[i] <- 0
    } else if (reuse_solver) {
      lo[i] <- highsVal_reuse_solver(solvers, FALSE, obj)
      up[i] <- highsVal_reuse_solver(solvers, TRUE, obj)
    } else {
      lo[i] <- PackageVal(max = FALSE, obj = obj, mat = f.con, dir = f.dir,
                          rhs = f.rhs, types = types)
      up[i] <- PackageVal(max = TRUE, obj = obj, mat = f.con, dir = f.dir,
                          rhs = f.rhs, types = types)
    }
  }
  list(lo = lo, up = up)
}
