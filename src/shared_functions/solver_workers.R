#------------------------------------------------------------------------------
# solver_workers.R
#
# Runs the equilibrium solver's demand evaluations on worker processes.
#
# One evaluation of the solver's objective builds every parent unit's budget,
# utility and choice probabilities at a price vector. Those are row-by-row
# computations (apart from 3+ child families, whose pair rows are kept
# together), so run_scenario() can split each parent unit type's rows over
# worker R processes, have each worker run the SAME functions the serial path
# runs (compute_base_utility_matrix(), probs_from_base_utility()) on its rows,
# and add up the rows' sector hours itself, in the original row order.
#
# Workers are separate R processes (PSOCK), not forks: forked children can
# deadlock in OpenMP code the parent has already used (data.table, the BLAS;
# see the calibration's employment CV). The pool is started on first use and
# reused for every scenario and year of the run.
#
# Called from: 3c (run_scenario)
#------------------------------------------------------------------------------



# The pool (cluster handle and its size), kept for the R session
.solver_pool <- new.env()

# A worker's rows and caches for the scenario being solved (set by
# solver_worker_setup() on the worker)
.solver_worker <- new.env()



solver_default_workers <- function() {

  #----------------------------------------------------------------------------
  # Number of worker processes for the equilibrium solver: the --solver-workers
  # flag (global solver_workers), else option ecec_solver_workers, else the
  # CPUs of the SLURM allocation, else 1 (no workers; the solver runs in this
  # process as before).
  #
  # Params: none
  #
  # Returns: (int) workers
  #----------------------------------------------------------------------------

  w <- NA
  if (exists('solver_workers', envir = globalenv())) {
    flag <- get('solver_workers', envir = globalenv())
    if (!is.null(flag)) w <- suppressWarnings(as.integer(flag))
  }
  if (is.na(w)) w <- suppressWarnings(as.integer(getOption('ecec_solver_workers', NA)))
  if (is.na(w)) w <- suppressWarnings(as.integer(Sys.getenv('SLURM_CPUS_PER_TASK', '1')))
  if (is.na(w) || w < 1) w <- 1L
  as.integer(w)
}



get_solver_cluster <- function(n_workers = solver_default_workers()) {

  #----------------------------------------------------------------------------
  # The pool of solver workers, started on first use: n_workers R processes
  # with the model's functions and constants. NULL when n_workers is 1 or the
  # workers cannot be started (the solver then runs in this process).
  #
  # Params:
  #   - n_workers (int): Worker processes
  #
  # Returns: (cluster or NULL)
  #----------------------------------------------------------------------------

  if (n_workers < 2) return(NULL)
  if (isTRUE(.solver_pool$failed)) return(NULL)
  if (!is.null(.solver_pool$cl) && identical(.solver_pool$n_workers, n_workers)) {
    return(.solver_pool$cl)
  }
  stop_solver_cluster()

  # Starting a cluster draws a random port number. Put the random number
  # stream back afterwards, so a run's draws cannot depend on whether (or
  # when) workers were started
  had_seed <- exists('.Random.seed', envir = globalenv())
  old_seed <- if (had_seed) get('.Random.seed', envir = globalenv())
  on.exit({
    if (had_seed) {
      assign('.Random.seed', old_seed, envir = globalenv())
    } else if (exists('.Random.seed', envir = globalenv())) {
      rm('.Random.seed', envir = globalenv())
    }
  }, add = TRUE)

  cl <- tryCatch({
    # One thread per worker: the allocation's CPUs are shared between workers
    old_env <- Sys.getenv(c('OMP_NUM_THREADS', 'OPENBLAS_NUM_THREADS'), unset = NA)
    Sys.setenv(OMP_NUM_THREADS = '1', OPENBLAS_NUM_THREADS = '1')
    on.exit({
      for (nm in names(old_env)) {
        if (is.na(old_env[[nm]])) Sys.unsetenv(nm) else do.call(Sys.setenv, as.list(old_env[nm]))
      }
    }, add = TRUE)

    cl <- parallel::makePSOCKcluster(n_workers)
    parallel::clusterEvalQ(cl, {
      suppressPackageStartupMessages({
        library(tidyverse)
        library(data.table)
      })
      data.table::setDTthreads(1)
      NULL
    })

    # The model's functions, constants and small settings, as this session
    # has them. Data (simulation context, large tables) stay here
    global_names <- ls(globalenv(), all.names = TRUE)
    keep <- vapply(global_names, function(nm) {
      obj <- get(nm, envir = globalenv())
      if (is.function(obj)) return(TRUE)
      if (is.environment(obj)) return(nm %in% c('.choice_cache', '.demand_subsidy_notes', '.gumbel_mean_cache',
                                                 '.solver_worker'))
      as.numeric(utils::object.size(obj)) < 2e6
    }, logical(1))
    keep[global_names %in% c('.Random.seed', '.solver_pool')] <- FALSE
    parallel::clusterExport(cl, global_names[keep], envir = globalenv())
    cl
  }, error = function(e) {
    cat('  Note: solver workers could not be started (', conditionMessage(e),
        '); solving in this process.\n', sep = '')
    NULL
  })

  if (is.null(cl)) {
    .solver_pool$failed <- TRUE
    return(NULL)
  }
  .solver_pool$cl <- cl
  .solver_pool$n_workers <- n_workers
  cat('  Equilibrium solver: demand evaluated on', n_workers, 'worker processes\n')
  cl
}



stop_solver_cluster <- function() {

  #----------------------------------------------------------------------------
  # Stops the solver workers, if any.
  #
  # Params: none
  #
  # Returns: nothing (side effects only)
  #----------------------------------------------------------------------------

  if (!is.null(.solver_pool$cl)) {
    try(parallel::stopCluster(.solver_pool$cl), silent = TRUE)
    .solver_pool$cl <- NULL
    .solver_pool$n_workers <- NULL
  }
}



solver_chunk_rows <- function(n_rows, n_chunks, family_id = NULL, m = NULL) {

  #----------------------------------------------------------------------------
  # Splits rows 1..n_rows into n_chunks groups of about equal work. The pair
  # rows of a 3+ child family stay together (they share one employment choice
  # and one budget term), and those families are dealt out to the groups in
  # turn: their rows cost more per evaluation (the budget term) and sit at
  # the end of the table, so consecutive groups would leave them all with the
  # last worker. The other rows go to the groups in consecutive runs.
  #
  # Params:
  #   - n_rows (int): Rows of one parent unit type
  #   - n_chunks (int): Groups
  #   - family_id (vec): Real-family id of each row, or NULL
  #   - m (int vec): Under-5 children in each row's family, or NULL
  #
  # Returns: (list) row indices of each group, increasing (groups may be
  #   empty)
  #----------------------------------------------------------------------------

  big <- if (!is.null(family_id) && !is.null(m)) which(m >= 3) else integer(0)
  chunk <- integer(n_rows)

  # 3+ child families, one family at a time around the groups
  if (length(big) > 0) {
    fam <- as.character(family_id[big])
    chunk[big] <- (match(fam, unique(fam)) - 1L) %% n_chunks + 1L
  }

  # Everyone else, in consecutive runs
  other <- if (length(big) > 0) seq_len(n_rows)[-big] else seq_len(n_rows)
  if (length(other) > 0) {
    chunk[other] <- as.integer(ceiling(seq_along(other) * n_chunks / length(other)))
  }

  lapply(seq_len(n_chunks), function(k) which(chunk == k))
}



solver_slice_alpha <- function(alpha_full, rows) {

  #----------------------------------------------------------------------------
  # The rows of a matched alpha (match_alpha_to_parent_units()) for a group
  # of parent units.
  #
  # Params:
  #   - alpha_full (matrix or list): match_alpha_to_parent_units() output
  #   - rows (int vec): Rows to keep, increasing; 3+ child families whole
  #
  # Returns: (matrix or list) the same structure for those rows
  #----------------------------------------------------------------------------

  if (!is.list(alpha_full)) return(alpha_full[rows, , drop = FALSE])

  m <- alpha_full$m[rows]
  big <- which(m >= 3)
  p_care_ref <- NULL
  big_units <- NULL
  if (length(big) > 0) {
    pos <- match(rows[big], alpha_full$big)
    stopifnot(!anyNA(pos))
    p_care_ref <- alpha_full$p_care_ref[pos, , drop = FALSE]
    big_units <- alpha_full$big_units[pos, , drop = FALSE]
  }
  list(
    model        = alpha_full$model,
    lambda       = alpha_full$lambda,
    care_alpha   = alpha_full$care_alpha[rows, , drop = FALSE],
    a_emp        = alpha_full$a_emp[rows, , drop = FALSE],
    m            = m,
    fixed_emp    = alpha_full$fixed_emp[rows],
    family_id    = alpha_full$family_id[rows],
    big          = big,
    p_care_ref   = p_care_ref,
    big_units    = big_units,
    budget_index = if (length(big) > 0) prepare_budget_term_index(big_units) else NULL
  )
}



solver_parallel_setup <- function(cl, parent_units_list, alpha_full_list, n_children_by_type,
                                  demand_params, policies, cpi_growth_factor) {

  #----------------------------------------------------------------------------
  # Hands each worker its share of every parent unit type's rows for the
  # scenario about to be solved: the rows, their matched alpha, the policies.
  # Each worker then builds its own price-independent caches
  # (solver_worker_setup()).
  #
  # Params:
  #   - cl (cluster): get_solver_cluster()
  #   - parent_units_list (list): Parent units by type, after
  #       apply_tax_policies()
  #   - alpha_full_list (list): match_alpha_to_parent_units() by type
  #   - n_children_by_type (int vec): Children of each type, named by type
  #   - demand_params (list): Demand parameters by type
  #   - policies (list): load_scenario_policies()
  #   - cpi_growth_factor (dbl): CPI growth factor
  #
  # Returns: (list) by type, the rows each worker holds (list of int vecs)
  #----------------------------------------------------------------------------

  n_workers <- length(cl)
  types <- names(alpha_full_list)

  # The check get_total_demand() makes on every evaluation, once here
  for (pu_name in types) {
    for (k in seq_len(n_children_by_type[[pu_name]])) {
      if (any(!is.finite(parent_units_list[[pu_name]][[paste0('child_weight.', k)]]))) {
        stop('get_total_demand: non-finite child_weight.', k, ' encountered (', pu_name, ').')
      }
    }
  }

  # Only what the budgets need: beta, rho and the model by type, the Other
  # Paid price. The per-row preferences travel with the rows
  light_params <- lapply(demand_params[types], function(tp) tp[intersect(names(tp), c('model', 'beta', 'rho', 'lambda'))])
  light_params$other_paid_base_price <- demand_params$other_paid_base_price

  rows_by_type <- lapply(setNames(nm = types), function(pu_name) {
    af <- alpha_full_list[[pu_name]]
    nested <- is.list(af)
    solver_chunk_rows(nrow(parent_units_list[[pu_name]]), n_workers,
                      family_id = if (nested) af$family_id, m = if (nested) af$m)
  })

  payloads <- lapply(seq_len(n_workers), function(w) {
    list(
      demand_params     = light_params,
      policies          = policies,
      cpi_growth_factor = cpi_growth_factor,
      types = lapply(setNames(nm = types), function(pu_name) {
        rows <- rows_by_type[[pu_name]][[w]]
        list(
          n_children = n_children_by_type[[pu_name]],
          pu         = parent_units_list[[pu_name]][rows, , drop = FALSE],
          alpha_full = solver_slice_alpha(alpha_full_list[[pu_name]], rows)
        )
      })
    )
  })

  parallel::clusterApply(cl, payloads, solver_worker_setup)
  rows_by_type
}



solver_parallel_release <- function(cl) {

  #----------------------------------------------------------------------------
  # Frees the workers' rows and caches once a scenario is solved.
  #
  # Params:
  #   - cl (cluster): get_solver_cluster()
  #
  # Returns: nothing (side effects only)
  #----------------------------------------------------------------------------

  parallel::clusterCall(cl, function() {
    .solver_worker$state <- NULL
    .solver_worker$V <- list()
    invisible(gc())
    NULL
  })
  invisible(NULL)
}



solver_worker_setup <- function(payload) {

  #----------------------------------------------------------------------------
  # Runs on a worker: keeps its rows for the scenario and builds, for each
  # type, what run_scenario() builds before the solve -- the price-independent
  # budget parts and the rows of each employment-targeting group.
  #
  # Params:
  #   - payload (list): One element of solver_parallel_setup()'s payloads
  #
  # Returns: NULL
  #----------------------------------------------------------------------------

  for (pu_name in names(payload$types)) {
    ty <- payload$types[[pu_name]]
    if (nrow(ty$pu) == 0) next
    ty$fixed <- prepare_policy_fixed_cache(
      parent_units_df   = ty$pu,
      n_children        = ty$n_children,
      demand_params     = payload$demand_params,
      policies          = payload$policies,
      cpi_growth_factor = payload$cpi_growth_factor
    )
    ty$group_rows <- if ('pc_group' %in% names(ty$pu)) {
      setNames(lapply(EMPLOYMENT_TARGETING_GROUPS, function(g) which(ty$pu$pc_group == g)),
               EMPLOYMENT_TARGETING_GROUPS)
    }
    payload$types[[pu_name]] <- ty
  }
  .solver_worker$state <- payload
  .solver_worker$V <- list()
  NULL
}



solver_worker_eval <- function(P, phase, employment_shifts = NULL, reuse_V = FALSE) {

  #----------------------------------------------------------------------------
  # Runs on a worker: one demand evaluation at prices P on the worker's rows,
  # with the functions the serial solver uses.
  #
  #   phase 'emp0':   builds base utility V at P, keeps it, and returns each
  #                   row's probability of working with no employment shift
  #                   (what build_emp0_cache() computes)
  #   phase 'demand': choice probabilities with the given employment shifts
  #                   and each row's weighted hours by market sector (the rows
  #                   of W * (p %*% H) that get_total_demand() sums), from the
  #                   kept V (reuse_V) or a new one
  #
  # Params:
  #   - P (num vec): Price vector (length 4)
  #   - phase (chr): 'emp0' or 'demand'
  #   - employment_shifts (num vec): Shifts named by group, or NULL
  #   - reuse_V (logical): Use the V kept by the last 'emp0' call at this P
  #
  # Returns: (list) by type -- 'emp0': num vec over the worker's rows (NULL
  #   for a type without pc_group); 'demand': list(child1, child2) of
  #   n_rows x 4 matrices (child2 NULL for one-child units)
  #----------------------------------------------------------------------------

  st <- .solver_worker$state
  out <- list()
  for (pu_name in names(st$types)) {
    ty <- st$types[[pu_name]]
    if (nrow(ty$pu) == 0) next

    V <- if (reuse_V) .solver_worker$V[[pu_name]] else NULL
    if (is.null(V)) {
      V <- compute_base_utility_matrix(P, ty$pu, ty$n_children, st$demand_params, pu_name,
                                       st$policies, st$cpi_growth_factor,
                                       policy_fixed = ty$fixed, alpha_full = ty$alpha_full)
    }

    if (phase == 'emp0') {
      .solver_worker$V[[pu_name]] <- V
      if (!('pc_group' %in% names(ty$pu))) next
      p0 <- probs_from_base_utility(V, ty$alpha_full, ty$n_children)
      out[[pu_name]] <- rowSums(p0[, get_working_choice_mask(ty$n_children), drop = FALSE])
    } else {
      p <- probs_from_base_utility(V, ty$alpha_full, ty$n_children, employment_shifts, ty$group_rows)
      sector_hours <- get_sector_hours_matrices(ty$n_children)
      out[[pu_name]] <- list(
        child1 = ty$pu[['child_weight.1']] * (p %*% sector_hours$H1),
        child2 = if (ty$n_children == 2) ty$pu[['child_weight.2']] * (p %*% sector_hours$H2)
      )
    }
  }
  if (phase == 'demand') .solver_worker$V <- list()
  out
}



solver_parallel_eval <- function(cl, rows_by_type, n_rows_by_type, P, phase,
                                 employment_shifts = NULL, reuse_V = FALSE) {

  #----------------------------------------------------------------------------
  # One demand evaluation on the workers, put back in the original row order.
  #
  # Params:
  #   - cl (cluster): get_solver_cluster()
  #   - rows_by_type (list): solver_parallel_setup() output
  #   - n_rows_by_type (int vec): Rows of each type, named by type
  #   - P, phase, employment_shifts, reuse_V: see solver_worker_eval()
  #
  # Returns: (list) by type -- 'emp0': num vec over all rows (absent for a
  #   type without pc_group); 'demand': list(child1, child2) of n_rows x 4
  #   matrices (child2 NULL for one-child units)
  #----------------------------------------------------------------------------

  parts <- parallel::clusterCall(cl, solver_worker_eval, P, phase, employment_shifts, reuse_V)

  out <- list()
  for (pu_name in names(rows_by_type)) {
    n_rows <- n_rows_by_type[[pu_name]]
    filled <- 0L
    if (phase == 'emp0') {
      emp0 <- rep(NA_real_, n_rows)
      has_emp0 <- FALSE
      for (w in seq_along(parts)) {
        piece <- parts[[w]][[pu_name]]
        if (is.null(piece)) next
        has_emp0 <- TRUE
        emp0[rows_by_type[[pu_name]][[w]]] <- piece
        filled <- filled + length(piece)
      }
      if (has_emp0) {
        stopifnot(filled == n_rows)
        out[[pu_name]] <- emp0
      }
    } else {
      child1 <- matrix(NA_real_, n_rows, 4)
      child2 <- NULL
      for (w in seq_along(parts)) {
        piece <- parts[[w]][[pu_name]]
        if (is.null(piece)) next
        rows <- rows_by_type[[pu_name]][[w]]
        child1[rows, ] <- piece$child1
        if (!is.null(piece$child2)) {
          if (is.null(child2)) child2 <- matrix(NA_real_, n_rows, 4)
          child2[rows, ] <- piece$child2
        }
        filled <- filled + length(rows)
      }
      stopifnot(filled == n_rows)
      out[[pu_name]] <- list(child1 = child1, child2 = child2)
    }
  }
  out
}
