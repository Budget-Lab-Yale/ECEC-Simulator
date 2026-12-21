#------------------------------------------------------------------------------
# helper_calibration_sim.R
#
# Synthetic population for the calibration tests (test_calibration_inner.R,
# test_calibrate_outer.R); testthat sources helper files before the tests.
#------------------------------------------------------------------------------



sim_calibration_population <- function(seed = 11, n1 = 1200, n_m2 = 450, n_m3 = 50, n_m4 = 12,
                                       cg_share = 0.05, beta = 2e-4, rho = 0.1, lambda = 0.6) {

  #----------------------------------------------------------------------------
  # Draw a synthetic calibration population from known parameters.
  #
  # Params:
  #   - seed (int): RNG seed
  #   - n1 (int): one-child families
  #   - n_m2, n_m3, n_m4 (int): families with 2, 3, 4 under-5 children
  #   - cg_share (dbl): share of families that are caregiver units
  #   - beta, rho, lambda (dbl): true outer parameters
  #
  # Returns: (list) data (inner-loop input by type), truth (list: U, a_emp,
  #   cost matrices, parameters), beta, rho, lambda
  #----------------------------------------------------------------------------

  set.seed(seed)
  maps <- calib_cell_maps()
  states <- c('none', 'pt', 'ft')
  cls <- CHILD_CARE_CHOICES
  is_ctr <- cls$ecec_type %in% c('High-Priced Center-Based', 'Low-Priced Center-Based',
                                 'Unpaid Center-Based')
  nonparent <- cls$ecec_type != 'Parent Only'
  ft_hours <- cls$hours_choice == 'ft'
  price <- c('High-Priced Center-Based' = 12000, 'Low-Priced Center-Based' = 7000,
             'Other Paid' = 6000, 'Other Unpaid' = 0, 'Home-Based' = 5000, 'Parent Only' = 0,
             'Unpaid Center-Based' = 0)[cls$ecec_type] * ifelse(cls$hours_choice == 'pt', 0.55, 1)
  base <- c(-1.5, -2, -1.2, -1.8, -2, -2, -1, -0.8, -1.2, -1.4, 0, -1.5, -1.3)

  # True care preferences (alpha scale): n x 13 at nest e
  alpha_c <- function(X, e) {
    A <- matrix(base, nrow(X), 13, byrow = TRUE)
    A <- A + outer(X$age, 0.4 * is_ctr) + outer(X$age, -0.1 * (cls$ecec_type == 'Home-Based'))
    A <- A + outer(X$region == '1', 0.5 * (cls$ecec_type == 'Other Unpaid'))
    A <- A - outer(X$has_partner, 0.3 * nonparent)
    if (e > 1) A <- A + matrix(1.5 * nonparent, nrow(X), 13, byrow = TRUE)
    if (e == 3) A <- A + matrix(0.8 * ft_hours, nrow(X), 13, byrow = TRUE)
    A[, maps$po] <- 0
    A
  }
  theta <- 0.7; phi <- 0.4
  kap <- drop(maps$Tm %*% rep(theta, 7)) + phi * maps$Fv

  # True employment preferences
  alpha_e <- function(Z) {
    cbind(0, -3.0 + 0.03 * (Z$pc_age - 30) - 0.4 * Z$pc_male - 0.6 * Z$has_partner,
          -3.2 + 0.04 * (Z$pc_age - 30) + 0.8 * Z$pc_male - 0.6 * Z$has_partner)
  }

  # Families
  m_fam <- c(rep(1, n1), rep(2, n_m2), rep(3, n_m3), rep(4, n_m4))
  nf <- length(m_fam)
  fams <- data.frame(
    fid = seq_len(nf), m = m_fam,
    pc_male = rbinom(nf, 1, 0.2), pc_age = sample(18:50, nf, TRUE),
    has_partner = rbinom(nf, 1, 0.6), region = as.character(sample(1:4, nf, TRUE)),
    W = runif(nf, 50, 300), caregiver = runif(nf) < cg_share,
    y0 = 15000 + 20000 * rbinom(nf, 1, 0.6) + rexp(nf, 1 / 8000),
    wage = runif(nf, 0.6, 1.6)
  )
  age_grp <- cut(fams$pc_age, c(-Inf, 25, 35, 45, Inf), right = FALSE,
                 labels = c('u25', '25_35', '35_45', '45plus'))
  fams$group <- ifelse(fams$caregiver, 'caregiver',
                       paste0(ifelse(fams$pc_male == 1, 'M', 'F'), '_', age_grp))
  earn <- cbind(0, 14000 * fams$wage, 32000 * fams$wage)

  # Children and pair rows
  kids <- lapply(seq_len(nf), function(f) {
    data.frame(age = sample(0:4, fams$m[f], TRUE), male = rbinom(fams$m[f], 1, 0.5))
  })
  child_frame <- function(f, k) {
    data.frame(age = kids[[f]]$age[k], male = kids[[f]]$male[k], region = fams$region[f],
               has_partner = fams$has_partner[f], pc_age = fams$pc_age[f], n_under5 = fams$m[f])
  }
  rows1 <- which(fams$m == 1)
  pairs <- do.call(rbind, lapply(which(fams$m >= 2), function(f) {
    cb <- t(combn(fams$m[f], 2))
    data.frame(fid = f, k1 = cb[, 1], k2 = cb[, 2])
  }))

  build_type <- function(pair) {
    if (!pair) {
      f <- rows1
      X1 <- do.call(rbind, lapply(f, child_frame, k = 1)); X2 <- NULL
    } else {
      f <- pairs$fid
      X1 <- do.call(rbind, Map(child_frame, f, pairs$k1))
      X2 <- do.call(rbind, Map(child_frame, f, pairs$k2))
    }
    n <- length(f)
    fm <- fams[f, ]
    Z <- data.frame(pc_male = fm$pc_male, pc_age = fm$pc_age, has_partner = fm$has_partner,
                    region = fm$region, n_under5 = fm$m)
    K <- if (pair) 507 else 39
    emp_choice <- get_choice_catalog(if (pair) 2 else 1)$employment_choice
    cost <- if (pair) price[maps$c1] + price[maps$c2] else price
    B <- if (pair) 2500 * (fm$m - 2) else 0
    NI <- matrix(0, n, K); U <- matrix(0, n, K); C <- matrix(0, n, K)
    for (e in 1:3) {
      cols <- which(emp_choice == states[e])
      Ce <- matrix(cost, n, length(cols), byrow = TRUE)
      C[, cols] <- Ce
      NI[, cols] <- fm$y0 + earn[f, e] - Ce - B
      A1 <- alpha_c(X1, e)
      care <- if (!pair) A1 else {
        A2 <- alpha_c(X2, e)
        A1[, maps$c1] + A2[, maps$c2] + matrix(kap, n, 169, byrow = TRUE)
      }
      U[, cols] <- care + calib_crra_V(NI[, cols], beta, rho)
    }
    list(f = f, n = n, X1 = X1, X2 = X2, Z = Z, NI = NI, U = U, C = C, a = alpha_e(Z),
         emp_choice = emp_choice, pair = pair, fm = fm)
  }
  t1 <- build_type(FALSE); t2 <- build_type(TRUE)

  # Employment drawn once per real family from the true model; caregiver
  # units: observed state drawn independently (pinned)
  pe <- list()
  for (tp in list(t1, t2)) {
    pr <- compute_nested_probs(tp$U, tp$a, lambda, tp$emp_choice, family_id = tp$f, m = tp$fm$m)
    pe[[length(pe) + 1]] <- data.frame(f = tp$f, pr$p_emp)
  }
  pe <- do.call(rbind, pe)
  pe <- pe[!duplicated(pe$f), ]
  e_fam <- integer(nf)
  e_fam[pe$f] <- apply(as.matrix(pe[, c('none', 'pt', 'ft')]), 1, function(p) sample(1:3, 1, prob = p))
  e_fam[fams$caregiver] <- sample(1:3, sum(fams$caregiver), TRUE, prob = c(0.5, 0.2, 0.3))

  # Caregiver-unit labels: fixed distributions by work status, pair joints
  # with a sibling tie rate
  cg_dist <- rbind(c(1, 1, 2, 1, 1, 1, 4, 3, 2, 2, 8, 1, 1), c(3, 1, 3, 1, 2, 1, 6, 2, 4, 2, 2, 1, 1))
  cg_dist <- cg_dist / rowSums(cg_dist)
  tie <- 0.3

  make_input <- function(tp) {
    e <- e_fam[tp$f]
    pr <- compute_nested_probs(tp$U, tp$a, lambda, tp$emp_choice)
    ncell <- if (tp$pair) 169 else 13
    lab <- matrix(0, tp$n, ncell)
    for (k in 1:3) {
      r <- which(e == k)
      lab[r, ] <- pr$p_care_given_emp[r, tp$emp_choice == states[k], drop = FALSE]
    }
    cgr <- which(tp$fm$caregiver)
    for (r in cgr) {
      p <- cg_dist[1 + (e[r] > 1), ]
      lab[r, ] <- if (tp$pair) (1 - tie) * as.vector(t(outer(p, p))) + tie * as.vector(t(diag(p))) else p
    }
    m <- tp$fm$m
    w_care <- tp$fm$W / pmax(m - 1, 1)
    out <- list(NI = tp$NI, labels = lab, e_obs = states[e], Z = tp$Z, w_care = w_care,
                w_emp = tp$fm$W / choose(pmax(m, 2), 2),
                family_id = tp$f, m = m, caregiver = tp$fm$caregiver, group = tp$fm$group,
                hh_id = tp$f)
    if (!tp$pair) {
      out$w_emp <- tp$fm$W
      out$X <- tp$X1
    } else {
      out$X1 <- tp$X1
      out$X2 <- tp$X2
    }
    out
  }

  list(data = list(c1 = make_input(t1), c2plus = make_input(t2)),
       truth = list(c1 = t1, c2plus = t2), beta = beta, rho = rho, lambda = lambda)
}



employment_rate <- function(pred, data) {

  #----------------------------------------------------------------------------
  # Weighted caregiver employment rate (pt + ft) over non-caregiver real
  # families from model predictions.
  #
  # Params:
  #   - pred (list): predict_calibration_inner() output (or same layout)
  #   - data (list): inner-loop input
  #
  # Returns: (dbl) employment rate
  #----------------------------------------------------------------------------

  num <- 0; den <- 0
  for (nm in c('c1', 'c2plus')) {
    d <- data[[nm]]
    nc <- !d$caregiver
    pe <- pred[[nm]]$probs$p_emp
    num <- num + sum(d$w_emp[nc] * (pe[nc, 'pt'] + pe[nc, 'ft']))
    den <- den + sum(d$w_emp[nc])
  }
  num / den
}



add_outer_extras <- function(data, seed = 1) {

  #----------------------------------------------------------------------------
  # Made-up out-of-pocket costs, work hours and child weights, the extra
  # inputs of calib_elasticities().
  #
  # Params:
  #   - data (list): inner-loop input (sim_calibration_population()$data)
  #   - seed (int): RNG seed
  #
  # Returns: (list) data with oop1, oop2, C, work_hours, w_child
  #----------------------------------------------------------------------------

  set.seed(seed)
  center <- c('High-Priced Center-Based', 'Low-Priced Center-Based')
  for (type in names(data)) {
    d <- data[[type]]
    cat <- get_choice_catalog(if (type == 'c1') 1 else 2)
    n <- nrow(d$NI)
    cost_k <- function(k) {
      ty <- cat[[paste0('child', k, '_ecec_type')]]
      hrs <- c(none = 0, pt = 1000, ft = 2000)[cat[[paste0('child', k, '_hours_choice')]]]
      price <- ifelse(ty %in% center, 6, ifelse(ty %in% c('Home-Based', 'Other Paid'), 4, 0))
      outer(runif(n, 0.6, 1.4), unname(price * hrs))
    }
    d$oop1 <- cost_k(1)
    d$oop2 <- if (type == 'c1') NULL else cost_k(2)
    d$C <- d$oop1 + (if (is.null(d$oop2)) 0 else d$oop2)
    d$work_hours <- outer(rep(1, n), c(none = 0, pt = 1000, ft = 2000)[cat$employment_choice])
    if (type != 'c1') d$w_child <- cbind(d$w_care, d$w_care) else d$w_child <- d$w_care
    data[[type]] <- d
  }
  data
}


add_sim_cells <- function(data) {

  #----------------------------------------------------------------------------
  # Cells for the intercept-by-cell models on the synthetic population:
  # has_partner (2) x child age bin (0-1, 2, 3-4) = 6 cells. Care: each
  # child's own age bin. Employment: the age bin of the family's youngest
  # child.
  #
  # Params:
  #   - data (list): inner-loop input (sim_calibration_population()$data)
  #
  # Returns: (list) data with care_cell and emp_cell
  #----------------------------------------------------------------------------

  bin <- function(age) ifelse(age <= 1, 1L, ifelse(age == 2, 2L, 3L))
  for (type in names(data)) {
    d <- data[[type]]
    if (type == 'c1') {
      d$care_cell <- 3L * d$X$has_partner + bin(d$X$age)
      d$emp_cell <- d$care_cell
    } else {
      d$care_cell <- cbind(3L * d$X1$has_partner + bin(d$X1$age), 3L * d$X2$has_partner + bin(d$X2$age))
      youngest <- tapply(pmin(d$X1$age, d$X2$age), d$family_id, min)
      d$emp_cell <- 3L * d$X1$has_partner + bin(youngest[as.character(d$family_id)])
    }
    d$care_cell <- matrix(as.integer(d$care_cell), nrow(d$NI))
    d$emp_cell <- as.integer(d$emp_cell)
    data[[type]] <- d
  }
  data
}



#--- Shared fixtures (fit once; each fit takes a few seconds)
