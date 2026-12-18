#------------------------------------------------------------------------------
# fit_calibration_trees.R
#
# Tree-table helpers for the calibration inner loop
# (docs/calibration_redesign_memo.md, Part 3 and Part 5.2).
#
# The boosters of the inner loop (care alpha^C, employment alpha^E) are grown
# with xgboost, then converted to plain R tables: for every tree, the split
# feature, split value and child node of each node, and a separate matrix of
# leaf values. All predictions go through these tables, so that
#   - the fitted object does not need xgboost to predict;
#   - the tree STRUCTURE (splits) and the LEAF VALUES are separate objects,
#     which is what the frozen-structure refits of the outer loop need
#     (Part 5.2: keep the splits, refit the leaf values by Newton steps);
#   - the constants contraction (Step 4) and every later prediction use the
#     same margins, so the exactness of Step 4 carries over to prediction.
# (xgboost 1.7's predleaf cannot be restricted to a range of rounds and the R
# package has no booster slicing, so the replay needs its own traversal.)
#
# Tree order is xgboost's: tree j (0-based) belongs to round floor(j / G) and
# output group (class) j %% G, where G is the number of classes.
#
# Called from: fit_calibration_care.R, fit_calibration_employment.R
#------------------------------------------------------------------------------



calib_float32 <- function(x) {

  #----------------------------------------------------------------------------
  # Round doubles to single precision (xgboost stores features and split
  # values as float32 and compares in float32; rounding both sides makes the
  # R traversal agree with xgboost at ties).
  #
  # Params:
  #   - x (dbl vec or matrix): values
  #
  # Returns: (dbl) values rounded to float32, same shape
  #----------------------------------------------------------------------------

  out <- readBin(writeBin(as.numeric(x), raw(), size = 4), 'double', size = 4, n = length(x))
  attributes(out) <- attributes(x)
  out
}



calib_extract_trees <- function(booster, feature_names, n_class) {

  #----------------------------------------------------------------------------
  # Convert an xgboost booster into a tree table (structure) and a leaf-value
  # matrix.
  #
  # Params:
  #   - booster (xgb.Booster): trained booster (gbtree)
  #   - feature_names (chr vec): design-matrix column names, in order
  #   - n_class (int): number of output groups (classes)
  #
  # Returns: (list) With elements
  #   - structure (list): feature (n_nodes x n_trees int; column index in the
  #     design, 0 = leaf), split (dbl), yes / no / missing (int child node
  #     ids, 0-based), n_trees (int), n_class (int), n_rounds (int),
  #     max_depth (int), feature_names (chr vec), booster_raw (raw: the
  #     booster, used only for fast leaf lookup by xgboost's predleaf; the
  #     tables define the splits)
  #   - leafval (dbl matrix): n_nodes x n_trees leaf values (0 at internal
  #     nodes)
  #----------------------------------------------------------------------------

  dt <- xgboost::xgb.model.dt.tree(feature_names = feature_names, model = booster)
  n_trees <- max(dt$Tree) + 1L
  n_nodes <- max(dt$Node) + 1L

  node_of <- function(id) as.integer(sub('^[0-9]+-', '', id))

  feature <- matrix(0L, n_nodes, n_trees)
  split   <- matrix(0,  n_nodes, n_trees)
  yes     <- matrix(0L, n_nodes, n_trees)
  no      <- matrix(0L, n_nodes, n_trees)
  miss    <- matrix(0L, n_nodes, n_trees)
  leafval <- matrix(0,  n_nodes, n_trees)

  idx <- cbind(dt$Node + 1L, dt$Tree + 1L)
  is_leaf <- dt$Feature == 'Leaf'
  leafval[idx[is_leaf, , drop = FALSE]] <- dt$Quality[is_leaf]

  internal <- which(!is_leaf)
  if (length(internal) > 0) {
    fidx <- match(dt$Feature[internal], feature_names)
    if (anyNA(fidx)) {
      stop('calib_extract_trees: booster splits on features not in feature_names (',
           paste(unique(dt$Feature[internal][is.na(fidx)]), collapse = ', '), ').')
    }
    ii <- idx[internal, , drop = FALSE]
    feature[ii] <- fidx
    split[ii]   <- calib_float32(dt$Split[internal])
    yes[ii]     <- node_of(dt$Yes[internal])
    no[ii]      <- node_of(dt$No[internal])
    miss[ii]    <- node_of(dt$Missing[internal])
  }

  # Traversal bound: a tree with n_nodes nodes is at most (n_nodes - 1) / 2
  # levels deep; the traversal loop stops early once every row is at a leaf
  list(
    structure = list(feature = feature, split = split, yes = yes, no = no, missing = miss,
                     n_trees = n_trees, n_class = as.integer(n_class),
                     n_rounds = as.integer(n_trees %/% n_class),
                     max_depth = max(1L, (n_nodes - 1L) %/% 2L), feature_names = feature_names,
                     booster_raw = xgboost::xgb.save.raw(booster)),
    leafval = leafval
  )
}



calib_tree_leaves <- function(structure, x, trees, x_float32 = FALSE, kernels = NULL, x_t = NULL) {

  #----------------------------------------------------------------------------
  # Leaf node of every row in the given trees (xgboost's rule: go to 'yes'
  # when x < split, 'missing' when x is NA, else 'no'). Vectorized over rows
  # and trees together.
  #
  # Params:
  #   - structure (list): tree table from calib_extract_trees()
  #   - x (dbl matrix): design matrix with structure$feature_names columns
  #   - trees (int vec): 1-based tree indices
  #   - x_float32 (lgl): x is already rounded by calib_float32() (callers
  #     that traverse the same x many times round it once)
  #   - kernels (list): calib_care_kernels() for the compiled traversal, or
  #     NULL (R code; same leaf ids)
  #   - x_t (dbl matrix): t(calib_float32(x)), optional, for the compiled
  #     traversal (callers that traverse the same x many times)
  #
  # Returns: (int matrix) n_rows x length(trees) leaf node ids (0-based)
  #----------------------------------------------------------------------------

  if (!is.null(kernels)) {
    if (is.null(x_t)) x_t <- t(if (x_float32) x else calib_float32(x))
    return(kernels$tree_leaves(structure$feature, structure$split, structure$yes, structure$no,
                               structure$missing, x_t, as.integer(trees), kernels$threads %||% 1L))
  }
  if (!x_float32) x <- calib_float32(x)
  n <- nrow(x)
  nt <- length(trees)
  nn <- nrow(structure$feature)
  base <- rep((as.integer(trees) - 1L) * nn, each = n)
  rows <- rep(seq_len(n), times = nt)
  node <- integer(n * nt)
  for (d in seq_len(structure$max_depth)) {
    li <- base + node + 1L
    f <- structure$feature[li]
    inner <- which(f > 0L)
    if (length(inner) == 0) break
    li <- li[inner]
    xv <- x[rows[inner] + (f[inner] - 1L) * n]
    nxt <- structure$no[li]
    go_yes <- which(xv < structure$split[li])
    nxt[go_yes] <- structure$yes[li][go_yes]
    na <- which(is.na(xv))
    if (length(na) > 0) nxt[na] <- structure$missing[li][na]
    node[inner] <- nxt
  }
  matrix(node, n, nt)
}



calib_tree_margin <- function(structure, leafval, x, max_cells = 4e6, kernels = NULL) {

  #----------------------------------------------------------------------------
  # Sum of leaf values by class (the booster margin without base score or
  # base margin). Leaf ids come from xgboost's predleaf when the structure
  # carries the booster (same splits, float32 comparisons as the R
  # traversal), otherwise from calib_tree_leaves().
  #
  # Params:
  #   - structure (list): tree table from calib_extract_trees(), or NULL (no
  #     trees: zero margin)
  #   - leafval (dbl matrix): leaf values (n_nodes x n_trees)
  #   - x (dbl matrix): design matrix
  #   - max_cells (dbl): rows x trees traversed per chunk (memory bound)
  #   - kernels (list): calib_care_kernels() for the compiled traversal
  #     (same leaf ids; sums in the same order and precision as the
  #     predleaf path), or NULL
  #
  # Returns: (dbl matrix) n_rows x n_class margins
  #----------------------------------------------------------------------------

  if (is.null(structure)) return(NULL)
  G <- structure$n_class
  n <- nrow(x)
  nn <- nrow(structure$feature)
  if (!is.null(kernels)) {
    return(kernels$tree_margin(structure$feature, structure$split, structure$yes, structure$no,
                               structure$missing, leafval, t(calib_float32(x)), as.integer(G),
                               kernels$threads %||% 1L))
  }
  out <- matrix(0, n, G)
  # Fast path: leaf ids of all trees from xgboost (C++), in row chunks
  if (!is.null(structure$booster_raw)) {
    bst <- xgboost::xgb.load.raw(structure$booster_raw, as_booster = TRUE)
    T_all <- structure$n_trees
    cls <- (seq_len(T_all) - 1L) %% G + 1L
    chunk_rows <- max(1L, as.integer(max_cells %/% T_all))
    for (i0 in seq(1L, n, by = chunk_rows)) {
      rows <- i0:min(n, i0 + chunk_rows - 1L)
      lf <- predict(bst, xgboost::xgb.DMatrix(x[rows, , drop = FALSE]), predleaf = TRUE)
      lf <- matrix(lf, length(rows), T_all)
      vals <- matrix(leafval[rep((seq_len(T_all) - 1L) * nn, each = length(rows)) + as.vector(lf) + 1L],
                     length(rows), T_all)
      for (k in seq_len(G)) {
        out[rows, k] <- rowSums(vals[, cls == k, drop = FALSE])
      }
    }
    return(out)
  }

  chunk_rounds <- max(1L, as.integer(max_cells %/% (as.numeric(n) * G)))
  x <- calib_float32(x)
  for (r0 in seq(1L, structure$n_rounds, by = chunk_rounds)) {
    r1 <- min(structure$n_rounds, r0 + chunk_rounds - 1L)
    trees <- ((r0 - 1L) * G + 1L):(r1 * G)
    lf <- calib_tree_leaves(structure, x, trees, x_float32 = TRUE)
    vals <- matrix(leafval[rep((trees - 1L) * nn, each = n) + as.vector(lf) + 1L], n, length(trees))
    cls <- (trees - 1L) %% G + 1L
    for (k in seq_len(G)) {
      out[, k] <- out[, k] + rowSums(vals[, cls == k, drop = FALSE])
    }
  }
  out
}



calib_round_leaf_values <- function(structure, leaves, grad, hess, eta, reg_lambda, kernels = NULL) {

  #----------------------------------------------------------------------------
  # One Newton step on fixed splits: the leaf values of the trees of one
  # boosting round, as xgboost computes them (w = -eta G / (H + reg_lambda),
  # G and H summed over the rows in the leaf; no L1 penalty).
  #
  # Params:
  #   - structure (list): tree table
  #   - leaves (int matrix): n_rows x n_class leaf ids of this round's trees
  #   - grad, hess (dbl matrix): n_rows x n_class gradient and hessian of the
  #     loss (to be minimized) at the current margins
  #   - eta (dbl): learning rate
  #   - reg_lambda (dbl): L2 penalty on leaf values
  #   - kernels (list): calib_care_kernels() for the compiled step (same
  #     sums in the same order), or NULL
  #
  # Returns: (list) leafval (n_nodes x n_class new leaf values for these
  #   trees) and delta (n_rows x n_class margin increments)
  #----------------------------------------------------------------------------

  G <- structure$n_class
  n_nodes <- nrow(structure$feature)
  if (!is.null(kernels)) {
    storage.mode(leaves) <- 'integer'
    return(kernels$round_leaf_values(leaves, grad, hess, as.integer(n_nodes), eta, reg_lambda))
  }
  vals <- matrix(0, n_nodes, G)
  delta <- matrix(0, nrow(grad), G)
  for (k in seq_len(G)) {
    node <- leaves[, k]
    gs <- rowsum(grad[, k], node, reorder = TRUE)
    hs <- rowsum(hess[, k], node, reorder = TRUE)
    ids <- as.integer(rownames(gs))
    v <- -eta * gs[, 1] / (hs[, 1] + reg_lambda)
    vals[ids + 1L, k] <- v
    delta[, k] <- vals[node + 1L, k]
  }
  list(leafval = vals, delta = delta)
}
