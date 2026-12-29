get_hours_wedges <- function(parent_units_df, type = NULL) {

  #----------------------------------------------------------------------------
  # Part-time and full-time price wedges of parent units, from the columns
  # price_wedge_pt.<type> and price_wedge_ft.<type> that
  # compute_price_wedge_cache() adds with --wedge-by-hours scaled or separate.
  # NULL when the parent units do not carry them (option off, or
  # --no-price-wedge): the cost functions then use the pooled wedge at any
  # hours.
  #
  # Params:
  #   - parent_units_df (df): Parent units, with or without the columns
  #   - type (chr or NULL): one care type (e.g. 'other_paid') or NULL for the
  #       three market types (center_low, center_high, home)
  #
  # Returns: (list or NULL) pt and ft; each a wedge vector (one type) or a
  #   list of wedge vectors center_low, center_high, home
  #----------------------------------------------------------------------------

  types <- if (is.null(type)) c('center_low', 'center_high', 'home') else type
  cols  <- as.vector(outer(c('price_wedge_pt.', 'price_wedge_ft.'), types, paste0))
  has   <- cols %in% names(parent_units_df)
  if (!any(has)) return(NULL)
  if (!all(has)) {
    stop('get_hours_wedges: parent units carry only some of the hours-specific wedge columns (missing: ',
         paste(cols[!has], collapse = ', '), ')')
  }

  lapply(c(pt = 'pt', ft = 'ft'), function(h) {
    if (!is.null(type)) return(parent_units_df[[paste0('price_wedge_', h, '.', type)]])
    lapply(setNames(nm = types), function(t) parent_units_df[[paste0('price_wedge_', h, '.', t)]])
  })
}
