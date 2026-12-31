get_wedge_by_hours <- function() {

  #----------------------------------------------------------------------------
  # Returns the --wedge-by-hours setting of this run: 'scaled' (the command
  # line's default: a part-time and a full-time price wedge per family and
  # care type) or 'off' (one wedge at any hours). Read from the global set by
  # the command line; 'off' when the global does not exist (unit tests and
  # helpers called outside main.R, which carry no hours-specific factors).
  #
  # Params: none
  #
  # Returns: (chr) 'off' or 'scaled'
  #----------------------------------------------------------------------------

  mode <- get0('wedge_by_hours', envir = globalenv(), ifnotfound = NULL)
  if (is.null(mode)) return('off')
  if (!mode %in% c('off', 'scaled')) {
    stop('Unknown --wedge-by-hours setting \'', mode, '\'. Use scaled (default) or off.')
  }
  mode
}
