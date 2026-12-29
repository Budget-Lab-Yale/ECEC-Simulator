get_wedge_by_hours <- function() {

  #----------------------------------------------------------------------------
  # Returns the --wedge-by-hours setting of this run: 'off' (default),
  # 'scaled' or 'separate'. Read from the global set by the command line;
  # 'off' when the global does not exist (tests, interactive use).
  #
  # Params: none
  #
  # Returns: (chr) 'off', 'scaled' or 'separate'
  #----------------------------------------------------------------------------

  mode <- get0('wedge_by_hours', envir = globalenv(), ifnotfound = NULL)
  if (is.null(mode)) return('off')
  if (!mode %in% c('off', 'scaled', 'separate')) {
    stop('Unknown --wedge-by-hours setting \'', mode, '\'. Use off (default), scaled or separate.')
  }
  mode
}
