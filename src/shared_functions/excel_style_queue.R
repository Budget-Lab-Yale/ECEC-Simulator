#------------------------------------------------------------------------------
# excel_style_queue.R
#
# Cell styles of the Excel summaries, applied in batches. openxlsx keeps one
# style record per addStyle() call and goes through all of them for every new
# call and again when the workbook is saved, so styling cell by cell costs
# time that grows faster than the number of cells (most of the time of
# write_excel_summary()). The queue collects the styled cells and applies each
# style to all of its cells in one call.
#
# The workbook is the same as with cell-by-cell styling: a batch never holds
# the same cell twice (a repeat flushes first), so the order in which a
# batch's cells are styled cannot matter, and the caller flushes before any
# other addStyle() call, so the order between batches and other styling is
# kept.
#
# Called from: write_excel_summary() (4a)
#------------------------------------------------------------------------------



new_excel_style_queue <- function(wb) {

  #----------------------------------------------------------------------------
  # A queue of cell styles for one workbook.
  #
  # Params:
  #   - wb (Workbook): openxlsx workbook
  #
  # Returns: (list) With functions:
  #   - add(sheet, style, row, col): queue style for one cell
  #   - flush(): apply everything queued, one addStyle() call per sheet and
  #     style (sheets and styles in the order they were first queued)
  #----------------------------------------------------------------------------

  groups <- list()                      # each: sheet, style, rows (list), cols (list), n
  seen <- new.env(parent = emptyenv())  # cells queued since the last flush

  flush <- function() {
    for (g in groups) {
      openxlsx::addStyle(wb, g$sheet, g$style, rows = unlist(g$rows[seq_len(g$n)]),
                         cols = unlist(g$cols[seq_len(g$n)]), gridExpand = FALSE, stack = FALSE)
    }
    groups <<- list()
    seen <<- new.env(parent = emptyenv())
    invisible(NULL)
  }

  add <- function(sheet, style, row, col) {
    cell <- paste(sheet, row, col, sep = '\r')
    # The same cell styled again: apply what is queued first, so the later
    # style is the one that stays, as with cell-by-cell styling
    if (exists(cell, envir = seen, inherits = FALSE)) flush()
    assign(cell, TRUE, envir = seen)

    for (i in seq_along(groups)) {
      # Style objects are compared by identity (the caller's style list)
      if (identical(groups[[i]]$sheet, sheet) && identical(groups[[i]]$style, style)) {
        n <- groups[[i]]$n + 1L
        groups[[i]]$rows[[n]] <<- row
        groups[[i]]$cols[[n]] <<- col
        groups[[i]]$n <<- n
        return(invisible(NULL))
      }
    }
    groups[[length(groups) + 1L]] <<- list(sheet = sheet, style = style, rows = list(row), cols = list(col), n = 1L)
    invisible(NULL)
  }

  list(add = add, flush = flush)
}
