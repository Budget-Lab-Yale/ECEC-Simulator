#------------------------------------------------------------------------------
# test_excel_style_queue.R
#
# The batched cell styles of the Excel summaries (excel_style_queue.R) give
# the workbook that cell-by-cell addStyle() calls give: same values, same
# style in every cell, also when a cell is styled twice or other styling is
# interleaved.
#------------------------------------------------------------------------------



cell_style_map <- function(path) {

  #----------------------------------------------------------------------------
  # The style of every styled cell of a saved workbook.
  #
  # Params:
  #   - path (chr): xlsx file
  #
  # Returns: (chr vec) one description of the style's fields per cell, named
  #   by sheet, row and column, sorted by name
  #----------------------------------------------------------------------------

  wb <- openxlsx::loadWorkbook(path)
  out <- character(0)
  for (so in wb$styleObjects) {
    fields <- names(so$style$getRefClass()$fields())
    desc <- paste(vapply(fields, function(f) paste0(f, '=', paste(format(unlist(so$style[[f]])), collapse = ',')),
                         character(1)), collapse = ';')
    cells <- paste(so$sheet, so$rows, so$cols, sep = '|')
    out[cells] <- desc
  }
  out[order(names(out))]
}



test_that('queued cell styles give the same workbook as cell-by-cell styles', {
  skip_if_not_installed('openxlsx')
  styles <- list(
    number = openxlsx::createStyle(numFmt = '#,##0', halign = 'right', border = 'TopBottomLeftRight'),
    pct    = openxlsx::createStyle(numFmt = '0.0%', halign = 'right'),
    text   = openxlsx::createStyle(halign = 'left', fontColour = '#666666'),
    head   = openxlsx::createStyle(textDecoration = 'bold', fgFill = '#F2F2F2', halign = 'center')
  )

  # A script of writes: cells, repeats of a cell with another style, and
  # block styling in between (header rows over cells already written)
  set.seed(3)
  ops <- list()
  for (block in 1:6) {
    sheet <- c('A', 'B')[1 + block %% 2]
    top <- 1 + (block - 1) * 4
    ops[[length(ops) + 1]] <- list(kind = 'block', sheet = sheet, rows = top, cols = 1:5, style = 'head')
    for (r in (top + 1):(top + 3)) for (cl in 1:5) {
      ops[[length(ops) + 1]] <- list(kind = 'cell', sheet = sheet, row = r, col = cl, value = runif(1) * 1000,
                                     style = sample(c('number', 'pct', 'text'), 1))
    }
    # The same cell again with another style, and a cell of an earlier block
    ops[[length(ops) + 1]] <- list(kind = 'cell', sheet = sheet, row = top + 1, col = 2, value = 7, style = 'text')
    ops[[length(ops) + 1]] <- list(kind = 'cell', sheet = sheet, row = top + 1, col = 2, value = 8, style = 'pct')
    ops[[length(ops) + 1]] <- list(kind = 'cell', sheet = 'A', row = 2, col = 5, value = block, style = 'number')
    # Block styling over cells just written
    ops[[length(ops) + 1]] <- list(kind = 'block', sheet = sheet, rows = top + 3, cols = 4:5, style = 'head')
  }

  build <- function(queued) {
    wb <- openxlsx::createWorkbook()
    openxlsx::addWorksheet(wb, 'A')
    openxlsx::addWorksheet(wb, 'B')
    queue <- new_excel_style_queue(wb)
    n_calls <- 0
    for (op in ops) {
      if (op$kind == 'cell') {
        openxlsx::writeData(wb, op$sheet, op$value, startRow = op$row, startCol = op$col)
        if (queued) {
          queue$add(op$sheet, styles[[op$style]], op$row, op$col)
        } else {
          openxlsx::addStyle(wb, op$sheet, styles[[op$style]], rows = op$row, cols = op$col)
        }
      } else {
        if (queued) queue$flush()
        openxlsx::addStyle(wb, op$sheet, styles[[op$style]], rows = op$rows, cols = op$cols, gridExpand = TRUE)
      }
    }
    if (queued) queue$flush()
    path <- tempfile(fileext = '.xlsx')
    openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
    list(path = path, n_style_records = length(wb$styleObjects))
  }

  one_by_one <- build(queued = FALSE)
  batched <- build(queued = TRUE)
  on.exit(unlink(c(one_by_one$path, batched$path)), add = TRUE)

  map_a <- cell_style_map(one_by_one$path)
  map_b <- cell_style_map(batched$path)
  expect_gt(length(map_a), 80)
  expect_identical(map_b, map_a)
  for (sheet in c('A', 'B')) {
    expect_identical(openxlsx::read.xlsx(batched$path, sheet = sheet, colNames = FALSE),
                     openxlsx::read.xlsx(one_by_one$path, sheet = sheet, colNames = FALSE))
  }
  # Fewer style records is where the time goes
  expect_lt(batched$n_style_records, one_by_one$n_style_records / 2)

  # An empty queue flushes to nothing
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, 'A')
  queue <- new_excel_style_queue(wb)
  queue$flush()
  expect_length(wb$styleObjects, 0)
})
