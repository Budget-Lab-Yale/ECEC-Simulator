#------------------------------------------------------------------------------
# ccd_prek_by_county.R -- CCD public-school pre-K membership by county, one
# school year, in 2018-19 file layout (state, county_fips, county_name,
# pk_enrollment).
#
# Inputs (not shipped -- NCES CCD, EDGE download pages):
#   --membership  CCD school membership file, long form (ccd_sch_052_<yy>_l_*.zip
#                 or its .csv): GRADE 'Pre-Kindergarten', TOTAL_INDICATOR
#                 'Subtotal 4 - By Grade', STUDENT_COUNT -- one row per school
#   --edge        NCES EDGE public-school geocodes, same school year
#                 (EDGE_GEOCODE_PUBLICSCH_<yy>.zip or its table): NCESSCH ->
#                 CNTY (5-digit county FIPS), NMCNTY
# Schools w/out a geocode: listed, dropped (count printed). Negative or
# missing counts (CCD reserve codes) dropped.
#
# Writes resources/ccd/US_CCD__public_school_prekindergarten_children_by_county__<sy>.csv
#
# Usage (repo root):
#   Rscript resources/ccd/ccd_prek_by_county.R --sy 2023-24 --membership <file> --edge <file>
#------------------------------------------------------------------------------

suppressPackageStartupMessages({ library(dplyr); library(data.table) })
source('state_data/code/shared_setup.R')



read_any <- function(path, select = NULL) {

  #----------------------------------------------------------------------------
  # Reads a csv/txt or the first csv/txt/xlsx inside a zip.
  #
  # Params: path (chr); select (chr vec|NULL) columns kept
  # Returns: (data.table) all character
  #----------------------------------------------------------------------------

  if (grepl('\\.zip$', path, ignore.case = TRUE)) {
    td <- tempfile(); dir.create(td)
    m <- utils::unzip(path, list = TRUE)$Name
    m <- m[grepl('\\.(csv|txt|xlsx)$', m, ignore.case = TRUE)]
    if (!length(m)) stop('no csv/txt/xlsx in ', path)
    utils::unzip(path, files = m[1], exdir = td)
    path <- file.path(td, m[1])
  }
  if (grepl('\\.xlsx$', path, ignore.case = TRUE)) {
    d <- data.table::as.data.table(readxl::read_excel(path, col_types = 'text'))
    return(if (is.null(select)) d else d[, ..select])
  }
  data.table::fread(path, select = select, colClasses = 'character', showProgress = FALSE)
}



main <- function(args = commandArgs(trailingOnly = TRUE)) {
  sy  <- cli_value('--sy', args = args)
  mem <- read_any(cli_value('--membership', args = args),
                  select = c('NCESSCH', 'ST', 'GRADE', 'TOTAL_INDICATOR', 'STUDENT_COUNT'))
  pk <- mem[GRADE == 'Pre-Kindergarten' & TOTAL_INDICATOR == 'Subtotal 4 - By Grade']
  pk[, n := suppressWarnings(as.numeric(STUDENT_COUNT))]
  bad <- pk[is.na(n) | n < 0]
  pk <- pk[!is.na(n) & n > 0]
  if (anyDuplicated(pk$NCESSCH)) stop('several pre-K rows for one school')

  geo <- read_any(cli_value('--edge', args = args))
  # EDGE .TXT: pipe-delimited, no header -- field 1 NCESSCH, 10 CNTY, 11 NMCNTY
  if (!'NCESSCH' %in% names(geo)) {
    if (grepl('^[0-9]{12}$', names(geo)[1])) geo <- rbind(as.list(names(geo)), geo, use.names = FALSE)
    data.table::setnames(geo, c(1, 10, 11), c('NCESSCH', 'CNTY', 'NMCNTY'))
  }
  need <- c('NCESSCH', 'CNTY', 'NMCNTY')
  if (!all(need %in% names(geo))) stop('EDGE file lacks ', paste(setdiff(need, names(geo)), collapse = ', '))
  geo <- unique(geo[, ..need])

  x <- merge(pk, geo, by = 'NCESSCH', all.x = TRUE)
  miss <- x[is.na(CNTY)]
  cat(sy, ': pre-K schools', nrow(pk), ', children', sum(pk$n),
      '; reserve/negative rows dropped', nrow(bad),
      '; no geocode', nrow(miss), 'schools,', sum(miss$n), 'children\n')
  out <- x[!is.na(CNTY), .(pk_enrollment = sum(n)), by = .(state = ST, county_fips = CNTY, county_name = NMCNTY)]
  setorder(out, state, county_fips)

  f <- file.path('resources', 'ccd',
                 paste0('US_CCD__public_school_prekindergarten_children_by_county__', sy, '.csv'))
  con <- file(f, 'wb'); write.csv(out, con, row.names = FALSE); close(con)
  cat('wrote', f, '--', nrow(out), 'counties,', sum(out$pk_enrollment), 'children\n')
}

if (sys.nframe() == 0) main()
