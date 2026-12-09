check_tax_inputs_current <- function(donor_dir, allow_old = FALSE) {

  #----------------------------------------------------------------------------
  # Stops run when John Iselin's production income run (Affordability-Index
  # data/interim/weights_census/income/<year>) no longer matches run that
  # built tax donors, crosswalks -- i.e. he promoted newer run, inputs need
  # rebuild. Record = <donor_dir>/source_run.csv, written by
  # make_acs_puf_tax_donors.R record stage: one row per input file
  # (year, file, live_path, size, mtime, md5). Size + mtime match -> current.
  # Else md5 decides (touch w/o content change passes). Live folder
  # unreadable (not on Bouchet, no access) or no record (older donor folders)
  # -> warning only (Anna, 2026-12-08: inputs always from John's newest run).
  #
  # Params:
  #   - donor_dir (chr): tax donor folder (Tax-Simulator dependency)
  #   - allow_old (lgl): TRUE -> warn instead of stop (--allow-old-tax-inputs,
  #     e.g. rerunning past results)
  #
  # Returns: (lgl) TRUE if checked and current, FALSE if not checked or
  #   stale w/ allow_old, invisibly
  #----------------------------------------------------------------------------

  record_file <- file.path(donor_dir, 'source_run.csv')
  if (!file.exists(record_file)) {
    warning('Tax inputs not checked against John Iselin\'s newest income run: no ', record_file,
            '. Write it with Rscript src/misc/make_acs_puf_tax_donors.R record (Bouchet).')
    return(invisible(FALSE))
  }

  rec <- read.csv(record_file, stringsAsFactors = FALSE)
  if (!all(file.exists(rec$live_path))) {
    warning('Tax inputs not checked against John Iselin\'s newest income run: cannot read ',
            paste(rec$live_path[!file.exists(rec$live_path)], collapse = ', '),
            '. Run on Bouchet to check.')
    return(invisible(FALSE))
  }

  info    <- file.info(rec$live_path)
  same_fp <- info$size == rec$size & abs(as.numeric(info$mtime) - rec$mtime) < 1
  # md5 only for files whose size or mtime moved
  changed <- rep(FALSE, nrow(rec))
  if (any(!same_fp)) {
    changed[!same_fp] <- unname(tools::md5sum(rec$live_path[!same_fp])) != rec$md5[!same_fp]
  }

  if (!any(changed)) {
    cat(sprintf('  Tax inputs current: John Iselin\'s income run %s (%d files, %s)\n',
                rec$run[1], nrow(rec), paste(sort(unique(rec$year)), collapse = ', ')))
    return(invisible(TRUE))
  }

  msg <- paste0(
    'John Iselin\'s production income run changed since the tax donors and crosswalks were built from ',
    rec$run[1], '. Changed files:\n',
    paste0('  ', rec$live_path[changed], ' (now ', format(info$mtime[changed], '%Y-%m-%d %H:%M'), ')', collapse = '\n'),
    '\nRebuild both from his newest run: snapshot it, then src/misc/make_tax_unit_crosswalk.R for each year ',
    'and src/misc/make_acs_puf_tax_donors.R (prep, calc, merge, check, record), and point Tax-Simulator in ',
    'config/default_paths.yaml and the crosswalk name in 1b at the new files. To rerun with the old inputs on ',
    'purpose, add --allow-old-tax-inputs.'
  )
  if (allow_old) {
    warning(msg)
    return(invisible(FALSE))
  }
  stop(msg)
}
