check_tax_inputs_current <- function(shell_dir, allow_old = FALSE,
                                     tax_shells_cfg = 'config/tax_shells.yaml') {

  #----------------------------------------------------------------------------
  # Stops run when the configured Affordability-Index income folder
  # (affordability_index.live in config/tax_shells.yaml, falling back to
  # live_path in source_run.csv) no longer matches the run that built the tax
  # shells and crosswalks. Record = <shell_dir>/source_run.csv, written by
  # src/tax_shells/finish.py: one row per input file
  # (year, file, live_path, size, mtime, md5). Size + mtime match -> current.
  # Else md5 decides (touch or copy w/o content change passes). Watched folder
  # unreadable (not on Bouchet, no access) or no record -> warning only.
  #
  # Params:
  #   - shell_dir (chr): tax-shell folder of one base year (get_tax_shell_dir())
  #   - allow_old (lgl): TRUE -> warn instead of stop (--allow-old-tax-inputs,
  #     e.g. rerunning past results)
  #   - tax_shells_cfg (chr): path to tax_shells.yaml; when present with
  #     affordability_index$live, overrides source_run.csv's recorded live_path
  #     so retargeting live to a stable folder applies to existing shells too
  #
  # Returns: (lgl) TRUE if checked and current, FALSE if not checked or
  #   stale w/ allow_old, invisibly
  #----------------------------------------------------------------------------

  record_file <- file.path(shell_dir, 'source_run.csv')
  if (!file.exists(record_file)) {
    warning('Tax inputs not checked against John Iselin\'s newest income run: no ', record_file,
            '. src/tax_shells/finish.py writes it (Bouchet).')
    return(invisible(FALSE))
  }

  rec <- read.csv(record_file, stringsAsFactors = FALSE)
  check_paths <- rec$live_path
  if (!is.null(tax_shells_cfg) && nzchar(tax_shells_cfg) && file.exists(tax_shells_cfg)) {
    cfg_live <- yaml::read_yaml(tax_shells_cfg)$affordability_index$live
    if (!is.null(cfg_live) && nzchar(cfg_live) && all(c('year', 'file') %in% names(rec))) {
      check_paths <- file.path(cfg_live, rec$year, rec$file)
    }
  }

  if (!all(file.exists(check_paths))) {
    warning('Tax inputs not checked against John Iselin\'s newest income run: cannot read ',
            paste(check_paths[!file.exists(check_paths)], collapse = ', '),
            '. Run on Bouchet to check.')
    return(invisible(FALSE))
  }

  info    <- file.info(check_paths)
  same_fp <- info$size == rec$size & abs(as.numeric(info$mtime) - rec$mtime) < 1
  # md5 only for files whose size or mtime moved
  changed <- rep(FALSE, nrow(rec))
  if (any(!same_fp)) {
    changed[!same_fp] <- unname(tools::md5sum(check_paths[!same_fp])) != rec$md5[!same_fp]
  }

  if (!any(changed)) {
    cat(sprintf('  Tax inputs current: John Iselin\'s income run %s (%d files, %s)\n',
                rec$run[1], nrow(rec), paste(sort(unique(rec$year)), collapse = ', ')))
    return(invisible(TRUE))
  }

  msg <- paste0(
    'John Iselin\'s production income run changed since the tax shells and crosswalks were built from ',
    rec$run[1], '. Changed files:\n',
    paste0('  ', check_paths[changed], ' (now ', format(info$mtime[changed], '%Y-%m-%d %H:%M'), ')', collapse = '\n'),
    '\nRebuild both from his newest run: snapshot it, then src/misc/make_tax_unit_crosswalk.R for each year ',
    'and the tax shells (src/tax_shells/README.md), and point Tax-Shells in config/default_paths.yaml and the ',
    'crosswalk name in 1b at the new files. To rerun with the old inputs on purpose, add --allow-old-tax-inputs.'
  )
  if (allow_old) {
    warning(msg)
    return(invisible(FALSE))
  }
  stop(msg)
}
