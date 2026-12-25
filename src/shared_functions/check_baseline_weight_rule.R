check_baseline_weight_rule <- function(recorded_rule, baseline_interface, year) {

  #----------------------------------------------------------------------------
  # Stops when a baseline offered for reuse (-b) was solved under another
  # rule for the simulation's weights than the current code's
  # (SIM_WEIGHT_RULE, constants.R). Baselines made before Dec 25, 2026 carry
  # no rule: their families with young children were aged with the adults'
  # growth factors and their budget totals summed child-level dollars with
  # family weights, so their employment targets were solved on another
  # population and their totals are not comparable with this run's
  # counterfactuals.
  #
  # Params:
  #   - recorded_rule (chr or NULL): weight_rule stored in the source run's
  #       baseline_equilibrium_<year>.rds (NULL: none stored, or no file)
  #   - baseline_interface (chr): the source run, for the message
  #   - year (int): simulation year, for the message
  #
  # Returns: nothing (stops on a mismatch)
  #----------------------------------------------------------------------------

  if (is.null(recorded_rule) || !identical(as.character(recorded_rule), SIM_WEIGHT_RULE)) {
    stop('Baseline interface ', baseline_interface, ' (', year, ') was solved under another rule for weights:\n',
         '  recorded: ', if (is.null(recorded_rule)) 'none (a run made before Dec 25, 2026)' else recorded_rule, '\n',
         '  this code: ', SIM_WEIGHT_RULE, '\n',
         '  The aging of family weights and the weights of the budget totals changed, so its\n',
         '  employment targets, weighted records and totals do not match this run.\n',
         '  Rerun the baseline (a run without -b) and reuse that run.')
  }
  invisible(NULL)
}
