#------------------------------------------------------------------------------
# assign_primary_care.R
#
# Each NSECE child's primary care arrangement and its weekly hours, from the
# child's provider rows. The rules are those of the per-child block this
# replaced in 1a (one dplyr pipeline per child through group_modify(), about
# 100 seconds for the survey's children); here they are applied to all
# children at once, with the same sums in the same order.
#
# Called from: 1a (NSECE enrollment)
#------------------------------------------------------------------------------



assign_primary_care <- function(children, providers, category_priority) {

  #----------------------------------------------------------------------------
  # Primary care category and hours per child.
  #
  # Rules, per child (hh_id, child_id):
  #   1. Hours by category over the child's usable provider rows: regular
  #      arrangement (regular == 1), a care category, hours > 0.
  #   2. If there are none: non-regular rostered providers (regular == 0) with
  #      a care category and at least 5 child-calendar hours (cal_hrs) count,
  #      at their calendar hours (only when providers has a cal_hrs column).
  #   3. If any category has hours: the category first in category_priority
  #      (a category not in it ranks last; ties by more hours), with its hours.
  #   4. Otherwise: no provider rows -> 'Parent Only', 0 hours; provider rows
  #      that all lack the regular flag or the category -> NA, NA; else
  #      'Parent Only', 0 hours.
  #
  # Params:
  #   - children (df): one row per child, with hh_id, child_id
  #   - providers (df): one row per child and provider: hh_id, child_id,
  #       regular, ecec_choice, hours, and cal_hrs if available
  #   - category_priority (chr vec): care categories, highest priority first
  #
  # Returns: (tibble) hh_id, child_id, ecec_choice (chr), hours (dbl), one row
  #   per child, sorted by hh_id and child_id as group_by() sorts
  #----------------------------------------------------------------------------

  joined <- children %>%
    left_join(providers %>% mutate(has_provider_info = 1L), by = c('hh_id', 'child_id'))
  has_cal <- 'cal_hrs' %in% names(joined)

  dt <- data.table::data.table(
    hh_id = joined$hh_id, child_id = joined$child_id, has_provider_info = joined$has_provider_info,
    regular = joined$regular, ecec_choice = as.character(joined$ecec_choice), hours = joined$hours,
    cal_hrs = if (has_cal) joined$cal_hrs else NA_real_
  )

  # One row per child, in group_by()'s order
  out <- joined %>%
    distinct(hh_id, child_id) %>%
    arrange(hh_id, child_id)
  # Each provider row's child (row of out), by an exact join on the two ids
  out_index <- data.table::data.table(hh_id = out$hh_id, child_id = out$child_id, child = seq_len(nrow(out)))
  prov <- dt[which(has_provider_info == 1L)]
  prov[out_index, on = c('hh_id', 'child_id'), child := i.child]

  # Hours by category. base::sum() child by child and category by category,
  # rows in their original order, as summarise(sum()) did (no grouped
  # shortcut, so no last digit can move). keyby sorts the categories as
  # group_by() does (C locale)
  regular_rows <- prov[which(regular == 1 & !is.na(ecec_choice) & hours > 0)]
  hours_regular <- regular_rows[, .(hours = as.numeric(base::sum(hours))), keyby = .(child, ecec_choice)]
  hours_calendar <- hours_regular[0]
  if (has_cal) {
    calendar_rows <- prov[which(regular == 0 & !is.na(ecec_choice) & cal_hrs >= 5)]
    calendar_rows <- calendar_rows[!child %in% hours_regular$child]
    hours_calendar <- calendar_rows[, .(hours = as.numeric(base::sum(cal_hrs))), keyby = .(child, ecec_choice)]
  }
  category_hours <- rbind(hours_regular, hours_calendar)

  # Highest priority, then most hours; unknown categories last (arrange()
  # puts NA last); remaining ties keep the category order
  category_hours[, priority := match(ecec_choice, category_priority)]
  category_hours <- category_hours[order(child, is.na(priority), priority, -hours)]
  best <- category_hours[!duplicated(child)]

  n_children <- nrow(out)
  ecec_choice <- rep('Parent Only', n_children)
  hours <- rep(0, n_children)

  # Provider rows, but none with both the regular flag and a category: NA
  n_prov <- tabulate(prov$child, nbins = n_children)
  n_defined <- tabulate(prov$child[!(is.na(prov$regular) | is.na(prov$ecec_choice))], nbins = n_children)
  undefined <- n_prov > 0 & n_defined == 0
  ecec_choice[undefined] <- NA_character_
  hours[undefined] <- NA_real_

  ecec_choice[best$child] <- best$ecec_choice
  hours[best$child] <- best$hours

  out$ecec_choice <- ecec_choice
  out$hours <- hours
  tibble::as_tibble(out)
}
