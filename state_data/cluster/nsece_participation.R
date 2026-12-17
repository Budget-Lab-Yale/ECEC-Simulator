#------------------------------------------------------------------------------
# nsece_participation.R -- national NSECE participation quantities from 1a's
# own processed tables (estimation/data/nsece_{children,providers}_<year>.csv),
# so every 1a care rule (usual-week hours, 2024 typical-week households,
# reweighting) applies as the simulator applies it.
#
# Children 0-4 (age in years from age_months), child weights:
#   A    any regular non-K-8 provider w/ positive hours (simulator universe)
#   B    A w/ total non-K-8 hours >= 10 (NSCH k6q20 threshold)
#   universe_ratio = A / B        (00_build_demand_targets.R step 1)
#   rate_A, rate_B = A, B over all children 0-4
#   short_share_of_pt = A w/ total < 10 over A w/ primary-type hours < 20
# Primary type: 02_derive_nsece_constants.R ranking (paid center > unpaid
# center > paid home > other paid > unpaid home > other unpaid), hours summed
# within type first.
#
# 2024 base year: state rate = NSCH 2016-19 pool x rate_B(2024) / rate_B(2019)
# (docs/state_level_analysis.md sec. 14, fill test 18e).
#
# Usage (repo root, cluster -- licensed microdata):
#   Rscript state_data/cluster/nsece_participation.R <iface_2019> <iface_2024> <out.csv>
#------------------------------------------------------------------------------

suppressPackageStartupMessages({ library(data.table) })

PRIORITY <- c('Center-Based', 'Unpaid Center-Based', 'Paid Home-Based',
              'Other Paid', 'Unpaid Home-Based', 'Other Unpaid')



nsece_quantities <- function(iface, year) {

  #----------------------------------------------------------------------------
  # Params: iface (chr): interface dir; year (int): NSECE year
  # Returns: (data.table) year, quantity, value, records
  #----------------------------------------------------------------------------

  dd <- file.path(iface, 'estimation', 'data')
  ch <- fread(file.path(dd, paste0('nsece_children_', year, '.csv')))
  pr <- fread(file.path(dd, paste0('nsece_providers_', year, '.csv')))
  ch <- ch[!is.na(age_months) & age_months >= 0 & floor(age_months / 12) <= 4 & child_weight > 0,
           .(hh_id, child_id, child_weight)]
  pr <- pr[regular %in% 1 & !is.na(hours) & hours > 0 & !is_k8 & !is.na(ecec_choice) &
             !ecec_choice %in% c('K-8', 'Parent Only')]
  pr[, type := fifelse(ecec_choice %in% c('Low-Priced Center-Based', 'High-Priced Center-Based'),
                       'Center-Based', ecec_choice)]
  bad <- setdiff(unique(pr$type), PRIORITY)
  if (length(bad)) stop('unknown ecec_choice: ', paste(bad, collapse = ', '))

  by_type <- pr[, .(hours = sum(hours)), by = .(hh_id, child_id, type)]
  by_type[, rank := match(type, PRIORITY)]
  setorder(by_type, hh_id, child_id, rank)
  prim <- by_type[, .(total = sum(hours), prim_hours = hours[1], prim_type = type[1]),
                  by = .(hh_id, child_id)]
  a <- merge(ch, prim, by = c('hh_id', 'child_id'))

  w_all <- sum(ch$child_weight)
  w_a   <- sum(a$child_weight)
  w_b   <- sum(a$child_weight[a$total >= 10])
  pt    <- a$prim_hours < 20
  data.table(year = year,
             quantity = c('children_0_4', 'rate_A', 'rate_B', 'universe_ratio',
                          'short_share_of_pt'),
             value = c(w_all, w_a / w_all, w_b / w_all, w_a / w_b,
                       sum(a$child_weight[a$total < 10]) / sum(a$child_weight[pt])),
             records = c(nrow(ch), nrow(a), sum(a$total >= 10), nrow(a), sum(pt)))
}



main <- function() {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) != 3) stop('usage: nsece_participation.R <iface_2019> <iface_2024> <out.csv>')
  out <- rbind(nsece_quantities(args[1], 2019L), nsece_quantities(args[2], 2024L))
  r <- out[quantity == 'rate_B']
  out <- rbind(out, data.table(year = 2024L, quantity = 'rate_B_change_from_2019',
                               value = r[year == 2024, value] / r[year == 2019, value],
                               records = NA_integer_))
  print(out, digits = 10)
  fwrite(out, args[3])
}



if (sys.nframe() == 0) main()
