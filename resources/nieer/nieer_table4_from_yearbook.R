#------------------------------------------------------------------------------
# nieer_table4_from_yearbook.R -- NIEER State of Preschool Table 4 (pre-K +
# special education; + Head Start; ages 3, 4) in 2018-19 file layout.
# hs_unduplicated = 1 where row carries dagger (unduplicated HS count).
#
# Input: text of Table 4 page, `pdftotext -raw -enc UTF-8 -f 26 -l 26
#   resources/nieer/US_NIEER__state_of_preschool_yearbook__2024.pdf t4.txt`
#   (2024 yearbook: page 26)
# Usage: Rscript resources/nieer/nieer_table4_from_yearbook.R t4.txt \
#   resources/nieer/US_NIEER__prek_and_head_start_enrollment_age_3_4__2023-24.csv
#------------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
x <- suppressWarnings(readLines(args[1], encoding = 'UTF-8'))
ab <- c(setNames(state.abb, state.name), 'District of Columbia' = 'DC')
rows <- list()
for (l in x) {
  m <- regmatches(l, regexec('^([A-Za-z .]+?)([*,\u2020 ]*)\\s+([0-9,]+) [0-9.]+% ([0-9,]+) [0-9.]+% ([0-9,]+) [0-9.]+% ([0-9,]+) [0-9.]+%$', l))[[1]]
  if (!length(m) || !m[2] %in% names(ab)) next
  n <- as.numeric(gsub(',', '', m[4:7]))
  rows[[length(rows) + 1]] <- data.frame(state = ab[[m[2]]], prek_sped_age3 = n[1], prek_sped_age4 = n[2],
    prek_sped_hs_age3 = n[3], prek_sped_hs_age4 = n[4], hs_unduplicated = as.integer(grepl('\u2020', m[3])))
}
d <- do.call(rbind, rows); d <- d[order(d$state), ]
stopifnot(nrow(d) == 51, !anyDuplicated(d$state))
cat('daggers', sum(d$hs_unduplicated), '\n')
con <- file(args[2], 'wb'); write.csv(d, con, row.names = FALSE, quote = FALSE); close(con)
