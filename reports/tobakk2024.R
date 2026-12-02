
library(data.table)
library(torr)

# totp <- "O:\\Prosjekt\\Rusdata\\Rusunders24okelsen\\Datasets\\Rusus_2025\\rus2025_v3" #
# totf <- "rus2025_fhi_hdir.csv"                                                      #
#                                                                                     #
# tot <- fread(file.path(totp, totf))                                                 #

source("https://raw.githubusercontent.com/folkehelsestats/rusus/refs/heads/main/folder-path.R")
source("https://raw.githubusercontent.com/folkehelsestats/rusus/refs/heads/main/setup.R")

# source("https://raw.githubusercontent.com/folkehelsestats/toir/refs/heads/main/unodc/fun-weighted-unweighted-ci.R")
source("https://raw.githubusercontent.com/folkehelsestats/toir/refs/heads/main/reports/functions/fun-weighted-ci-total.R")
source("https://raw.githubusercontent.com/folkehelsestats/toa/refs/heads/main/rusund/functions/fun-percent-weighted.R")

## -----------------------------------------
## 2025 data
## -----------------
dt24 <- readRDS(file.path(Rususdata, "Rusus_2024", "rus2024.rds"))
setDT(dt24)

setnames(dt24, names(dt24), tolower(names(dt24)))

dt24[, vekt1 := vekt]
dt24[, vekt := gsub(",", ".", vekt)]
dt24[, vekt := as.numeric((vekt))]


# Populasjon -------------------------------------------------------------------

dt24[is.na(tob2), roykPop := 1]
dt24[, roykPop := fifelse(!(tob2 %in% 8:9), 1, NA)]

dt24[, snusPop  := data.table::fifelse(tob60 %in% 1:3, 1L,NA)]
dt24[, esigPop  := data.table::fifelse(tobe %in% 1:3, 1L, NA)]

popCols <- c("roykPop", "snusPop", "esigPop")
dt24[, totPop_n := rowSums(.SD, na.rm = TRUE), .SDcols = popCols]
dt24[, totPop := fifelse(totPop_n %in% 1:3, 1, 0)]


# -----------------------------------------------------------------------------
# Cases -----------------------------------------------------------------------
## Røyker daglig, av og til, aldri eller tidligere
## 1 - daglig
## 2 - av og til

# rule: in 1:2 -> 1; otherwise (incl. NA) -> 0
dt24[, royk1 := data.table::fifelse(tob1  %in% 1:2, 1L, 0L, na = 0L)]
dt24[, royk2 := data.table::fifelse(tob2  %in% 1:2, 1L, 0L, na = 0L)]
dt24[, snus1  := data.table::fifelse(tob60 %in% 1:2, 1L, 0L, na = 0L)]
dt24[, esig1  := data.table::fifelse(tobe %in% 1:2, 1L, 0L, na = 0L)]


# Alle -------------------------------------------------------------------------
dt24[, combi3 := royk2 + snus1 + esig1]

# Kategorier per kombinasjoner ---
dt24[, combiCat := data.table::fcase(
  combi3 == 3L, "royk+snus+esig",
  combi3 == 2L & royk2 == 1L & snus1 == 1L,  "royk+snus",
  combi3 == 2L & royk2 == 1L & esig1 == 1L,  "royk+esig",
  combi3 == 2L & snus1  == 1L & esig1 == 1L, "snus+esig",
  combi3 == 1L & royk2 == 1L,                "bare royk",
  combi3 == 1L & snus1  == 1L,               "bare snus",
  combi3 == 1L & esig1  == 1L,               "bare esig",
  combi3 == 0L,                              "none",
  default = NA_character_
)]

dt24[, combiCase := fifelse(combi3 == 3, 1, NA)]


# Dual bruker, combi bruker inkludert ------------------------------------------
dt24[, dual_rs24_n := royk2 + snus1]   # royk + snus
dt24[, dual_re24_n := royk2 + esig1]   # royk + esig
dt24[, dual_se24_n := snus1 + esig1]   # snus + esig

dt24[, dual_rs24 := fifelse(dual_rs24_n == 2, 1, 0)]
dt24[, dual_re24 := fifelse(dual_re24_n == 2, 1, 0)]
dt24[, dual_se24 := fifelse(dual_se24_n == 2, 1, 0)]


## Age ---------------------------------------------------------------
dt24 <- torr::group_age_standard(dt24, "alder", type = "rusund", new_var = "agecat")

## At least one of them ----------------------------------------------

# Røyk + snus
rs24 <- calc_percentage_total_ci(dt24,
                               outcome_var = "dual_rs24",
                               group_vars = "kjonn",
                               denominator_var = "totPop",
                               weight_var = "vekt",
                               include_total = TRUE
                               )

rs24[, type := "Snus og sigare24tt"]

# Røyk + e-sig
re24 <- calc_percentage_total_ci(dt24,
                               outcome_var = "dual_re24",
                               group_vars = "kjonn",
                               denominator_var = "totPop",
                               weight_var = "vekt",
                               include_total = TRUE
                               )

re24[, type := "Vipe og sigare24tt"]

# Snus + e-sig
se24 <- calc_percentage_total_ci(dt24,
                               outcome_var = "dual_se24",
                               group_vars = "kjonn",
                               denominator_var = "totPop",
                               weight_var = "vekt",
                               include_total = TRUE
                               )

se24[, type := "Vipe og snus"]

dualDT24 <- data.table::rbindlist(list(rs24, re24, se24))
