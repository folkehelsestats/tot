library(data.table)
library(torr)

# totp <- "O:\\Prosjekt\\Rusdata\\Rusundersokelsen\\Datasets\\Rusus_2025\\rus2025_v3" #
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
# dt <- data.table::fread(file.path(Rususdata, "temp", "individer_tobakkgroup.csv"))
# dt <- data.table::fread(file.path(Rususdata, "Rusus_2025/rus2025_v4", "rus2025_fhi_hdir.csv"))

dt <- readRDS(file.path(Rususdata, "Rusus_2025", "rusus2025_20251126_with_id.rds"))
setDT(dt)

# dt[, id := .I]
# data.table::setcolorder(dt, "id")
# saveRDS(dt, file.path(Rususdata, "Rusus_2025", "rusus2025_20251126_with_id.rds"))

setnames(dt, names(dt), tolower(names(dt)))

dt[, vekt1 := vekt]
dt[, vekt := gsub(",", ".", vekt)]
dt[, vekt := as.numeric((vekt))]

# Populasjon -------------------------------------------------------------------

dt[is.na(tob2), roykPop := 1]
dt[, roykPop := fifelse(!(tob2 %in% 8:9), 1, NA)]

dt[, snusPop  := data.table::fifelse(tob60 %in% 1:3, 1L,NA)]
dt[, esigPop  := data.table::fifelse(tobe %in% 1:3, 1L, NA)]

popCols <- c("roykPop", "snusPop", "esigPop")
dt[, totPop_n := rowSums(.SD, na.rm = TRUE), .SDcols = popCols]
dt[, totPop := fifelse(totPop_n %in% 1:3, 1, 0)]


# -----------------------------------------------------------------------------
# Cases -----------------------------------------------------------------------
## Røyker daglig, av og til, aldri eller tidligere
## 1 - daglig
## 2 - av og til

# tob1 - Hender det at du røyker? Dette inkluderer kun tobakksholdige produkter, ikke e-sigaretter
# rule: in 1:2 -> 1; otherwise (incl. NA) -> 0
dt[, royk1 := data.table::fifelse(tob1  %in% 1:2, 1L, 0L, na = 0L)] 
dt[, royk2 := data.table::fifelse(tob2  %in% 1:2, 1L, 0L, na = 0L)]
dt[, snus1  := data.table::fifelse(tob60 %in% 1:2, 1L, 0L, na = 0L)]
dt[, esig1  := data.table::fifelse(tobe %in% 1:2, 1L, 0L, na = 0L)]


# Alle -------------------------------------------------------------------------
dt[, combi3 := royk2 + snus1 + esig1]

# Kategorier per kombinasjoner ---
dt[, combiCat := data.table::fcase(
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

dt[, combiCatInt := data.table::fcase(
  combi3 == 3L, 7L,
  combi3 == 2L & royk2 == 1L & snus1 == 1L, 6L,
  combi3 == 2L & royk2 == 1L & esig1 == 1L, 5L,
  combi3 == 2L & snus1  == 1L & esig1 == 1L,4L,
  combi3 == 1L & royk2 == 1L,                3L,
  combi3 == 1L & snus1  == 1L,               2L,
  combi3 == 1L & esig1  == 1L,               1L,
  combi3 == 0L,                              0L,
  default = NA_integer_
)]

# Key: <combiCatInt, combiCat>
#    combiCatInt       combiCat     N
#          <int>         <char> <int>
# 1:           0           none  3239
# 2:           1      bare esig    50
# 3:           2      bare snus   606
# 4:           3      bare royk   403
# 5:           4      snus+esig    34
# 6:           5      royk+esig    60
# 7:           6      royk+snus   175
# 8:           7 royk+snus+esig    47

# Bare røykere blant kvinner
roykvinner <- dt[kjonn == 2 & combiCatInt == 3, .(id, kjonn, alder, combiCat, tob2, tob60, tobe)]
# saveRDS(roykvinner, file.path(Rususdata, "temp", "roykvinner.rds"))


dt[, combiCase := fifelse(combi3 == 3, 1, 0)]

# Population (denominator)
# All individuals at least answered yes to one of the 3
dt[, popSub := fifelse(combi3 != 0, 1, NA)]

# Split all different users
# -----------------------------------------------------------------------------
source("https://raw.githubusercontent.com/folkehelsestats/toa/refs/heads/main/rusund/functions/fun-percent-weighted.R")

## Denominator -----------------------------------------------------------------
## Only those who use at lease one of the three
dtx <- dt[popSub == 1]

# dty <- dtx[alder <= 24]
# dtx <- copy(dty)

dtx[, .N, keyby = .(combiCat)]
allcom <- proscat_weighted(x = "kjonn", "combiCat", weight = "vekt", d = dtx, total = TRUE)

dfv <- allcom[kjonn == 3, .(combiCat, count, percentage)] # 1 - menn 2 - kvinner 3 - totalt
dfv[, id := c("A", "B", "C", "A,B", "B,C", "A,B,C", "A,C")]
dfv[, type := c(rep("set", 3), rep("intersect", 4))]
vars <- c("combiCat", "count", "percentage")
nvars <- c("name", "n", "value")
data.table::setnames(dfv, vars, nvars)

dfv[.(name = c("bare royk", "bare snus", "bare esig", "royk+snus", "royk+esig", "snus+esig", "royk+snus+esig"),
      to = c("Røyk", "Snus", "Esig", "royk+snus", "royk+esig", "snus+esig", "royk+snus+esig") ), on = "name", name := i.to]

# remotes::install_github("folkehelsestats/highdir@dev", force = TRUE)

dfv2 <- copy(dfv)
vars <- c("combiCat", "count", "percentage")
nvars <- c("name", "n", "value")
data.table::setnames(dfv2, vars, nvars)
dfv2[, type := c(rep("set", 3), rep("intersect", 4))]
dfv2[, id := c("A", "B", "C", "A,B", "B,C", "A,B,C", "A,C")]

dfv2[.(name = c("bare royk", "bare snus", "bare esig", "royk+snus", "royk+esig", "snus+esig", "royk+snus+esig"),
      to = c("Røyk", "Snus", "Esig", "royk+snus", "royk+esig", "snus+esig", "royk+snus+esig") ), on = "name", name := i.to]


library(highdir)

comList <- highdir::hd_venn_df(df = dfv2)
comListGG <- highdir::hd_venn_df(dfv2, output = "geom")

vennStat <- hd_make(comList, "venn", backend = "ggplot2", value_suffix = "%", use_names = TRUE) +
  ggplot2::labs(title = "Totaltobakkbruk", subtitle = "Prosentandel av de som bruker minst ett av produktene bland 16-24 år", caption = "Kilde: Rusundersøkelsen 2025")
vennStat

## With highcharter, need to calculate the full values for each set and
## intersection. For example, the value for "Røyk" should include all who use
## "Røyk", including those who also use "Snus" and/or "Esig". The same applies
## to the intersections, which should reflect the total count of individuals in
## those categories. The function to_full_venn calculates the full values for
## each set and intersection based on the original counts and the combinations
## of sets. It iterates through each row of the dataframe, checks which sets are
## included in the id column, and sums the values for those sets to get the full
## value for that row.

hd_make(comList, "venn") #This doesn't work

dvv <- data.table::copy(dfv)

to_full_venn <- function(df, id_col = "id", value_col = "value") {
  ids  <- strsplit(df[[id_col]], ",")
  vals <- df[[value_col]]

  full_value <- function(target) {
    keep <- vapply(ids, function(s) all(target %in% s), logical(1))
    sum(vals[keep])
  }

  df$full_value <- vapply(ids, full_value, numeric(1))
  df
}

df2 <- to_full_venn(dvv)
df2[,c("name", "id", "value", "full_value")]
data.table::setnames(df2, c("value", "full_value"), c("sub_val", "value"))
df2[, sub_val := NULL]

comHigh <- highdir::hd_venn_df(df = df2)

hd_make(comHigh, "venn", backend = "highcharter")



# Dual bruker, combi 3 bruker inkludert ------------------------------------------
dt[, dual_rs_n := royk2 + snus1]   # royk + snus
dt[, dual_re_n := royk2 + esig1]   # royk + esig
dt[, dual_se_n := snus1 + esig1]   # snus + esig

dt[, dual_rs := fifelse(dual_rs_n == 2, 1, 0)]
dt[, dual_re := fifelse(dual_re_n == 2, 1, 0)]
dt[, dual_se := fifelse(dual_se_n == 2, 1, 0)]


## Kjønn fordeling
## At least one of them ----------------------------------------------

# Røyk + snus
rs <- calc_percentage_total_ci(dt,
                               outcome_var = "dual_rs",
                               group_vars = "kjonn",
                               denominator_var = "popSub",
                               weight_var = "vekt",
                               include_total = TRUE
                               )

rs[, type := "Snus og sigarettar"]

# Røyk + e-sig
re <- calc_percentage_total_ci(dt,
                               outcome_var = "dual_re",
                               group_vars = "kjonn",
                               denominator_var = "popSub",
                               weight_var = "vekt",
                               include_total = TRUE
                               )

re[, type := "Vape og sigarettar"]

# Snus + e-sig
se <- calc_percentage_total_ci(dt,
                               outcome_var = "dual_se",
                               group_vars = "kjonn",
                               denominator_var = "popSub",
                               weight_var = "vekt",
                               include_total = TRUE
                               )

se[, type := "Vape og snus"]

# Combi av alle 3
rse <- calc_percentage_total_ci(dt,
                               outcome_var = "combiCase",
                               group_vars = "kjonn",
                               denominator_var = "popSub",
                               weight_var = "vekt",
                               include_total = TRUE
                               )


rse[, type := "Vape, snus og sigarettar"]


dualDT <- data.table::rbindlist(list(rs, re, se, rse))

### Alders fordeling -----------------------------------------------------------
## Age ---------------------------------------------------------------
# dt <- torr::group_age_standard(dt, "alder", type = "rusund", new_var = "agecat")

dt <- torr::group_age(dt, var = "alder",
                   breaks = c(16, 25, 55, Inf),
                   labels = c("16-24", "25-54", "55-79"),
                   new_var = "age3str",
                   copy = FALSE)

idxAge <- dt[, .N, keyby = age3str][, idxAge := .I]
dt[idxAge, on = "age3str", idxAge := i.idxAge]


source("https://raw.githubusercontent.com/folkehelsestats/toa/refs/heads/main/rusund/functions/fun-percent-weighted.R")

## Denominator -----------------------------------------------------------------
## Only those who use at lease one of the three
dtt <- dt[popSub == 1]

# Røyk + snus

dtt[combi3 == 3, dual_rs := 3]
rsAge <- proscat_weighted(x = "idxAge", "dual_rs", weight = "vekt", d = dtt, total = TRUE)
rsAge[idxAge, on = "idxAge", alder := i.age3str]
rsAge[is.na(alder), alder := "Totalt"]
rsAge <- rsAge[dual_rs != 0]

rsAge[, type := "Snus og sigarettar"]
rsAge[, type2 := "rs"]

colx <- c("idxAge", "weighted_count", "sum")
rsAge[, (colx) := NULL]
data.table::setnames(rsAge, "dual_rs", "dual")

rsWide <- dcast(rsAge, alder ~ dual, value.var = "percentage")

# highchart() |>
#   hc_chart(type = "column") |>
#   hc_xAxis(categories = rsWide$alder) |>
#   hc_plotOptions(column = list(stacking = "normal"))|>
#   hc_add_series(name = "dual", data = rsWide$`1`, stack = "stack1")



# Røyk + e-sig

dtt[combi3 == 3, dual_re := 3]
reAge <- proscat_weighted(x = "idxAge", "dual_re", weight = "vekt", d = dtt, total = TRUE)
reAge[idxAge, on = "idxAge", alder := i.age3str]
reAge[is.na(alder), alder := "Totalt"]
reAge <- reAge[dual_re != 0]

reAge[, type := "Vape og sigarettar"]
reAge[, type2 := "re"]

colx <- c("idxAge", "weighted_count", "sum")
reAge[, (colx) := NULL]
data.table::setnames(reAge, "dual_re", "dual")

reWide <- dcast(reAge, alder ~ dual, value.var = "percentage")

# Snus + e-sig

dtt[combi3 == 3, dual_se := 3]
seAge <- proscat_weighted(x = "idxAge", "dual_se", weight = "vekt", d = dtt, total = TRUE)
seAge[idxAge, on = "idxAge", alder := i.age3str]
seAge[is.na(alder), alder := "Totalt"]
seAge <- seAge[dual_se != 0]

seAge[, type := "Vape og snus"]
seAge[, type2 := "se"]

colx <- c("idxAge", "weighted_count", "sum")
seAge[, (colx) := NULL]
data.table::setnames(seAge, "dual_se", "dual")

seWide <- dcast(seAge, alder ~ dual, value.var = "percentage")

# Combi av alle 3

dtt[combi3 == 3, combiCase := 3]
rseAge <- proscat_weighted(x = "idxAge", "combiCase", weight = "vekt", d = dtt, total = TRUE)
rseAge[idxAge, on = "idxAge", alder := i.age3str]
rseAge[is.na(alder), alder := "Totalt"]
rseAge <- rseAge[combiCase != 0]

rseAge[, type := "Vape, snus og sigarettar"]
rseAge[, type3 := "rse"]
colx <- c("idxAge", "weighted_count", "sum")
rseAge[, (colx) := NULL]
data.table::setnames(rseAge, "combiCase", "dual")


dualDTAge <- data.table::rbindlist(list(rsAge, reAge, seAge, rseAge))

dualCat <- data.table(
  dual = c(1,3),
  dualStr = c("dual", "trippel")
)

dualDTAge[dualCat, on = "dual", dualstr := i.dualStr]

# # -------------------------------
# # 2. Reshape to wide format
# # -------------------------------
# dtt_wide <- dcast(dualDTAge, alder ~ type2 + dual, value.var = "percentage")

# # -------------------------------
# # 3. Build stacked chart
# # -------------------------------
# highchart() |>
#   hc_chart(type = "column") |>
#   hc_xAxis(categories = dtt_wide$alder) |>
#   hc_plotOptions(column = list(stacking = "normal")) |>
#   hc_add_series(name = "Snus og sigarettar", data = dtt_wide$rs_1, stack = "stack1") |>
#   hc_add_series(name = "Vape, snus og sigarettar", data = dtt_wide$rs_3, stack = "stack1") |>
#   hc_add_series(name = "Vape og sigarettar", data = dtt_wide$re_1, stack = "stack2") |>
#   hc_add_series(name = "Vape, snus og sigarettar", data = dtt_wide$re_3, stack = "stack2") |>
#   hc_add_series(name = "Vape og snus", data = dtt_wide$se_1, stack = "stack3") |>
#   hc_add_series(name = "Vape, snus og sigarettar", data = dtt_wide$se_3, stack = "stack3") |>
#   hc_add_series(name = "Vape, snus og sigarettar", data = dtt_wide$rse_3, stack = "stack4") |>
#   hc_title(text = "Stacked Column Chart (highcharter)") |>
#   hc_yAxis(title = list(text = "Value")) |>
#   highcharter::hc_exporting(
#       enabled       = TRUE,
#       filename      = "highdir-figure",
#       accessibility = list(enabled = TRUE)
#     )


# spec_d <- hd_spec(data = dualDTAge, x = "alder", y = "percentage", group = "type")

# hd_make(spec_d, "stacked_column", stack = "type")
