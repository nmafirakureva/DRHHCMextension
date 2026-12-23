## This file compiles a table of RR/MDR input data
## iso3 code, RR burden,
## beta distribution for RR CDR and proportion of RR/MDR that is FQR

rm(list = ls())

## ================ data pooling ===========
## --- WHO data from
## http://www.who.int/tb/country/data/download/en/
## <2020-02-25 Tue>
library(data.table)
library(ggplot2)
library(dplyr)
library(tidyr) # pivot_longer()
library(here)

## read in and restrict data
## rr/mdr surveillance & estimates
G <- fread(here("data/whotb/MDR_RR_TB_burden_estimates_2026-06-18.csv"))
G <- G[year == 2024]
N <- fread(here("data/whotb/TB_notifications_2026-06-18.csv"))
N <- N[year > 2018]

# check
load(here("data/HBC.Rdata"))
N |>
  pivot_longer(
    cols = c(c_newinc, conf_rrmdr, conf_rrmdr_tx, unconf_rrmdr_tx, rrmdr_014_tx),
    names_to = "indicator",
    values_to = "value"
  ) |> 
  left_join(HBC, by = "iso3") |>
  filter(g.hbmdr == TRUE) |> 
  ggplot(aes(x = year, y = value, colour = indicator)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.5) +
  facet_wrap(~ iso3, scales = "free_y") +
  scale_x_continuous(breaks = unique(N$year)) +
  scale_y_continuous(trans = "log10", labels = scales::comma) +
  labs(
    x = NULL,
    y = "Number treated (log scale)",
    colour = NULL
  ) +
  theme_bw() +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1)
  )

# Restrict to 2019 and 2024 and
# use 2019 proportions to calculate notifications for MDR-TB and DS-TB in 2024
N <- N[year %in% c(2019, 2024)]

# Order by country and year
setorder(N, iso3, year)

# Calculate proportions
N[, prop_conf_rrmdr_tx := conf_rrmdr_tx / c_newinc]
N[, prop_unconf_rrmdr_tx := unconf_rrmdr_tx / c_newinc]
N[, prop_rrmdr_014_tx := rrmdr_014_tx / c_newinc]

# Fill missing values down within country
N[, prop_conf_rrmdr_tx := nafill(prop_conf_rrmdr_tx, type = "locf"), by = iso3]
N[, prop_unconf_rrmdr_tx := nafill(prop_unconf_rrmdr_tx, type = "locf"), by = iso3]
N[, prop_rrmdr_014_tx := nafill(prop_rrmdr_014_tx, type = "locf"), by = iso3]

# Calculate notifications
N[, conf_rrmdr_tx := ifelse(year == 2024, c_newinc * prop_conf_rrmdr_tx, conf_rrmdr_tx)]
N[, unconf_rrmdr_tx := ifelse(year == 2024, c_newinc * prop_unconf_rrmdr_tx, unconf_rrmdr_tx)]
N[, rrmdr_014_tx := ifelse(year == 2024, c_newinc * prop_rrmdr_014_tx, rrmdr_014_tx)]

# drop proportions
N[, c("prop_conf_rrmdr_tx", "prop_unconf_rrmdr_tx", "prop_rrmdr_014_tx") := NULL]

N |> 
  select(iso3, year, c_newinc, conf_rrmdr_tx, unconf_rrmdr_tx, rrmdr_014_tx)

N <- N[year == 2024] # restrict to most recent for onward use
Eage <- fread(here("data/TB_burden_age_sex_2020-10-15.csv"))
# Eage <- fread(here("data/whotb/TB_burden_age_sex_2026-06-18.csv"))
Eage <- Eage[risk_factor == "all"]


## LOGIC:
##    (RR notifications in age group)
## F = (newrel_m3544 + newrel_f3544) / (newrel_f15plus + newrel_m15plus)
## N = rrmdr_15plus_tx * F
##    (RR incidence in age group)
## E = fraction of estimated incidence in age group (incidence estimates by age)
## D = e_rr_inc_num * E
## CDR = N / D

## notifications by age
newrel <- grep("newrel", names(N), value = TRUE)
newrel <- newrel[!grepl("hiv|unk|art|fu", newrel)]
nnames <- c("iso3", newrel)
NM <- melt(N[, ..nnames], id = "iso3")
NM[, sex := ifelse(grepl("f", variable), "F", "M")]
NM[, acat := gsub("newrel_[f|m]", "", variable)]
NM <- NM[acat != "u"]
NM <- NM[, .(value = sum(value)), by = .(iso3, acat)] # sum over sex
NM <- NM[!acat %in% c("59", "1014")] #drop less common ages

## fractions of notification by age
NM[, unique(acat)] #
NMF <- NM[!acat %in% "15plus"]
NMF[is.na(value), value := 0]
NMF[, tot := sum(value), by = iso3]
NMF[, FN := value / (tot + 1e-10)]
NMF[, sum(FN), by = iso3] # test
NMF[,
  age_group := fcase(
    acat == "04"   , "0-4"    ,
    acat == "514"  , "5-14"   ,
    acat == "1524" , "15-24"  ,
    acat == "2534" , "25-34"  ,
    acat == "3544" , "35-44"  ,
    acat == "4554" , "45-54"  ,
    acat == "5564" , "55-64"  ,
    acat == "65"   , "65plus" ,
    default = NA
  )
]
NMF[is.na(age_group)]
NMF <- NMF[!is.na(age_group)]
NMF[acat %in% c("04", "514"), kidstot := sum(FN), by = iso3]
NMF[!acat %in% c("04", "514"), adlttot := sum(FN), by = iso3]
NMF[, fn.kids := FN / (kidstot + 1e-15)]
NMF[, fn.adlt := FN / (adlttot + 1e-15)]

## fractions of incidence in each age
EF <- Eage[
  sex != "a" &
    !age_group %in% c("0-14", "15plus", "all"),
  .(iso3, sex, age_group, best)
]
EF <- EF[, .(best = sum(best)), by = .(iso3, age_group)]
EF[, tot := sum(best), by = iso3]
EF[, F := best / (tot + 1e-10)]
EF[, sum(F), by = iso3] # check

## RR incidence by age
rr_by_age <- merge(
  EF[, .(iso3, age_group, F)],
  G[, .(iso3, e_inc_rr_num, e_inc_rr_num_lo, e_inc_rr_num_hi)],
  by = "iso3",
  all.x = TRUE
)
rr_by_age[,
  c(
    "e_inc_rr_num",
    "e_inc_rr_num_lo",
    "e_inc_rr_num_hi"
  ) := .(
    e_inc_rr_num * F,
    e_inc_rr_num_lo * F,
    e_inc_rr_num_hi * F
  )
]

## RR notifications
NR <- N[, .(
  iso3,
  rrmdr_014_tx,
  rrmdr_15plus_tx = conf_rrmdr_tx + unconf_rrmdr_tx - rrmdr_014_tx
)]

NR[,.(iso3, rrmdr_014_tx, rrmdr_15plus_tx)]
## PNG & USA are missing unconf_rrmdr_tx so have NA for rrmdr_15plus_tx
(missing <- NR[is.na(rrmdr_15plus_tx),])
N[
  iso3 %in% missing$iso3 & conf_rrmdr_tx > 0,
  .(country, iso3, rrmdr_014_tx, conf_rrmdr_tx, unconf_rrmdr_tx)
]

## Impute missing unconf values using regional proportions
## Step 1: compute regional proportions
N[, prop_unconf_region :=
  sum(unconf_rrmdr_tx, na.rm = TRUE) /
    sum(conf_rrmdr_tx + unconf_rrmdr_tx, na.rm = TRUE),
by = g_whoregion
]

N[, .(mean(prop_unconf_region, na.rm = TRUE)), by = g_whoregion]

## Step 2: impute missing unconf values
N[, unconf_rrmdr_tx := fifelse(
  is.na(unconf_rrmdr_tx) & !is.na(conf_rrmdr_tx),
  (prop_unconf_region / (1 - prop_unconf_region)) * conf_rrmdr_tx,
  unconf_rrmdr_tx
)]


## check imputed values
N[
  iso3 %in% c("PNG", "USA"),
  .(conf_rrmdr_tx, unconf_rrmdr_tx, prop_unconf_region)
]


## re-calculate rrmdr_15plus_tx with imputed unconf values
NR <- N[, .(
  iso3,
  rrmdr_014_tx,
  rrmdr_15plus_tx = conf_rrmdr_tx + unconf_rrmdr_tx - rrmdr_014_tx
)]

NR[,.(iso3, rrmdr_014_tx, rrmdr_15plus_tx)]

## RR notifications by age
rrn_by_age <- merge(
  NMF[, .(iso3, age_group, fn.kids, fn.adlt)],
  NR,
  by = "iso3",
  all.x = TRUE
)
rrn_by_age[,
  rrn := ifelse(
    age_group %in% c("0-4", "5-14"),
    rrmdr_014_tx * fn.kids,
    rrmdr_15plus_tx * fn.adlt
  )
]


## CDR by age
cdr_by_age <- merge(
  rrn_by_age[, .(iso3, age_group, rrn)],
  rr_by_age[, .(
    iso3,
    age_group,
    e_inc_rr_num,
    e_inc_rr_num_lo,
    e_inc_rr_num_hi
  )],
  by = c("iso3", "age_group")
)

## cdr & beta parms
cdr_by_age[, cdr := rrn / (e_inc_rr_num + 1e-10)]
cdr_by_age[,
  cdr_sd := cdr *
    ((e_inc_rr_num_hi - e_inc_rr_num_lo) / 3.92) /
    (e_inc_rr_num + 1e-10)
]
cdr_by_age[, cdrab := cdr * (1 - cdr) / (cdr_sd^2 + 1e-10) - 1] #a+b by moments
cdr_by_age[is.na(cdr), c("cdr", "cdrab") := .(0.5, 2)] #typically no cases
cdr_by_age[cdr > 1, c("cdr", "cdrab") := .(0.9, 5)] #typically <1 case
cdr_by_age[cdr %in% c(0, 1), cdrab := 5] #no lack of certainty
cdr_by_age[!is.finite(cdrab) | cdrab < 2, cdrab := 2] # floor a+b >= 2: avoids U-shaped beta


summary(cdr_by_age[, .(cdr, cdrab)])
summary(cdr_by_age[age_group %in% c("0-4", "5-14"), .(cdr, cdrab)])

## NOTE
## not now doing children differently using new rr %

## NOTE slightly different format, but not sure if used
RRmap <- dcast(rr_by_age, iso3 ~ age_group, value.var = "e_inc_rr_num")
save(RRmap, file = here("data/RRmap.Rdata"))

## main output format
RRest <- dcast(cdr_by_age, iso3 ~ age_group, value.var = c("cdr", "cdrab"))
names(RRest) <- gsub("_|-", "", names(RRest))
names(RRest) <- gsub(
  pattern = "^(.*)ab(.*)$",
  replacement = "\\1\\2ab",
  x = names(RRest)
)
RRest <- merge(RRest, NR[, .(iso3, rrmdr_15plus_tx)], by = "iso3")
RRest[is.na(rrmdr_15plus_tx), rrmdr_15plus_tx := 0]

## NOTE used to have: "cdr014"      "cdr014ab"    "cdr15plus"   "cdr15plusab"
write.csv(RRest, here("data/RRest.csv"), row.names = FALSE)
