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
library(here)

## read in and restrict data
## rr/mdr surveillance & estimates
## H <- fread(here("data/TB_dr_surveillance_2020-10-15.csv"))
## H <- H[year == 2019]
G <- fread(here("data/MDR_RR_TB_burden_estimates_2020-10-15.csv"))
G <- G[year == 2019]
N <- fread(here("data/TB_notifications_2020-10-15.csv"))
N <- N[year == 2019] # restrict to most recent for onward use
## E <- fread(here("data/TB_burden_countries_2020-10-15.csv"))
## E <- E[year == 2019] # restrict
Eage <- fread(here("data/TB_burden_age_sex_2020-10-15.csv"))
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
NM <- NM[!acat %in% c("59", "1014")]                  #drop less common ages

## fractions of notification by age
NM[,unique(acat)] #
NMF <- NM[!acat %in% "15plus"]
NMF[is.na(value), value := 0]
NMF[, tot := sum(value), by = iso3]
NMF[, FN := value / (tot + 1e-10)]
NMF[, sum(FN), by = iso3] # test
NMF[, age_group :=
  fcase(acat == "04", "0-4",
    acat == "514", "5-14",
    acat == "1524", "15-24",
    acat == "2534", "25-34",
    acat == "3544", "35-44",
    acat == "4554", "45-54",
    acat == "5564", "55-64",
    acat == "65", "65plus",
    default = NA
  )]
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
  by = "iso3", all.x = TRUE
)
rr_by_age[, c(
  "e_inc_rr_num",
  "e_inc_rr_num_lo",
  "e_inc_rr_num_hi"
) := .(
  e_inc_rr_num * F,
  e_inc_rr_num_lo * F,
  e_inc_rr_num_hi * F
)]

## RR notifications
NR <- N[, .(iso3,
  rrmdr_014_tx,
  rrmdr_15plus_tx = conf_rrmdr_tx + unconf_rrmdr_tx - rrmdr_014_tx
)]

## RR notifications by age
rrn_by_age <- merge(
  NMF[, .(iso3, age_group, fn.kids, fn.adlt)],
  NR,
  by = "iso3", all.x = TRUE
)
rrn_by_age[, rrn := ifelse(
  age_group %in% c("0-4", "5-14"),
  rrmdr_014_tx * fn.kids,
  rrmdr_15plus_tx * fn.adlt
)]


## CDR by age
cdr_by_age <- merge(
  rrn_by_age[, .(iso3, age_group, rrn)],
  rr_by_age[, .(
    iso3, age_group,
    e_inc_rr_num,
    e_inc_rr_num_lo,
    e_inc_rr_num_hi
  )],
  by = c("iso3", "age_group")
)

## cdr & beta parms
cdr_by_age[, cdr := rrn / (e_inc_rr_num + 1e-10)]
cdr_by_age[, cdr_sd := cdr *
  ((e_inc_rr_num_hi - e_inc_rr_num_lo) / 3.92) /
  (e_inc_rr_num + 1e-10)]
cdr_by_age[, cdrab := cdr * (1 - cdr) / (cdr_sd^2 + 1e-10)]
cdr_by_age[is.na(cdr), c("cdr", "cdrab") := .(0.5, 2)] #typically no cases
cdr_by_age[cdr > 1, c("cdr", "cdrab") := .(0.9, 5)]    #typically <1 case
cdr_by_age[cdrab == 0, cdrab := 5]                     #no lack of certainty


summary(cdr_by_age[, .(cdr, cdrab)])
summary(cdr_by_age[age_group %in% c("0-4", "5-14"), .(cdr, cdrab)])

## TODO
## could revisit child sector to instead use (kid inc) * (new rr %) <- perhaps worth it
## either reformat in previous fashion or adapt subsequent code to use new format
## output map data if needed



## ============== OLD VERSION BELOW ===============
unique(Eage$age_group)
unique(Eage$sex)
EageAll <- Eage[age_group == "all" & sex == "a"]
EagefAll <- Eage[age_group == "all" & sex == "f"]
EagemAll <- Eage[age_group == "all" & sex == "m"]

Eage014 <- Eage[age_group == "0-14" & sex == "a"]
Eagef014 <- Eage[age_group == "0-14" & sex == "f"]
Eagem014 <- Eage[age_group == "0-14" & sex == "m"]

Eage15plus <- Eage[age_group == "15plus" & sex == "a"]
Eagef15plus <- Eage[age_group == "15plus" & sex == "f"]
Eagem15plus <- Eage[age_group == "15plus" & sex == "m"]

Eagef04 <- Eage[age_group == "0-4" & sex == "f"]
Eagem04 <- Eage[age_group == "0-4" & sex == "m"]

Eagef514 <- Eage[age_group == "5-14" & sex == "f"]
Eagem514 <- Eage[age_group == "5-14" & sex == "m"]

Eagef1524 <- Eage[age_group == "15-24" & sex == "f"]
Eagem1524 <- Eage[age_group == "15-24" & sex == "m"]

Eagef2534 <- Eage[age_group == "25-34" & sex == "f"]
Eagem2534 <- Eage[age_group == "25-34" & sex == "m"]

Eagef3544 <- Eage[age_group == "35-44" & sex == "f"]
Eagem3544 <- Eage[age_group == "35-44" & sex == "m"]

Eagef4554 <- Eage[age_group == "45-54" & sex == "f"]
Eagem4554 <- Eage[age_group == "45-54" & sex == "m"]

Eagef5564 <- Eage[age_group == "55-64" & sex == "f"]
Eagem5564 <- Eage[age_group == "55-64" & sex == "m"]

Eagef65plus <- Eage[age_group == "65plus" & sex == "f"]
Eagem65plus <- Eage[age_group == "65plus" & sex == "m"]

## variables to merge over
mrgvars <- c(
  "country", "iso2", "iso3", "iso_numeric",
  "year", "measure", "unit", "risk_factor"
)


#Renaming incidence estimates for all TB by age
names(EageAll)[names(EageAll) == "best"] <- "e_inc_num_All"
names(EageAll)[names(EageAll) == "hi"] <- "e_inc_num_All_hi"
names(EageAll)[names(EageAll) == "lo"] <- "e_inc_num_All_lo"
names(EagefAll)[names(EagefAll) == "best"] <- "e_inc_num_fAll"
names(EagefAll)[names(EagefAll) == "hi"] <- "e_inc_num_fAll_hi"
names(EagefAll)[names(EagefAll) == "lo"] <- "e_inc_num_fAll_lo"
names(EagemAll)[names(EagemAll) == "best"] <- "e_inc_num_mAll"
names(EagemAll)[names(EagemAll) == "hi"] <- "e_inc_num_mAll_hi"
names(EagemAll)[names(EagemAll) == "lo"] <- "e_inc_num_mAll_lo"
EageAll <- merge(EagefAll, EagemAll, by = mrgvars)


names(Eage014)[names(Eage014) == "best"] <- "e_inc_num_014"
names(Eage014)[names(Eage014) == "hi"] <- "e_inc_num_014_hi"
names(Eage014)[names(Eage014) == "lo"] <- "e_inc_num_014_lo"
names(Eagef014)[names(Eagef014) == "best"] <- "e_inc_num_f014"
names(Eagef014)[names(Eagef014) == "hi"] <- "e_inc_num_f014_hi"
names(Eagef014)[names(Eagef014) == "lo"] <- "e_inc_num_f014_lo"
names(Eagem014)[names(Eagem014) == "best"] <- "e_inc_num_m014"
names(Eagem014)[names(Eagem014) == "hi"] <- "e_inc_num_m014_hi"
names(Eagem014)[names(Eagem014) == "lo"] <- "e_inc_num_m014_lo"


names(Eage15plus)[names(Eage15plus) == "best"] <- "e_inc_num_15plus"
names(Eage15plus)[names(Eage15plus) == "hi"] <- "e_inc_num_15plus_hi"
names(Eage15plus)[names(Eage15plus) == "lo"] <- "e_inc_num_15plus_lo"
names(Eagef15plus)[names(Eagef15plus) == "best"] <- "e_inc_num_f15plus"
names(Eagef15plus)[names(Eagef15plus) == "hi"] <- "e_inc_num_f15plus_hi"
names(Eagef15plus)[names(Eagef15plus) == "lo"] <- "e_inc_num_f15plus_lo"
names(Eagem15plus)[names(Eagem15plus) == "best"] <- "e_inc_num_m15plus"
names(Eagem15plus)[names(Eagem15plus) == "hi"] <- "e_inc_num_m15plus_hi"
names(Eagem15plus)[names(Eagem15plus) == "lo"] <- "e_inc_num_m15plus_lo"
EageO15 <- merge(Eagef15plus, Eagem15plus, by = mrgvars)

names(Eagef04)[names(Eagef04) == "best"] <- "e_inc_num_f04"
names(Eagef04)[names(Eagef04) == "hi"] <- "e_inc_num_f04_hi"
names(Eagef04)[names(Eagef04) == "lo"] <- "e_inc_num_f04_lo"
names(Eagem04)[names(Eagem04) == "best"] <- "e_inc_num_m04"
names(Eagem04)[names(Eagem04) == "hi"] <- "e_inc_num_m04_hi"
names(Eagem04)[names(Eagem04) == "lo"] <- "e_inc_num_m04_lo"
Eage04 <- merge(Eagef04, Eagem04, by = mrgvars)


names(Eagef514)[names(Eagef514) == "best"] <- "e_inc_num_f514"
names(Eagef514)[names(Eagef514) == "hi"] <- "e_inc_num_f514_hi"
names(Eagef514)[names(Eagef514) == "lo"] <- "e_inc_num_f514_lo"
names(Eagem514)[names(Eagem514) == "best"] <- "e_inc_num_m514"
names(Eagem514)[names(Eagem514) == "hi"] <- "e_inc_num_m514_hi"
names(Eagem514)[names(Eagem514) == "lo"] <- "e_inc_num_m514_lo"
Eage514 <- merge(Eagef514, Eagem514, by = mrgvars)

names(Eagef1524)[names(Eagef1524) == "best"] <- "e_inc_num_f1524"
names(Eagef1524)[names(Eagef1524) == "hi"] <- "e_inc_num_f1524_hi"
names(Eagef1524)[names(Eagef1524) == "lo"] <- "e_inc_num_f1524_lo"
names(Eagem1524)[names(Eagem1524) == "best"] <- "e_inc_num_m1524"
names(Eagem1524)[names(Eagem1524) == "hi"] <- "e_inc_num_m1524_hi"
names(Eagem1524)[names(Eagem1524) == "lo"] <- "e_inc_num_m1524_lo"
Eage1524 <- merge(Eagef1524, Eagem1524, by = mrgvars)

names(Eagef2534)[names(Eagef2534) == "best"] <- "e_inc_num_f2534"
names(Eagef2534)[names(Eagef2534) == "hi"] <- "e_inc_num_f2534_hi"
names(Eagef2534)[names(Eagef2534) == "lo"] <- "e_inc_num_f2534_lo"
names(Eagem2534)[names(Eagem2534) == "best"] <- "e_inc_num_m2534"
names(Eagem2534)[names(Eagem2534) == "hi"] <- "e_inc_num_m2534_hi"
names(Eagem2534)[names(Eagem2534) == "lo"] <- "e_inc_num_m2534_lo"
Eage2534 <- merge(Eagef2534, Eagem2534, by = mrgvars)

names(Eagef3544)[names(Eagef3544) == "best"] <- "e_inc_num_f3544"
names(Eagef3544)[names(Eagef3544) == "hi"] <- "e_inc_num_f3544_hi"
names(Eagef3544)[names(Eagef3544) == "lo"] <- "e_inc_num_f3544_lo"
names(Eagem3544)[names(Eagem3544) == "best"] <- "e_inc_num_m3544"
names(Eagem3544)[names(Eagem3544) == "hi"] <- "e_inc_num_m3544_hi"
names(Eagem3544)[names(Eagem3544) == "lo"] <- "e_inc_num_m3544_lo"
Eage3544 <- merge(Eagef3544, Eagem3544, by = mrgvars)

names(Eagef4554)[names(Eagef4554) == "best"] <- "e_inc_num_f4554"
names(Eagef4554)[names(Eagef4554) == "hi"] <- "e_inc_num_f4554_hi"
names(Eagef4554)[names(Eagef4554) == "lo"] <- "e_inc_num_f4554_lo"
names(Eagem4554)[names(Eagem4554) == "best"] <- "e_inc_num_m4554"
names(Eagem4554)[names(Eagem4554) == "hi"] <- "e_inc_num_m4554_hi"
names(Eagem4554)[names(Eagem4554) == "lo"] <- "e_inc_num_m4554_lo"
Eage4554 <- merge(Eagef4554, Eagem4554, by = mrgvars)

names(Eagef5564)[names(Eagef5564) == "best"] <- "e_inc_num_f5564"
names(Eagef5564)[names(Eagef5564) == "hi"] <- "e_inc_num_f5564_hi"
names(Eagef5564)[names(Eagef5564) == "lo"] <- "e_inc_num_f5564_lo"
names(Eagem5564)[names(Eagem5564) == "best"] <- "e_inc_num_m5564"
names(Eagem5564)[names(Eagem5564) == "hi"] <- "e_inc_num_m5564_hi"
names(Eagem5564)[names(Eagem5564) == "lo"] <- "e_inc_num_m5564_lo"
Eage5564 <- merge(Eagef5564, Eagem5564, by = mrgvars)

names(Eagef65plus)[names(Eagef65plus) == "best"] <- "e_inc_num_f65plus"
names(Eagef65plus)[names(Eagef65plus) == "hi"] <- "e_inc_num_f65plus_hi"
names(Eagef65plus)[names(Eagef65plus) == "lo"] <- "e_inc_num_f65plus_lo"
names(Eagem65plus)[names(Eagem65plus) == "best"] <- "e_inc_num_m65plus"
names(Eagem65plus)[names(Eagem65plus) == "hi"] <- "e_inc_num_m65plus_hi"
names(Eagem65plus)[names(Eagem65plus) == "lo"] <- "e_inc_num_m65plus_lo"
Eage65plus <- merge(Eagef65plus, Eagem65plus, by = mrgvars)

# Remove specific columns from each data frame individually

Eage04 <- Eage04 |> select(-c("age_group.x", "age_group.y", "sex.x", "sex.y"))
Eage514 <- Eage514 |> select(-c("age_group.x", "age_group.y", "sex.x", "sex.y"))
Eage1524 <- Eage1524 |> select(-c("age_group.x", "age_group.y", "sex.x", "sex.y"))
Eage2534 <- Eage2534 |> select(-c("age_group.x", "age_group.y", "sex.x", "sex.y"))
Eage3544 <- Eage3544 |> select(-c("age_group.x", "age_group.y", "sex.x", "sex.y"))
Eage4554 <- Eage4554 |> select(-c("age_group.x", "age_group.y", "sex.x", "sex.y"))
Eage5564 <- Eage5564 |> select(-c("age_group.x", "age_group.y", "sex.x", "sex.y"))
Eage65plus <- Eage65plus |> select(-c("age_group.x", "age_group.y", "sex.x", "sex.y"))

# List of data frames to merge
age_data_list <- list(Eage04, Eage514, Eage1524, Eage2534, Eage3544, Eage4554, Eage5564, Eage65plus)

# Print column names for each data frame
lapply(age_data_list, names)
names(age_data_list[[1]])

# Merge all data frames using Reduce
Eagebreakdown <- Reduce(
  function(x, y) {
    merge(x, y,
      by = mrgvars,
      sort = FALSE
    )
  },
  age_data_list
)

age_data_list <- list(Eage014, Eage15plus, EageAll, Eagebreakdown)
lapply(age_data_list, names)
Eage <- Reduce(
  function(x, y) {
    merge(x, y,
      by = mrgvars,
      sort = FALSE
    )
  },
  age_data_list
)

names(Eage)




## rr/mdr surveillance & estimates
H <- fread(here("data/TB_dr_surveillance_2020-10-15.csv"))
H <- H[year == 2019]
G <- fread(here("data/MDR_RR_TB_burden_estimates_2020-10-15.csv"))
G <- G[year == 2019]
## merge
DR <- merge(G, H, by = c("country", "iso3", "iso_numeric", "g_whoregion", "year"))
DR <- merge(DR, Eage, by = c("country", "iso3", "iso_numeric", "year"))
RRest <- merge(DR, D, by = c("country", "iso2", "iso3", "iso_numeric", "g_whoregion", "year"))

## for map
RRmap <- RRest[, .(
  RR05 = (e_rr_pct_new / 100) * (e_inc_num_f04 + e_inc_num_m04),
  RR514 = (e_rr_pct_new / 100) * (e_inc_num_f514 + e_inc_num_m514),
  RR1524 = (e_rr_pct_new / 100) * (e_inc_num_f1524 + e_inc_num_m1524),
  RR2534 = (e_rr_pct_new / 100) * (e_inc_num_f2534 + e_inc_num_m2534),
  RR3544 = (e_rr_pct_new / 100) * (e_inc_num_f3544 + e_inc_num_m3544),
  RR4554 = (e_rr_pct_new / 100) * (e_inc_num_f4554 + e_inc_num_m4554),
  RR5564 = (e_rr_pct_new / 100) * (e_inc_num_f5564 + e_inc_num_m5564),
  RR65plus = (e_rr_pct_new / 100) * (e_inc_num_f65plus + e_inc_num_m65plus),
  RRu15 = (e_rr_pct_new / 100) * (e_inc_num_f04 + e_inc_num_m04 + e_inc_num_f514 + e_inc_num_m514),
  RRo15 = (e_rr_pct_new / 100) * (e_inc_num_15plus),
  RRAll = (e_rr_pct_new / 100) * (e_inc_num_f04 +
    e_inc_num_m04 +
    e_inc_num_f514 +
    e_inc_num_m514 +
    e_inc_num_15plus),
  iso3
)]

RRmap[, sum(RRu15, na.rm = TRUE)]
RRmap[, sum(RRo15, na.rm = TRUE)]
RRmap[, sum(RRAll, na.rm = TRUE)]
save(RRmap, file = here("data/RRmap.Rdata"))


## calculate the CDR/treatment coverage
## Use the age-disaggregated treatment initiation where possible
names(RRest)[grepl("rrmdr_", names(RRest))]
Step1 <- RRest[!is.na(RRest$rrmdr_014_tx), ]
## Where possible calculate for 0-4 and 5-14 years
Step1a <- Step1[!is.na(Step1$newrel_f04), ]
Step1a[, cdr04 := (((newrel_f04 + newrel_m04) / (newrel_f04 + newrel_m04 + newrel_f514 + newrel_m514)) *
  rrmdr_014_tx / (e_rr_pct_new / 100 * (e_inc_num_f04 + e_inc_num_m04)))]
Step1a[!is.finite(cdr04), cdr04 := 0]
Step1a[cdr04 > 1, cdr04 := 1]
Step1a[, cdr514 := (((newrel_f514 + newrel_m514) / (newrel_f04 + newrel_m04 + newrel_f514 + newrel_m514)) *
  rrmdr_014_tx / (e_rr_pct_new / 100 * (e_inc_num_f514 + e_inc_num_m514)))]
Step1a[!is.finite(cdr514), cdr514 := 0]
Step1a[cdr514 > 1, cdr514 := 1]

 ## Where not possible to do 0-4 vs 5-14, presume they are the same
Step1b <- Step1[is.na(Step1$newrel_f04), ]
Step1b[, cdr04 := (rrmdr_014_tx / (e_rr_pct_new / 100 * (e_inc_num_014)))]
Step1b[!is.finite(cdr04), cdr04 := 0]
Step1b[cdr04 > 1, cdr04 := 1]
Step1b[, cdr514 := cdr04]
Step1 <- rbind(Step1a, Step1b)

## Also calculating the CDR014
names(Step1)[grepl("_014", names(Step1))]
Step1[, cdr014 := (rrmdr_014_tx / (e_rr_pct_new / 100 * (e_inc_num_014)))]
Step1[!is.finite(cdr014), cdr014 := 0]
Step1[cdr014 > 1, cdr014 := 1]
 ## number of adult cases treated
Step1[is.na(unconf_rrmdr_tx), unconf_rrmdr_tx := 0]
Step1[, rrmdr_15plus_tx := conf_rrmdr_tx + unconf_rrmdr_tx - rrmdr_014_tx]


 ## Where not possible, assume all diagnosed children with RR started on treatment
Step2 <- RRest[is.na(RRest$rrmdr_014_tx), ]
Step2 <- Step2[!is.na(Step2$rr_014), ]
 ## Where possible calculate for 0-4 and 5-14 years
Step2a <- Step2[!is.na(Step2$newrel_f04), ]
Step2a[, cdr04 := (((newrel_f04 + newrel_m04) / (newrel_f04 + newrel_m04 + newrel_f514 + newrel_m514)) *
  rr_014 / (e_rr_pct_new / 100 * (e_inc_num_f04 + e_inc_num_m04)))]
Step2a[!is.finite(cdr04), cdr04 := 0]
Step2a[cdr04 > 1, cdr04 := 1]
Step2a[, cdr514 := (((newrel_f514 + newrel_m514) /
                     (newrel_f04 + newrel_m04 + newrel_f514 + newrel_m514)) * rr_014 /
                    (e_rr_pct_new / 100 * (e_inc_num_f514 + e_inc_num_m514)))]
Step2a[!is.finite(cdr514), cdr514 := 0]
Step2a[cdr514 > 1, cdr514 := 1]

## Where not possible to do 0-4 vs 5-14, presume they are the same
Step2b <- Step2[is.na(Step2$newrel_f04), ]
Step2b[, cdr04 := (rr_014 / (e_rr_pct_new / 100 * (e_inc_num_014)))]
Step2b[!is.finite(cdr04), cdr04 := 0]
Step2b[cdr04 > 1, cdr04 := 1]
Step2b[, cdr514 := cdr04]
Step2 <- rbind(Step2a, Step2b)
## Also calculating the CDR014
Step2[, cdr014 := (rr_014 / (e_rr_pct_new / 100 * (e_inc_num_014)))]
Step2[!is.finite(cdr014), cdr014 := 0]
Step2[cdr014 > 1, cdr014 := 1]
## number of adult cases treated
Step2[, rrmdr_15plus_tx := rr_15plus]

## Where not possible, for this year of data that implies confirmed & unconfirmed cases diagnosed or started on treatment are also not available, so assume cdr=0
Step3 <- RRest[is.na(RRest$rrmdr_014_tx), ]
Step3 <- Step3[is.na(Step3$rr_014), ]
Step3[, cdr04 := 0]
Step3[, cdr514 := 0]
## Also calculating the CDR014
Step3[, cdr014 := 0]
## number of adult cases treated
Step3[, rrmdr_15plus_tx := 0]
Step3[iso3 == "BIH", rrmdr_15plus_tx := conf_rrmdr]
RRest <- rbind(Step1, Step2, Step3)
RRest[, sum(rrmdr_15plus_tx)] # 170K

## F = (newrel_m3544 + newrel_f3544) / (newrel_f15plus): should be fraction of treated TB in age group
## NOTE should not be just f
## N = rrmdr_15plus_tx * F = number of adults in age group treated for RR-TB
## D = e_rr_pct_new / 100 * (e_inc_num_15plus): should be estimated RR incidence in age group
##
## correction:
##    (RR notifications in age group)
## F = (newrel_m3544 + newrel_f3544) / (newrel_f15plus + newrel_m15plus)
## N = rrmdr_15plus_tx * F
##    (RR incidence in age group)
## E = fraction of estimated incidence in age group (incidence estimates by age)
## D = e_rr_inc_num * E
## CDR = N / D

## doing the same for 15-24, 25-34, 35-44, 45-54, 55-64, 65+
names(RRest)[grepl("_15", names(RRest))]
Step4 <- RRest[!is.na(RRest$rrmdr_15plus_tx), ]
## Where possible calculate for 15-24 up to 65+ years
names(RRest)[grepl("newrel_", names(RRest))]
names(RRest)[grepl("_15", names(RRest))]
Step4a <- Step4[!is.na(Step4$newrel_f15plus), ]

## 15-24 years
Step4a[, cdr1524 := (((newrel_m1524 + newrel_f1524) / (newrel_f15plus)) *
  rrmdr_15plus_tx / (e_rr_pct_new / 100 * (e_inc_num_15plus)))]
Step4a[!is.finite(cdr1524), cdr1524 := 0]
Step4a[cdr1524 > 1, cdr1524 := 1]
Step4a$cdr1524

## 25-34 years
Step4a[, cdr2534 := (((newrel_m2534 + newrel_f2534) / (newrel_f15plus)) *
  rrmdr_15plus_tx / (e_rr_pct_new / 100 * (e_inc_num_15plus)))]
Step4a$cdr2534
Step4a[!is.finite(cdr2534), cdr2534 := 0]
Step4a[cdr2534 > 1, cdr2534 := 1]

## 35-44 years
Step4a[, cdr3544 := (((newrel_m3544 + newrel_f3544) / (newrel_f15plus)) *
  rrmdr_15plus_tx / (e_rr_pct_new / 100 * (e_inc_num_15plus)))]
Step4a$cdr3544
Step4a[!is.finite(cdr3544), cdr3544 := 0]
Step4a[cdr3544 > 1, cdr3544 := 1]

## 45-54 years
Step4a[, cdr4554 := (((newrel_m4554 + newrel_f4554) / (newrel_f15plus)) *
  rrmdr_15plus_tx / (e_rr_pct_new / 100 * (e_inc_num_15plus)))]
Step4a$cdr4554
Step4a[!is.finite(cdr4554), cdr4554 := 0]
Step4a[cdr4554 > 1, cdr4554 := 1]

## 55-64 years
Step4a[, cdr5564 := (((newrel_m5564 + newrel_f5564) / (newrel_f15plus)) *
  rrmdr_15plus_tx / (e_rr_pct_new / 100 * (e_inc_num_15plus)))]
Step4a$cdr5564
Step4a[!is.finite(cdr5564), cdr5564 := 0]
Step4a[cdr5564 > 1, cdr5564 := 1]

## 65+ years
Step4a[, cdr65plus := (((newrel_m65 + newrel_f65) / (newrel_f15plus)) *
  rrmdr_15plus_tx / (e_rr_pct_new / 100 * (e_inc_num_15plus)))]
Step4a$cdr65plus
Step4a[!is.finite(cdr65plus), cdr65plus := 0]
Step4a[cdr65plus > 1, cdr65plus := 1]

## Where not possible to do age splits, presume they are the same
Step4b <- Step4[is.na(Step4$newrel_f15plus), ]
Step4b[, cdr1524 := (rrmdr_15plus_tx / (e_rr_pct_new / 100 * (e_inc_num_15plus)))]
Step4b$cdr1524
Step4b[!is.finite(cdr1524), cdr1524 := 0]
Step4b[cdr1524 > 1, cdr1524 := 1]
cols <- c("cdr2534", "cdr3544", "cdr4554", "cdr5564", "cdr65plus")
Step4b[, (cols) := cdr1524]

setdiff(names(Step4a), names(Step4b))
setdiff(names(Step4b), names(Step4a))

Step4 <- rbind(Step4a, Step4b)
## Also calculating the CDR15plus
names(Step4)[grepl("_15plus", names(Step4))]
Step4[, cdr15plus := (rrmdr_15plus_tx / (e_rr_pct_new / 100 * (e_inc_num_15plus)))]
Step4$cdr15plus
Step4[!is.finite(cdr15plus), cdr15plus := 0]
Step4[cdr15plus > 1, cdr15plus := 1]

## Where not possible, assume all diagnosed children with RR started on treatment
Step5 <- RRest[is.na(RRest$rrmdr_15plus_tx), ]
## Where possible calculate for 0-4 and 5-14 years
names(Step4)[grepl("newrel_", names(Step4))]
Step5a <- Step5[!is.na(Step5$newrel_f15plus), ]

## 15-24 years
Step5a[, cdr1524 := (((newrel_m1524 + newrel_f1524) / (newrel_f15plus)) *
  (rrmdr_15plus_tx / (e_rr_pct_new / 100 * (e_inc_num_15plus))))]
Step5a$cdr1524
Step5a[!is.finite(cdr1524), cdr1524 := 0]
Step5a[cdr1524 > 1, cdr1524 := 1]

## 25-34 years
Step5a[, cdr2534 := (((newrel_m2534 + newrel_f2534) / (newrel_f15plus)) *
  (rrmdr_15plus_tx / (e_rr_pct_new / 100 * (e_inc_num_15plus))))]
Step5a$cdr2534
Step5a[!is.finite(cdr2534), cdr2534 := 0]
Step5a[cdr2534 > 1, cdr2534 := 1]

## 35-44 years
## F = (newrel_m3544 + newrel_f3544) / (newrel_f15plus): should be fraction of treated TB in age group
## NOTE should not be just f
## N = rrmdr_15plus_tx * F = number of adults in age group treated for RR-TB
## D = e_rr_pct_new / 100 * (e_inc_num_15plus): should be estimated RR incidence in age group
##
## correction:
##    (RR notifications in age group)
## F = (newrel_m3544 + newrel_f3544) / (newrel_f15plus + newrel_m15plus)
## N = rrmdr_15plus_tx * F
##    (RR incidence in age group)
## E = fraction of estimated incidence in age group (incidence estimates by age)
## D = e_rr_inc_num * E
## CDR = N / D
Step5a[, cdr3544 := (((newrel_m3544 + newrel_f3544) / (newrel_f15plus)) *
  (rrmdr_15plus_tx / (e_rr_pct_new / 100 * (e_inc_num_15plus))))]
Step5a$cdr3544
Step5a[!is.finite(cdr3544), cdr3544 := 0]
Step5a[cdr3544 > 1, cdr3544 := 1]

## 45-54 years
Step5a[, cdr4554 := (((newrel_m4554 + newrel_f4554) / (newrel_f15plus)) *
  (rrmdr_15plus_tx / (e_rr_pct_new / 100 * (e_inc_num_15plus))))]
Step5a$cdr4554
Step5a[!is.finite(cdr4554), cdr4554 := 0]
Step5a[cdr4554 > 1, cdr4554 := 1]

## 55-64 years
Step5a[, cdr5564 := (((newrel_m5564 + newrel_f5564) / (newrel_f15plus)) *
  (rrmdr_15plus_tx / (e_rr_pct_new / 100 * (e_inc_num_15plus))))]
Step5a$cdr5564
Step5a[!is.finite(cdr5564), cdr5564 := 0]
Step5a[cdr5564 > 1, cdr5564 := 1]

## 65+ years
Step5a[, cdr65plus := (((newrel_m65 + newrel_f65) / (newrel_f15plus)) *
  (rrmdr_15plus_tx / (e_rr_pct_new / 100 * (e_inc_num_15plus))))]
Step5a$cdr65plus
Step5a[!is.finite(cdr65plus), cdr65plus := 0]
Step5a[cdr65plus > 1, cdr65plus := 1]

## Where not possible to do 0-4 vs 5-14, presume they are the same
names(RRest)[grepl("newrel_f", names(RRest))]
Step5b <- Step5[is.na(Step5$newrel_f15plus), ]
Step5b[, cdr1524 := (rrmdr_15plus_tx / (e_rr_pct_new / 100 * (e_inc_num_15plus)))]
Step5b[!is.finite(cdr1524), cdr1524 := 0]
Step5b[cdr1524 > 1, cdr1524 := 1]
cols <- c("cdr2534", "cdr3544", "cdr4554", "cdr5564", "cdr65plus")
Step5b[, (cols) := cdr1524]

Step5 <- rbind(Step5a, Step5b)
## Also calculating the CDR15plus
Step5[, cdr15plus := (rrmdr_15plus_tx / (e_rr_pct_new / 100 * (e_inc_num_15plus)))]
Step5$cdr15plus
Step5[!is.finite(cdr15plus), cdr15plus := 0]
Step5[cdr15plus > 1, cdr15plus := 1]

## Where not possible, for this year of data that implies confirmed & unconfirmed
## cases diagnosed or started on treatment are also not available, so assume cdr=0
## Step6<-RRest[is.na(RRest$rr_15plus), ]
## names(RRest)[grepl('rrmdr',names(RRest))]
## Step6<-Step6[is.na(Step6$rr_014), ]
## Step6[,cdr04:=0]
## Step6[,cdr514:=0]
## Also calculating the CDR014
## Step6[,cdr014:=0]

setdiff(names(Step5), names(Step4))
setdiff(names(Step4), names(Step5))
RRest15plus <- rbind(Step4, Step5)
RRest15plus <- RRest15plus[, c(
  "iso3",
  "cdr1524", "cdr2534", "cdr3544", "cdr4554",
  "cdr5564", "cdr65plus", "cdr15plus"
)]

RRest <- merge(RRest, RRest15plus, by = c("iso3"), all.x = TRUE)
names(RRest)[grepl("cdr", names(RRest))]


a <- RRest[
  ,
  .(
    iso3, year,
    cdr04, cdr514, cdr1524, cdr2534, cdr3544, cdr4554, cdr5564,
    cdr65plus, cdr014, cdr15plus, rrmdr_15plus_tx
  )
]


# distribution for CDRs
names(RRest)[grepl("e_inc_num_1", names(RRest))]
RRest[, cdr04ab := ((1 - cdr04) / cdr04) /
          ((e_inc_num_m04_hi - e_inc_num_m04_lo) / (3.92 * e_inc_num_m04))^2 - 1]
RRest[, cdr514ab := ((1 - cdr514) / cdr514) /
          ((e_inc_num_m514_hi - e_inc_num_m514_lo) / (3.92 * e_inc_num_m514))^2 - 1]
RRest[, cdr014ab := ((1 - cdr014) / cdr014) /
          ((e_inc_num_014_hi - e_inc_num_014_lo) / (3.92 * e_inc_num_014))^2 - 1]
RRest[, cdr15plusab := ((1 - cdr15plus) / cdr15plus) /
          ((e_inc_num_15plus_hi - e_inc_num_15plus_lo) / (3.92 * e_inc_num_15plus))^2 - 1]

RRest[, cdr1524ab := ((1 - cdr1524) / cdr1524) /
          ((e_inc_num_m1524_hi - e_inc_num_m1524_lo) / (3.92 * e_inc_num_m1524))^2 - 1]
RRest[, cdr2534ab := ((1 - cdr2534) / cdr2534) /
          ((e_inc_num_m2534_hi - e_inc_num_m2534_lo) / (3.92 * e_inc_num_m2534))^2 - 1]
RRest[, cdr3544ab := ((1 - cdr3544) / cdr3544) /
          ((e_inc_num_m3544_hi - e_inc_num_m3544_lo) / (3.92 * e_inc_num_m3544))^2 - 1]
RRest[, cdr4554ab := ((1 - cdr4554) / cdr4554) /
          ((e_inc_num_m4554_hi - e_inc_num_m4554_lo) / (3.92 * e_inc_num_m4554))^2 - 1]
RRest[, cdr5564ab := ((1 - cdr5564) / cdr5564) /
          ((e_inc_num_m5564_hi - e_inc_num_m5564_lo) / (3.92 * e_inc_num_m5564))^2 - 1]
RRest[, cdr65plusab := ((1 - cdr65plus) / cdr65plus) /
          ((e_inc_num_m65plus_hi - e_inc_num_m65plus_lo) / (3.92 * e_inc_num_m65plus))^2 - 1]

RRest[!is.finite(cdr04ab) | cdr04ab < 0, cdr04ab := 0] # NB CDR sampling needs to handle 0s
RRest[!is.finite(cdr514ab) | cdr514ab < 0, cdr514ab := 0] # NB CDR sampling needs to handle 0s
RRest[!is.finite(cdr014ab) | cdr014ab < 0, cdr014ab := 0] # NB CDR sampling needs to handle 0s
RRest[!is.finite(cdr15plusab) | cdr15plusab < 0, cdr15plusab := 0] # NB CDR sampling needs to handle 0s
RRest[!is.finite(cdr1524ab) | cdr1524ab < 0, cdr1524ab := 0] # NB CDR sampling needs to handle 0s
RRest[!is.finite(cdr2534ab) | cdr2534ab < 0, cdr2534ab := 0] # NB CDR sampling needs to handle 0s
RRest[!is.finite(cdr3544ab) | cdr3544ab < 0, cdr3544ab := 0] # NB CDR sampling needs to handle 0s
RRest[!is.finite(cdr4554ab) | cdr4554ab < 0, cdr4554ab := 0] # NB CDR sampling needs to handle 0s
RRest[!is.finite(cdr5564ab) | cdr5564ab < 0, cdr5564ab := 0] # NB CDR sampling needs to handle 0s
RRest[!is.finite(cdr65plusab) | cdr65plusab < 0, cdr65plusab := 0] # NB CDR sampling needs to handle 0s


RRestselect <- select(
  RRest, iso3, cdr014, cdr014ab, cdr15plus, cdr15plusab, cdr04, cdr04ab, cdr514, cdr514ab,
  cdr514, cdr514ab, cdr1524, cdr1524ab, cdr2534, cdr2534ab, cdr3544, cdr3544ab, cdr4554, cdr4554ab,
  cdr5564, cdr5564ab, cdr65plus, cdr65plusab, rrmdr_15plus_tx
)
write.csv(RRestselect, here("data/RRest.csv"), row.names = FALSE)
