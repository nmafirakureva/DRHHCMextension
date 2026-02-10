## This file includes the data download and cleaning/preparation for:
## - world bank covariate data for household structure modelling
## - global health observatory life-table data

rm(list = ls())
## ===================== world bank covariate data
library(wbstats)
library(data.table)

if (!("wbmr.Rdata" %in% list.files(here("data")))) {
  new_wb_cache <- wb_cache()

  IDS <- c(
    "NY.GDP.PCAP.KD",
    "SP.DYN.LE00.IN",
    "SP.DYN.IMRT.IN", #GDP, LE, infant mort
    "SP.POP.TOTL",
    "SP.POP.0014.TO", #total pop, <15 pop
    "SI.POV.GINI",
    "SP.URB.TOTL.IN.ZS", #GINI & %urban
    "EN.POP.DNST",
    "SP.DYN.TFRT.IN" #pop density,total fert
  )

  wb_dat <- wb(indicator = IDS)
  names(wb_dat)

  wb_countries <- wbcountries()
  names(wb_countries)

  wb_dat <- merge(
    wb_dat,
    y = wb_countries[c("iso2c", "region", "iso3c")],
    by = "iso3c",
    all.x = TRUE
  )

  unique(wb_dat$region)
  wb_dat <- subset(wb_dat, region != "Aggregates")

  wb <- as.data.table(wb_dat)
  wb[, iso3 := iso3c]
  wb[, iso3c := NULL]

  setkey(wb, iso3)

  names(wb)

  wbmr <- wb[, .SD[date == max(date), ], by = .(iso3, indicator)] #most recents

  # number of indicators per country
  wbmr[, length(unique(indicator)), by = iso3]

  save(wbmr, wb, file = here('data/wbmr.Rdata'))
} else {
  load(here('data/wbmr.Rdata'))
}

# load('data/CY2.Rdata')
# wbcs <- merge(wb,CY2,by='iso3',all.x = TRUE)
# wbcs <- wbcs[!is.na(DHS)]               #only the DHS countries
# wbcs[,cy:=as.integer(date)]
# wbcs[,dst:=abs(cy-year)]              #absolute difference from survey date
# wbcs <- wbcs[,.SD[dst==min(dst),],by=iso3] #closest to surveys
# wbcs[dst>0]
# save(wbcs,file='data/wbcs.Rdata')
#
# load('data/isodict.Rdata')
# tmp <- ISO[,.(iso3,g_whoregion)]
# mf <- model.frame(formula=~g_whoregion,data=tmp)
# XX2 <- model.matrix(mf,data=tmp)

load(here('data/DHSISO.Rdata'))
load(here('data/DHS.Rdata'))
wbcs <- merge(wb, dhscodes, by = 'iso3', all.x = TRUE)
wbcs <- wbcs[!is.na(DHS)] #only the DHS countries
wbcs[, cy := as.integer(date)]
wbcs[, dst := abs(cy - year)] #absolute difference from survey date
wbcs <- wbcs[, .SD[dst == min(dst), ], by = iso3] #closest to surveys
wbcs[dst > 0]
wbcs[, length(unique(iso3))] #76 surveys
save(wbcs, file = here('data/wbcs.Rdata'))

summary(wbcs$value)
tmp <- ISO[, .(iso3, g_whoregion)]
# tmp <- tmp[iso3!='IND'] ## remove IND for now
mf <- model.frame(formula = ~g_whoregion, data = tmp)
XX2 <- model.matrix(mf, data = tmp)


## cast for comparison
## for modelling
XX <- dcast(
  wbcs[, .(iso3, region, indicatorID, value)],
  iso3 + region ~ indicatorID,
  value.var = 'value'
)
# fill in missing values by mean
for (i in 2:ncol(XX)) {
  XX[is.na(XX[[i]]), (i) := mean(XX[[i]], na.rm = TRUE), by = region]
}
XX[, region := NULL]
# XX <- XX[iso3!='IND'] ## remove IND for now
XX[, SI.POV.GINI := NULL]
XX[, FRACK := SP.POP.0014.TO / SP.POP.TOTL]
XX[, SP.POP.0014.TO := NULL]
XX[, SP.POP.TOTL := NULL]
head(XX)
dim(XX)
summary(XX)

save(XX, file = here('data/XX.Rdata'))

XX2 <- merge(
  ISO[, .(iso3, g_whoregion)],
  XX,
  by = 'iso3',
  all.x = FALSE,
  all.y = TRUE
)
tmp <- XX2
tmp <- tmp[, 2:ncol(tmp), with = FALSE]
mf <- model.frame(formula = ~., data = tmp)
tmp <- model.matrix(mf, data = tmp)
XX2 <- tmp
save(XX2, file = here('data/XX2.Rdata'))

## for prediction
XP <- dcast(
  wbmr[, .(iso3, indicatorID, value)],
  iso3 ~ indicatorID,
  value.var = 'value'
)
# XP <- XP[iso3!='IND'] ## remove IND for now]
XP[, SI.POV.GINI := NULL]
XP[, FRACK := SP.POP.0014.TO / SP.POP.TOTL]
XP[, SP.POP.0014.TO := NULL]
XP[, SP.POP.TOTL := NULL]
XP
dim(XP)
XP <- XP[
  !is.na(
    EN.POP.DNST +
      NY.GDP.PCAP.KD +
      SP.DYN.IMRT.IN +
      SP.URB.TOTL.IN.ZS +
      FRACK +
      SP.DYN.LE00.IN +
      SP.DYN.TFRT.IN
  ),
]
save(XP, file = here('data/XP.Rdata'))

XP2 <- merge(
  ISO[, .(iso3, g_whoregion)],
  XP,
  by = 'iso3',
  all.x = FALSE,
  all.y = TRUE
)
# XP2 <- XP2[iso3!='IND'] ## remove IND for now
tmp <- XP2
tmp <- tmp[, 2:ncol(tmp), with = FALSE]
mf <- model.frame(formula = ~., data = tmp)
tmp <- model.matrix(mf, data = tmp)
XP2 <- tmp
save(XP2, file = here('data/XP2.Rdata'))

## ============== life table data

library(rgho)
## nMx - age-specific death rate between ages x and x+n	LIFE_0000000029
## nqx - probability of dying between ages x and x+n	LIFE_0000000030
## lx - number of people left alive at age x	LIFE_0000000031
## ndx - number of people dying between ages x and x+n	LIFE_0000000032
## nLx - person-years lived between ages x and x+n	LIFE_0000000033
## Tx - person-years lived above age x	LIFE_0000000034
## ex - expectation of life at age x	LIFE_0000000035

## search_codes("life", dimension = "GHO")
## search_codes("LIFE_0000000035", dimension = "GHO")

result <- get_gho_data(
  code = "LIFE_0000000035",
  filter = list(
    YEAR = 2021
  )
)

## print(result)
## print(result, width = Inf)
names(result)
unique(result$AGEGROUP)
res <- as.data.table(result)
res$AGEGROUP <- gsub('AGEGROUP_YEARS', '', res$AGEGROUP)
unique(res$AGEGROUP)

res <- res[, .(iso3 = COUNTRY, AGEGROUP, REGION, sex = SEX, LE = NumericValue)]
res$agegp <- factor(
  res$AGEGROUP,
  levels = c(
    "00-01",
    "01-04",
    "05-09",
    "10-14",
    "15-19",
    "20-24",
    "25-29",
    "30-34",
    "35-39",
    "40-44",
    "45-49",
    "50-54",
    "55-59",
    "60-64",
    "65-69",
    "70-74",
    "75-79",
    "80-84",
    "85PLUS"
  ),
  labels = c(
    "[0,1)",
    "[1,5)",
    "[5,10)",
    "[10,15)",
    "[15,20)",
    "[20,25)",
    "[25,30)",
    "[30,35)",
    "[35,40)",
    "[40,45)",
    "[45,50)",
    "[50,55)",
    "[55,60)",
    "[60,65)",
    "[65,70)",
    "[70,75)",
    "[75,80)",
    "[80,85)",
    "[85,inf)"
  ),
  ordered = TRUE
)
unique(res$agegp)
# res <- res[agegp %in% c('[0,1)','[1,5)','[5,10)','[10,15)'),]
# res$agegp <- as.character(res$agegp)
# res$agegp <- factor(res$agegp,levels=c('[0,1)','[1,5)','[5,10)','[10,15)'),ordered=TRUE)
# unique(res$agegp)
# levels(res$agegp)

## same region codes
res[, g_whoregion := REGION]
res[REGION == 'SEAR', g_whoregion := 'SEA']
res[, REGION := NULL]

## new agegroup codes
# res[,agegp:=AGEGROUP]
# res[agegp=="00-01",agegp:='[0,1)']
# res[agegp=="01-04",agegp:='[1,5)']
# res[agegp=="05-09",agegp:='[5,10)']
# res[agegp=="10-14",agegp:='[10,15)']
res[, AGEGROUP := NULL]
# res$agegp <- factor(res$agegp,levels=c('[0,1)','[1,5)','[5,10)','[10,15)'),ordered=TRUE)

## ditch non-countries
res <- res[!is.na(iso3)]
res <- res[, .(LE = mean(LE)), by = .(iso3, g_whoregion, agegp)]
res <- res[order(iso3, agegp)]
setkey(res, iso3)

## check
res['AFG']
res['ZWE']
res['GBR']

# g_whoregion seems empty from above
# add g_whoregion
res[, g_whoregion := NULL]
res <- merge(
  ISO[, .(iso3, g_whoregion)],
  res,
  by = 'iso3',
  all.x = FALSE,
  all.y = TRUE
)

## check
res['AFG']
res['ZWE']
res['GBR']

## save out
LEA <- res
save(LEA, file = here('data/LEA.Rdata'))
