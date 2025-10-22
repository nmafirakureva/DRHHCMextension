## adding in extras or make base PSA
rm(list=ls())

library(here)
library(data.table)
library(HEdtree)
set.seed(123)

PZ <- read.csv(here("data/DRHHCMparms.csv")) # parameter table
PZ <- parse.parmtable(PZ) # for concordance

load(here("data/FRF.Rdata")) # data on FQR prevalence

## data on paed RR CDRs
RRest <- fread(here("data/RRest.csv"))

RRest[, c("rrcdr.a", "rrcdr.b") := .(cdr014 * cdr014ab, (1 - cdr014) * cdr014ab)]
RRest[, c("cdr014", "cdr014ab") := NULL]
RRest[, c("rrcdr04.a", "rrcdr04.b") := .(cdr04 * cdr04ab, (1 - cdr04) * cdr04ab)]
RRest[, c("cdr04", "cdr04ab") := NULL]
RRest[, c("rrcdr514.a", "rrcdr514.b") := .(cdr514 * cdr514ab, (1 - cdr514) * cdr514ab)]
RRest[, c("cdr514", "cdr514ab") := NULL]
RRest[, c("rrcdr1524.a", "rrcdr1524.b") := .(cdr1524 * cdr1524ab, (1 - cdr1524) * cdr1524ab)]
RRest[, c("cdr1524", "cdr1524ab") := NULL]
RRest[, c("rrcdr2534.a", "rrcdr2534.b") := .(cdr2534 * cdr2534ab, (1 - cdr2534) * cdr2534ab)]
RRest[, c("cdr2534", "cdr2534ab") := NULL]
RRest[, c("rrcdr3544.a", "rrcdr3544.b") := .(cdr3544 * cdr3544ab, (1 - cdr3544) * cdr3544ab)]
RRest[, c("cdr3544", "cdr3544ab") := NULL]
RRest[, c("rrcdr4554.a", "rrcdr4554.b") := .(cdr4554 * cdr4554ab, (1 - cdr4554) * cdr4554ab)]
RRest[, c("cdr4554", "cdr4554ab") := NULL]
RRest[, c("rrcdr5564.a", "rrcdr5564.b") := .(cdr5564 * cdr5564ab, (1 - cdr5564) * cdr5564ab)]
RRest[, c("cdr5564", "cdr5564ab") := NULL]
RRest[, c("rrcdr65plus.a", "rrcdr65plus.b") := .(cdr65plus * cdr65plusab, (1 - cdr65plus) * cdr65plusab)]
RRest[, c("cdr65plus", "cdr65plusab") := NULL]
RRest[, c("rrcdr15plus.a", "rrcdr15plus.b") := .(cdr15plus * cdr15plusab, (1 - cdr15plus) * cdr15plusab)]
RRest[, c("cdr15plus", "cdr15plusab") := NULL]


## use regional averages where missing
K <- fread(here("data/TB_notifications_2020-10-15.csv"))
K <- unique(K[, .(iso3, g_whoregion)])
RRest <- merge(RRest, K)

RRestav <- RRest[rrcdr.a + rrcdr.b > 0,
  .(
    rrcdr.av = mean(rrcdr.a), rrcdr.bv = mean(rrcdr.b),
    rrcdr04.av = mean(rrcdr04.a), rrcdr04.bv = mean(rrcdr04.b),
    rrcdr514.av = mean(rrcdr514.a), rrcdr514.bv = mean(rrcdr514.b),
    rrcdr1524.av = mean(rrcdr1524.a), rrcdr1524.bv = mean(rrcdr1524.b),
    rrcdr2534.av = mean(rrcdr2534.a), rrcdr2534.bv = mean(rrcdr2534.b),
    rrcdr3544.av = mean(rrcdr3544.a), rrcdr3544.bv = mean(rrcdr3544.b),
    rrcdr4554.av = mean(rrcdr4554.a), rrcdr4554.bv = mean(rrcdr4554.b),
    rrcdr5564.av = mean(rrcdr5564.a), rrcdr5564.bv = mean(rrcdr5564.b),
    rrcdr65plus.av = mean(rrcdr65plus.a), rrcdr65plus.bv = mean(rrcdr65plus.b),
    rrcdr15plus.av = mean(rrcdr15plus.a), rrcdr15plus.bv = mean(rrcdr15plus.b)
  ),
  by = g_whoregion
]

RRest <- merge(RRest, RRestav, by = "g_whoregion", all.x = TRUE)
RRest[rrcdr.a + rrcdr.b == 0, c("rrcdr.a", "rrcdr.b") := .(rrcdr.av, rrcdr.bv)]
RRest[rrcdr04.a + rrcdr04.b == 0, c("rrcdr04.a", "rrcdr04.b") := .(rrcdr04.av, rrcdr04.bv)]
RRest[rrcdr514.a + rrcdr514.b == 0, c("rrcdr514.a", "rrcdr514.b") := .(rrcdr514.av, rrcdr514.bv)]
RRest[rrcdr1524.a + rrcdr1524.b == 0, c("rrcdr1524.a", "rrcdr1524.b") := .(rrcdr1524.av, rrcdr1524.bv)]
RRest[rrcdr2534.a + rrcdr2534.b == 0, c("rrcdr2534.a", "rrcdr2534.b") := .(rrcdr2534.av, rrcdr2534.bv)]
RRest[rrcdr3544.a + rrcdr3544.b == 0, c("rrcdr3544.a", "rrcdr3544.b") := .(rrcdr3544.av, rrcdr3544.bv)]
RRest[rrcdr4554.a + rrcdr4554.b == 0, c("rrcdr4554.a", "rrcdr4554.b") := .(rrcdr4554.av, rrcdr4554.bv)]
RRest[rrcdr5564.a + rrcdr5564.b == 0, c("rrcdr5564.a", "rrcdr5564.b") := .(rrcdr5564.av, rrcdr5564.bv)]
RRest[rrcdr65plus.a + rrcdr65plus.b == 0, c("rrcdr65plus.a", "rrcdr65plus.b") := .(rrcdr65plus.av, rrcdr65plus.bv)]
RRest[rrcdr15plus.a + rrcdr15plus.b == 0, c("rrcdr15plus.a", "rrcdr15plus.b") := .(rrcdr15plus.av, rrcdr15plus.bv)]
RRest[, c("g_whoregion", "rrcdr.av", "rrcdr.bv") := NULL]



## load up contact data
nrep <- 1e3                             #number of reps for PSA
## ======= children 0-4
load(here("data/DLC.Rdata")) # parent data for children 0-4
PSA <- DLC[rep(1:nrow(DLC), nrep), ] # build PSA data frame
PSA[, repn := rep(1:nrep, each = nrow(DLC))]

## ======= children 5-14
load(here("data/DLO.Rdata")) # parent data for children 5-14
PSO <- DLO[rep(1:nrow(DLO), nrep), ] # build PSA data frame
PSO[, repn := rep(1:nrep, each = nrow(DLO))]

## ======= adults 15-24
load(here("data/DLO15.Rdata")) # parent data for adults 15-24
PSO15 <- DLO15[rep(1:nrow(DLO15), nrep), ] # build PSA data frame
PSO15[, repn := rep(1:nrep, each = nrow(DLO15))]

## ======= adults 25-34
load(here("data/DLO25.Rdata")) # parent data for adults 25-34
PSO25 <- DLO25[rep(1:nrow(DLO25), nrep), ] # build PSA data frame
PSO25[, repn := rep(1:nrep, each = nrow(DLO25))]

## ======= adults 35-44
load(here("data/DLO35.Rdata")) # parent data for adults 35-44
PSO35 <- DLO35[rep(1:nrow(DLO35), nrep), ] # build PSA data frame
PSO35[, repn := rep(1:nrep, each = nrow(DLO35))]


## ======= adults 45-54
load(here("data/DLO45.Rdata")) # parent data for adults 45-54
PSO45 <- DLO45[rep(1:nrow(DLO45), nrep), ] # build PSA data frame
PSO45[, repn := rep(1:nrep, each = nrow(DLO45))]

## ======= adults 55-64
load(here("data/DLO55.Rdata")) # parent data for adults 55-64
PSO55 <- DLO55[rep(1:nrow(DLO55), nrep), ] # build PSA data frame
PSO55[, repn := rep(1:nrep, each = nrow(DLO55))]

## ======= adults 65+
load(here("data/DLO65.Rdata")) # parent data for adults 65+
PSO65 <- DLO65[rep(1:nrow(DLO65), nrep), ] # build PSA data frame
PSO65[, repn := rep(1:nrep, each = nrow(DLO65))]


## variables needed for PSA
PSA[, az := rep(1, nrow(PSA))] # dummy ages for functions defined like that
PSA[, cm := cdr04]
PSA[, cab := cdr04ab]
PSA[, acat := "[0,5)"] # age group
PSO[, az := rep(10, nrow(PSO))] # dummy ages for functions defined like that
PSO[, cm := cdr514]
PSO[, cab := cdr514ab]
PSO[, acat := "[5,15)"] # age group
PSO15[, az := rep(20, nrow(PSO15))] # dummy ages for functions defined like that
PSO15[, cm := cdr1524]
PSO15[, cab := cdr1524ab]
PSO15[, acat := "[15,25)"] # age group
PSO25[, az := rep(30, nrow(PSO25))] # dummy ages for functions defined like that
PSO25[, cm := cdr2534]
PSO25[, cab := cdr2534ab]
PSO25[, acat := "[25,35)"] # age group
PSO35[, az := rep(40, nrow(PSO35))] # dummy ages for functions defined like that
PSO35[, cm := cdr3544]
PSO35[, cab := cdr3544ab]
PSO35[, acat := "[35,45)"] # age group
PSO45[, az := rep(50, nrow(PSO45))] # dummy ages for functions defined like that
PSO45[, cm := cdr4554]
PSO45[, cab := cdr4554ab]
PSO45[, acat := "[45,55)"] # age group
PSO55[, az := rep(60, nrow(PSO55))] # dummy ages for functions defined like that
PSO55[, cm := cdr5564]
PSO55[, cab := cdr5564ab]
PSO55[, acat := "[55,65)"] # age group
PSO65[, az := rep(70, nrow(PSO65))] # dummy ages for functions defined like that
PSO65[, cm := cdr65_Inf]
PSO65[, cab := cdr65_Infab]
PSO65[, acat := "[65,Inf)"] # age group

## add uncertainty in HHC: log normal approximation, including pulmonary SA factor
PSA[, u5hhc := pfac * rlnorm(nrow(PSA), u5hhc.l, u5hhc.sdl)]
PSO[, o5hhc := pfac * rlnorm(nrow(PSO), o5hhc.l, o5hhc.sdl)]
PSO15[, o15hhc := pfac * rlnorm(nrow(PSO15), o15hhc.l, o15hhc.sdl)]
PSO25[, o25hhc := pfac * rlnorm(nrow(PSO25), o25hhc.l, o25hhc.sdl)]
PSO35[, o35hhc := pfac * rlnorm(nrow(PSO35), o35hhc.l, o35hhc.sdl)]
PSO45[, o45hhc := pfac * rlnorm(nrow(PSO45), o45hhc.l, o45hhc.sdl)]
PSO55[, o55hhc := pfac * rlnorm(nrow(PSO55), o55hhc.l, o55hhc.sdl)]
PSO65[, o65hhc := pfac * rlnorm(nrow(PSO65), o65hhc.l, o65hhc.sdl)]

## join these after harmonizing names
del <- grep("l$", names(PSA), value = TRUE)
PSA[, c(del) := NULL]
del <- grep("l$", names(PSO), value = TRUE)
PSO[, c(del) := NULL]
del <- grep("l$", names(PSO15), value = TRUE)
PSO15[, c(del) := NULL]
del <- grep("l$", names(PSO25), value = TRUE)
PSO25[, c(del) := NULL]
del <- grep("l$", names(PSO35), value = TRUE)
PSO35[, c(del) := NULL]
del <- grep("l$", names(PSO45), value = TRUE)
PSO45[, c(del) := NULL]
del <- grep("l$", names(PSO55), value = TRUE)
PSO55[, c(del) := NULL]
del <- grep("l$", names(PSO65), value = TRUE)
PSO65[, c(del) := NULL]



(nmz <- grep("hhc", names(PSA), value = TRUE))
who <- which(names(PSA) %in% nmz)
nmz <- gsub("u5", "", nmz)
names(PSA)[who] <- nmz

(nmz <- grep("hhc", names(PSO), value = TRUE))
who <- which(names(PSO) %in% nmz)
nmz <- gsub("o5", "", nmz)
names(PSO)[who] <- nmz

(nmz <- grep("hhc", names(PSO15), value = TRUE))
who <- which(names(PSO15) %in% nmz)
nmz <- gsub("o15", "", nmz)
names(PSO15)[who] <- nmz

(nmz <- grep("hhc", names(PSO25), value = TRUE))
who <- which(names(PSO25) %in% nmz)
nmz <- gsub("o25", "", nmz)
names(PSO25)[who] <- nmz

(nmz <- grep("hhc", names(PSO35), value = TRUE))
who <- which(names(PSO35) %in% nmz)
nmz <- gsub("o35", "", nmz)
names(PSO35)[who] <- nmz

(nmz <- grep("hhc", names(PSO45), value = TRUE))
who <- which(names(PSO45) %in% nmz)
nmz <- gsub("o45", "", nmz)
names(PSO45)[who] <- nmz

(nmz <- grep("hhc", names(PSO55), value = TRUE))
who <- which(names(PSO55) %in% nmz)
nmz <- gsub("o55", "", nmz)
names(PSO55)[who] <- nmz

(nmz <- grep("hhc", names(PSO65), value = TRUE))
who <- which(names(PSO65) %in% nmz)
nmz <- gsub("o65", "", nmz)
names(PSO65)[who] <- nmz


## join
PSA <- rbind(PSA, PSO, PSO15, PSO25, PSO35, PSO45, PSO55, PSO65, fill = TRUE)
PSA[, hhc.sd := NULL]
rm(PSO, PSO15, PSO25, PSO35, PSO45, PSO55, PSO65)



## convert to beta a/b parms for both age cats
PSA[, c("cdr.a", "cdr.b") := .(cm * cab, (1 - cm) * cab)]
PSA[, c(
  "cdr04", "cdr04ab", "cdr514", "cdr514ab", "cdr1524", "cdr1524ab",
  "cdr2534", "cdr2534ab", "cdr3544", "cdr3544ab", "cdr4554", "cdr4554ab",
  "cdr5564", "cdr5564ab", "cdr65_Inf", "cdr65_Infab"
) := NULL]
PSA[, c("cm", "cab") := NULL]


## merge in secondline data NOTE would need altering if nrep!=1e3
PSA <- merge(PSA, FRF[, .(iso3, repn = id, FQR = fqr)], by = c("iso3", "repn")) #


## merge in rrcdr
PSA <- merge(PSA, RRest[, .(
  iso3, rrmdr_15plus_tx,
  rrcdr04.a, rrcdr04.b,
  rrcdr514.a, rrcdr514.b,
  rrcdr1524.a, rrcdr1524.b,
  rrcdr2534.a, rrcdr2534.b,
  rrcdr3544.a, rrcdr3544.b,
  rrcdr4554.a, rrcdr4554.b,
  rrcdr5564.a, rrcdr5564.b,
  rrcdr65plus.a, rrcdr65plus.b,
  rrcdr15plus.a, rrcdr15plus.b
)],
by = "iso3", all.x = TRUE
)


names(PSA)
unique(PSA$acat)
## unify the rr cdr parameters
PSA[acat == "[0,5)", c("rrcdr.a", "rrcdr.b") := .(rrcdr04.a, rrcdr04.b)]
PSA[acat == "[5,15)", c("rrcdr.a", "rrcdr.b") := .(rrcdr514.a, rrcdr514.b)]
PSA[acat == "[15,25)", c("rrcdr.a", "rrcdr.b") := .(rrcdr1524.a, rrcdr1524.b)]
PSA[acat == "[25,35)", c("rrcdr.a", "rrcdr.b") := .(rrcdr2534.a, rrcdr2534.b)]
PSA[acat == "[35,45)", c("rrcdr.a", "rrcdr.b") := .(rrcdr3544.a, rrcdr3544.b)]
PSA[acat == "[45,55)", c("rrcdr.a", "rrcdr.b") := .(rrcdr4554.a, rrcdr4554.b)]
PSA[acat == "[55,65)", c("rrcdr.a", "rrcdr.b") := .(rrcdr5564.a, rrcdr5564.b)]
PSA[acat == "[65,Inf)", c("rrcdr.a", "rrcdr.b") := .(rrcdr65plus.a, rrcdr65plus.b)]

PSA[, c(
  "rrcdr04.a", "rrcdr04.b", "rrcdr514.a", "rrcdr514.b", "rrcdr1524.a", "rrcdr1524.b",
  "rrcdr2534.a", "rrcdr2534.b", "rrcdr3544.a", "rrcdr3544.b", "rrcdr4554.a", "rrcdr4554.b",
  "rrcdr5564.a", "rrcdr5564.b", "rrcdr65plus.a", "rrcdr65plus.b"
) := NULL]
PSA[cdr.a + cdr.b == 0, c("cdr.a", "cdr.b") := .(1e-3, 1e-3)] # safety

## checks
PSA[, summary(hhc)]
PSA[repn == 1 & az == 1, sum(rrmdr_15plus_tx) / 2e5]
PSA[repn == 1 & az == 1, sum(rrmdr_15plus_tx)] # 170K

## concordance (assuming all RR index cases):
## NOTE read in PZ for this parameter
## NOTE at level of country x replicate
set.seed(123)
concord <- as.data.table(expand.grid(
  iso3 = PSA[, unique(iso3)],
  repn = 1:PSA[, max(repn)]
))
concord[, concord := PZ$concord$r(nrow(concord))]
PSA <- merge(PSA, concord, by = c("iso3", "repn"))


## checks
PSA[iso3 == "USA"]
PSA[iso3 == "IND"]
PSA[, summary(hhc)]
PSA[repn == 1, sum(rrmdr_15plus_tx) / 6e5] # 170K
PSA[repn == 1 & az == 1, sum(rrmdr_15plus_tx)] # 170K

save(PSA, file = here("data/PSA.Rdata"))

load(file = here("data/PSA.Rdata"))


## === HIV splits
H <- fread(here("data/TB_burden_countries_2020-10-15.csv")) # for HIV in TB
mxyr <- max(H$year)
H <- H[year == mxyr] # most recent
H <- H[, .(iso3, e_tbhiv_prct)]
D <- fread(here("data/TB_notifications_2020-10-15.csv")) # for ART coverage
D <- D[year == mxyr]
D <- D[, .(iso3, artprop = newrel_art / newrel_hivpos)]
H <- merge(H[, .(iso3, hivprop = e_tbhiv_prct / 1e2)], D, by = "iso3")


## safety
H[!is.finite(hivprop), artprop := 0]
H[!is.finite(artprop), artprop := 0]
H[!is.finite(hivprop), hivprop := 0]
PSA <- merge(PSA, H, by = "iso3")

## scale down using HIV HH concordance for children
PSA[
  acat == "[0,5)",
  hivprop := hivprop * PZ$HHhivprev04$r(nrow(PSA) / 8)
] # child infection risk
PSA[
  acat == "[5,15)",
  hivprop := hivprop * PZ$HHhivprev514$r(nrow(PSA) / 8)
] # child infection risk

# TODO: Change this to adult infection risk
PSA[
  acat == "[15,25)",
  hivprop := hivprop * PZ$HHhivprev514$r(nrow(PSA) / 8)
] # placeholder infection risk
PSA[
  acat == "[25,35)",
  hivprop := hivprop * PZ$HHhivprev514$r(nrow(PSA) / 8)
]
PSA[
  acat == "[35,45)",
  hivprop := hivprop * PZ$HHhivprev514$r(nrow(PSA) / 8)
]
PSA[
  acat == "[45,55)",
  hivprop := hivprop * PZ$HHhivprev514$r(nrow(PSA) / 8)
]
PSA[
  acat == "[55,65)",
  hivprop := hivprop * PZ$HHhivprev514$r(nrow(PSA) / 8)
]
PSA[
  acat == "[65,Inf)",
  hivprop := hivprop * PZ$HHhivprev514$r(nrow(PSA) / 8)
]

save(PSA, file = here("data/PSA.Rdata"))

