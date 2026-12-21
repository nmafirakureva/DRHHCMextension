## This file reads in the parameters for the model, constructs all the
## necessary distributions and defines the functions that are needed in the

## PTcov  - defines intervention

## read in data & build distributions (second version with automatic test output)
PD <- read.csv(here("data/DRHHCMparms.csv"))
PZ <- parse.parmtable(data = PD) # build parameter object no test
## ## uncomment below to generate test plots etc:
## if (!file.exists(here("data/test"))) dir.create(here("data/test"))
## PZ <- parse.parmtable(
##   data = PD, # test!
##   outfile = here("data/zzout.csv"),
##   testdir = here("data/test")
## )
## montage *.png -mode concatenate -tile 5x6 zout.jpg
names(PZ) #check what we've got


DD <- read.csv(here("data/CFRtab.csv"))
DP <- parse.parmtable(data = DD) #build parameter object no test

## CFR log ORs by age
cfr_or <- fread(here("data/cfr_or.csv"))

## =========== function definitions ===============
oddit <- function(x) x / (1 - x)
ioddit <- function(x) x / (1 + x)
logit <- function(x) log(oddit(x))
ilogit <- function(x) ioddit(exp(x))
sumxy <- function(x, y) sum(x * y)
ssum <- function(x) sqrt(sum(x^2)) # this was missing in the original code


## == co-prevalence (empirical)
coprev <- function(a, hinco = FALSE) {
  if (length(a) > 1 & length(hinco) == 1) {
    hinco <- rep(hinco, length(a))
  }
  tmp <- PZ$coprevDRkids$r(length(a)) / 1e2 # NOTE swtiched to Shah
  older <- a >= 15
  if (sum(older) > 0) {
    tmp[older] <- PZ$coprevDRadults$r(sum(older)) / 1e2 # NOTE swtiched to Velen
  }
  tmp
}
## coprev(1:10,c(rep(FALSE,5),rep(TRUE,5)))

## == CFR on tx
## TODO HIV+
CFRtxY <- function(acat, hiv = 0, art = 0) {
  # NB optimized for clarity not speed
  if (length(acat) > 1 & length(hiv) == 1) {
    hiv <- rep(hiv, length(acat))
  }
  if (length(acat) > 1 & length(art) == 1) {
    art <- rep(art, length(acat))
  }
  tmp <- rep(0, length(acat))

  ## child sector:
  sel <- acat == "[0,5)"
  if (any(sel)) {
    tmp[sel] <- DP$`lgtCFR_att1_15-24`$r(sum(sel)) # HIV-ve ref cat
    msl <- as.numeric(cfr_or[acat == "0-4"][, .(mu, sdlog)]) # grab OR parms
    shft <- rnorm(n = sum(sel), mean = msl[1], sd = msl[2])
    tmp[sel] <- tmp[sel] + shft #apply OR on logit scake
    tmp[sel] <- ilogit(tmp[sel]) # reverse transform
  }
  sel <- acat == "[5,15)"
  if (any(sel)) {
    tmp[sel] <- DP$`lgtCFR_att1_15-24`$r(sum(sel)) # HIV-ve ref cat
    msl <- as.numeric(cfr_or[acat == "10-14"][, .(mu, sdlog)]) # best OR
    shft <- rnorm(n = sum(sel), mean = msl[1], sd = msl[2])
    tmp[sel] <- tmp[sel] + shft # apply OR on logit scake
    tmp[sel] <- ilogit(tmp[sel]) # reverse transform
  }

  ## tmp <- PZ$ontxY$r(length(acat))
  ## sel <- acat == "[0,5)"
  ## if (any(sel)) {
  ##   ## DONE by default!
  ## }
  ## sel <- acat == "[5,15)"
  ## if (any(sel)) {
  ##   tmp[sel] <- PZ$ontxO$r(sum(sel)) # NB this could be achieved in  the tree model
  ## }
  ## ## HIV/ART for kids:
  ## sel <- acat == "[0,5)" | acat == "[5,15)"
  ## selh <- sel & hiv > 0
  ## sela <- sel & art > 0
  ## if (any(selh | sela)) {
  ##   ## hivartOR
  ##   Z <- PZ$hivartOR$r(sum(sel))
  ##   tmp[sel] <- logit(tmp[sel]) # transform
  ##   if (any(selh)) {
  ##     tmp[sel & hiv > 0] <- tmp[sel & hiv > 0] + Z[sel & hiv > 0, 1]
  ##   }
  ##   if (any(sela)) {
  ##     tmp[sela] <- tmp[sela] + Z[sela, 2]
  ##   }
  ##   tmp[sel] <- ilogit(tmp[sel]) # inverse transform
  ## }

  ## adults:
  sel <- acat == "[15,25)"
  if (any(sel)) {
    tmp[sel] <- DP$`lgtCFR_att1_15-24`$r(sum(sel)) # HIV-ve
    tmp[sel] <- ilogit(tmp[sel]) # reverse transform
  }
  sel <- acat == "[25,35)"
  if (any(sel)) {
    tmp[sel] <- DP$`lgtCFR_att1_25-34`$r(sum(sel)) # HIV-ve
    tmp[sel] <- ilogit(tmp[sel]) # reverse transform
  }
  sel <- acat == "[35,45)"
  if (any(sel)) {
    tmp[sel] <- DP$`lgtCFR_att1_35-44`$r(sum(sel)) # HIV-ve
    tmp[sel] <- ilogit(tmp[sel]) # reverse transform
  }
  sel <- acat == "[45,55)"
  if (any(sel)) {
    tmp[sel] <- DP$`lgtCFR_att1_45-54`$r(sum(sel)) # HIV-ve
    tmp[sel] <- ilogit(tmp[sel]) # reverse transform
  }
  sel <- acat == "[55,65)"
  if (any(sel)) {
    tmp[sel] <- DP$`lgtCFR_att1_55-64`$r(sum(sel)) # HIV-ve
    tmp[sel] <- ilogit(tmp[sel]) # reverse transform
  }
  sel <- acat == "[65,Inf)"
  if (any(sel)) {
    tmp[sel] <- DP$`lgtCFR_att1_65+`$r(sum(sel)) # HIV-ve
    tmp[sel] <- ilogit(tmp[sel]) # reverse transform
  }
  tmp
}


## TEST
CFRtxY(rep("[5,15)", 10)) # test
CFRtxY(rep("[55,65)", 10)) # test
CFRtxY(c(
  "[0,5)",
  "[5,15)",
  "[15,25)",
  "[25,35)",
  "[35,45)",
  "[45,55)",
  "[55,65)",
  "[65,Inf)"
))


## == CFR off tx
## TODO HIV+
CFRtxN <- function(acat, hiv = 0, art = 0) {
  if (length(acat) > 1 & length(hiv) == 1) {
    hiv <- rep(hiv, length(acat))
  }
  if (length(acat) > 1 & length(art) == 1) {
    art <- rep(art, length(acat))
  }
  tmp <- rep(0, length(acat)) # default a<5 and hiv=art=0

  sel <- acat == "[0,5)"
  if (any(sel)) {
    tmp[sel] <- DP$`lgtCFR_att0_15-24`$r(sum(sel)) # HIV-ve
    msl <- as.numeric(cfr_or[acat == "0-4"][, .(mu, sdlog)]) # grab OR parms
    shft <- rnorm(n = sum(sel), mean = msl[1], sd = msl[2])
    tmp[sel] <- tmp[sel] + shft # apply OR on logit scake
    tmp[sel] <- ilogit(tmp[sel]) # reverse transform
  }
  sel <- acat == "[5,15)"
  if (any(sel)) {
    tmp[sel] <- DP$`lgtCFR_att0_15-24`$r(sum(sel)) # HIV-ve
    msl <- as.numeric(cfr_or[acat == "10-14"][, .(mu, sdlog)]) # grab OR parms
    shft <- rnorm(n = sum(sel), mean = msl[1], sd = msl[2])
    tmp[sel] <- tmp[sel] + shft # apply OR on logit scake
    tmp[sel] <- ilogit(tmp[sel]) # reverse transform
  }

  ##   sel <- acat == "[0,5)"
  ## if (any(sel)) {
  ##   tmp[sel & hiv > 0 & art == 0] <- PZ$notxHY$r(sum(sel & hiv > 0 & art == 0)) # u5,HIV+,ART-
  ##   tmp[sel & hiv > 0 & art > 0] <- PZ$notxHAY$r(sum(sel & hiv > 0 & art > 0)) # u5,HIV+,ART+
  ## }
  ## sel <- acat == "[5,15)"
  ## if (any(sel)) {
  ##   tmp[sel] <- PZ$notxO$r(sum(sel)) # o5, HIV-ve
  ##   tmp[sel & hiv > 0 & art == 0] <- PZ$notxHO$r(sum(sel & hiv > 0 & art == 0)) # o5,HIV+,ART-
  ##   tmp[sel & hiv > 0 & art > 0] <- PZ$notxHAO$r(sum(sel & hiv > 0 & art > 0)) # o5,HIV+,ART+
  ## }

  sel <- acat == "[15,25)"
  if (any(sel)) {
    tmp[sel] <- DP$`lgtCFR_att0_15-24`$r(sum(sel)) # HIV-ve
    tmp[sel] <- ilogit(tmp[sel]) # reverse transform
  }
  sel <- acat == "[25,35)"
  if (any(sel)) {
    tmp[sel] <- DP$`lgtCFR_att0_25-34`$r(sum(sel)) # HIV-ve
    tmp[sel] <- ilogit(tmp[sel]) # reverse transform
  }
  sel <- acat == "[35,45)"
  if (any(sel)) {
    tmp[sel] <- DP$`lgtCFR_att0_35-44`$r(sum(sel)) # HIV-ve
    tmp[sel] <- ilogit(tmp[sel]) # reverse transform
  }
  sel <- acat == "[45,55)"
  if (any(sel)) {
    tmp[sel] <- DP$`lgtCFR_att0_45-54`$r(sum(sel)) # HIV-ve
    tmp[sel] <- ilogit(tmp[sel]) # reverse transform
  }
  sel <- acat == "[55,65)"
  if (any(sel)) {
    tmp[sel] <- DP$`lgtCFR_att0_55-64`$r(sum(sel)) # HIV-ve
    tmp[sel] <- ilogit(tmp[sel]) # reverse transform
  }
  sel <- acat == "[65,Inf)"
  if (any(sel)) {
    tmp[sel] <- DP$`lgtCFR_att0_65+`$r(sum(sel)) # HIV-ve
    tmp[sel] <- ilogit(tmp[sel]) # reverse transform
  }
  tmp
}


## TEST
CFRtxN(rep("[55,65)", 10)) # test
CFRtxN(c(
  "[0,5)",
  "[5,15)",
  "[15,25)",
  "[25,35)",
  "[35,45)",
  "[45,55)",
  "[55,65)",
  "[65,Inf)"
))

## == LTBI infection probability
## load LTBI data
load(here("data/LTBIbyage_country.Rdata"))

## create effective FOI by country
LTBIbyage_country[, amid := 2.5 + acat * 5]
FOI <- LTBIbyage_country[,
  .(
    foi = unlist(
      lapply(.SD, function(x) {
        -coef(lm(formula = log(1 - P) ~ 0 + amid))
      })
    )
  ),
  by = iso3
]


FOI <- unique(FOI)
setkey(FOI, iso3)

## recode & rekey
LTBIbyage_country[, ano := acat]
LTBIbyage_country[,
  acat := fcase(
    ano == 0       , "[0,5)"   ,
    ano %in% 1:2   , "[5,15)"  ,
    ano %in% 3:4   , "[15,25)" ,
    ano %in% 5:6   , "[25,35)" ,
    ano %in% 7:8   , "[35,45)" ,
    ano %in% 9:10  , "[45,55)" ,
    ano %in% 11:12 , "[55,65)" ,
    default = "[65,Inf)"
  )
]


LTBIbyage_country <- LTBIbyage_country[,
  .(P = mean(P), P.sd = ssum(P.sd)),
  by = .(iso3, acat)
]
setkey(LTBIbyage_country, acat, iso3)
LTBIbyage_country[list(rep("[5,15)", 3), rep("ZAF", 3))]

# setdiff(PSA[,unique(iso3)],LTBIbyage_country[,unique(iso3)]) #OK

## household infection probability p_H (u5 contact LTBI prevalence)
## drawn once per row and shared by ltbi.prev() and progprob()
draw.pH <- function(n, hinco = FALSE) {
  if (length(hinco) == 1) {
    hinco <- rep(hinco, n)
  }
  pH <- PZ$LTBI04$r(n) # LINC
  if (any(hinco)) {
    pH[hinco] <- PZ$LTBI04hi$r(sum(hinco))
  } # HINC
  pH
}

## NB this is LTBI given not active: it is taken to be max(0,LTBI-coprev)
## pH: household infection prob.; drawn here if not supplied
ltbi.prev <- function(acat, coprev, hinco = TRUE, iso = "ZAF", pH = NULL) {
  if (length(acat) > 1 & length(hinco) == 1) {
    hinco <- rep(hinco, length(acat))
  }
  if (length(acat) > 1 & length(iso) == 1) {
    iso <- rep(iso, length(acat))
  }
  tmp <- rep(0, length(acat)) # length of age determines length of output
  aa <- acat # can't be called same as key
  LTBI <- LTBIbyage_country[.(aa, iso)] # look up country base LTBI estimate
  if (is.null(pH)) {
    pH <- draw.pH(length(acat), hinco)
  }
  tmp0 <- pH
  ## children:
  ## 0-4
  sel <- acat == "[0,5)" # u5
  if (any(sel)) {
    tmp[sel] <- tmp0[sel]
  }
  ## 5-14
  sel <- (acat == "[5,15)" & !hinco) # 5-14 LINC
  if (any(sel)) {
    tmp[sel] <- PZ$LTBI514$r(sum(sel))
  }
  sel <- (acat == "[5,15)" & hinco) # 5-14 HINC
  if (any(sel)) {
    tmp[sel] <- PZ$LTBI514hi$r(sum(sel))
  }
  ## adults:
  sel <- !(acat %in% c("[0,5)", "[5,15)"))
  if (any(sel)) {
    ## baseline
    tmp[sel] <- rnorm(sum(sel), mean = LTBI$P[sel], sd = LTBI$P.sd[sel])
    tmp[sel] <- pmax(0, pmin(tmp[sel], 1)) # safety
    ## additional exposure in HH: B in appendix
    tmp[sel] <- tmp[sel] + (1 - tmp[sel]) * tmp0[sel]
  }
  tmp
}


## test
ltbi.prev(acat = rep("[0,5)", 10), 0.1, hinco = FALSE, iso = "AGO")
ltbi.prev(acat = rep("[55,65)", 10), 0.1, hinco = FALSE, iso = "ZAF")

## ----- LTBI interpretation ------
## the fraction of total LTBI that is recent due to community exposure
RoverT <- function(
  age, # age
  lambda, # FOI
  v = 0.2, # protection as HR
  r = 0.5 # 1/timescale for recent
) {
  rd <- r + v * lambda
  A <- (1 - exp(-rd * age)) / rd
  B <- (exp(-lambda * age) - exp(-rd * age)) / (rd - lambda)
  pp <- r * (A - B) / (1 - exp(-lambda * age))
  1 - pp
}


## proportion of LTBI in household that is "recent", including community exposure
PR2 <- function(
  age, # age
  lambda, # FOI
  pH, # probability of HH infection (w/o prior protection)
  v = 0.2, # protection as HR
  r = 0.5 # 1/timescale for recent
) {
  H <- -log(1 - pH)
  T <- 1 - exp(-lambda * age)
  ## avoided infection then HH + did not avoid infection then HH +
  ## did not avoid infection, no HH but recent
  ## NOTE middle term assumes reinfection while recent
  PR.num <- (1 - T) *
    (1 - exp(-H)) +
    T * (1 - exp(-v * H)) +
    T * exp(-v * H) * RoverT(age, lambda, v, r)
  ## avoided infection then HH + did not avoid infection
  PR.denom <- (1 - T) * (1 - exp(-H)) + T
  PR.num / PR.denom
}


acat2agemid <- function(acat) {
  fcase(
    acat == "[0,5)"    ,  2.5 ,
    acat == "[5,15)"   , 10.0 ,
    acat == "[15,25)"  , 20.0 ,
    acat == "[25,35)"  , 30.0 ,
    acat == "[35,45)"  , 40.0 ,
    acat == "[45,55)"  , 50.0 ,
    acat == "[55,65)"  , 60.0 ,
    acat == "[65,Inf)" , 70.0
  )
}


acat2agemid(rep("[0,5)", 10))

## progression probability
## pH: household infection prob.; drawn here if not supplied
progprob <- function(acat, iso, hiv = 0, art = 0, hinco = FALSE, pH = NULL) {
  if (length(acat) > 1 & length(hiv) == 1) {
    hiv <- rep(hiv, length(acat))
  }
  if (length(acat) > 1 & length(art) == 1) {
    art <- rep(art, length(acat))
  }
  if (length(acat) > 1 & length(iso) == 1) {
    iso <- rep(iso, length(acat))
  }
  ans <- rep(0, length(acat)) # length of age determines length of output
  ## baseline exposure
  if (is.null(pH)) {
    pH <- draw.pH(length(acat), hinco)
  }
  tmp0 <- pH
  ## 0-4
  sel <- acat == "[0,5)" # u5
  if (any(sel)) {
    ans[sel] <- PZ$prog04$r(sum(sel))
  }
  ## 5-14
  sel <- (acat == "[5,15)") # 5-14
  if (any(sel)) {
    ans[sel] <- PZ$prog514$r(sum(sel))
  }
  ## adults:
  sel <- !(acat %in% c("[0,5)", "[5,15)"))
  if (any(sel)) {
    foi <- FOI[iso[sel]]$foi # subset to match a & pH (was full length)
    a <- acat2agemid(acat[sel])
    prop.recent <- PR2(a, foi, tmp0[sel])
    prog15plus <- PZ$prog15plus$r(sum(sel))
    ans[sel] <- prog15plus * prop.recent
  }
  ## HIV influence: TODO may need adaptation for older ages
  if (any(hiv > 0)) {
    # treat as IRR for escape
    hr <- PZ$hivpi$r(sum(hiv > 0))
    ans[hiv > 0] <- 1 - (1 - ans[hiv > 0])^hr
  }
  if (any(art > 0)) {
    # treat as IRR for escape
    hr <- PZ$artp$r(sum(art > 0))
    ans[art > 0] <- 1 - (1 - ans[art > 0])^hr
  }
  ans
}


## test
progprob(acat = rep("[0,5)", 10), iso = "AGO")
progprob(acat = rep("[15,25)", 10), iso = "AGO")

## === PT efficacy
IPTrr <- function(
  a,
  hiv = 0,
  tst = "none" # a flag for: given to TST+ or not
) {
  if (length(a) > 1 & length(hiv) == 1) {
    hiv <- rep(hiv, length(a))
  }
  if (tst == "none") {
    ans <- PZ$iptRR$r(length(a))
    ans[hiv > 0] <- PZ$iptRRhivpos$r(sum(hiv > 0)) # HIV+
  } else {
    ans <- PZ$iptRRtstpos$r(length(a)) # NOTE only applied to HIV-ves
  }
  ans
}

IPTrr(1:10)
summary(IPTrr(runif(1e3), hiv = 0)) # 0.37
summary(IPTrr(runif(1e3), hiv = 1)) # 0.35
summary(IPTrr(runif(1e3), tst = "yes")) # 0.09

## make cost data
MakeCostData <- function(
  csts, # base data table of cost data
  nrep
) {
  if (nrow(csts[cost.sd > 0 & cost.m == 0]) > 0) {
    warning(
      paste0(
        "Some cost input variables have zero mean & SD>0. These will be treated as fixed variables:\n",
        paste0(csts[cost.sd > 0 & cost.m == 0, cost], collapse = "\n")
      )
    )
  }
  csts[cost.m > 0, gmsc := cost.sd^2 / cost.m]
  csts[!is.na(gmsc) & gmsc > 0, gmk := cost.m / gmsc]
  NR <- nrow(csts)
  csts <- csts[rep(1:NR, nrep)]
  csts[, repn := rep(1:nrep, each = NR)]
  csts[, rnd := !is.na(gmsc) & !is.na(gmk) & gmk > 0 & gmsc > 0]
  csts[rnd == TRUE, value := rgamma(sum(rnd), shape = gmk, scale = gmsc)] # random sample from gamma distribution
  csts[rnd != TRUE, value := cost.m] # fixed values
  csts[, c("gmk", "gmsc", "cost.m", "cost.sd", "rnd") := NULL]
  csts
}


## add variables
addVariables <- function(D) {
  ## CDR stuff
  D[, CDR := rbeta(nrow(D), cdr.a, cdr.b)] # coprev CDR
  D[, CDRi := rbeta(nrow(D), cdr.a, cdr.b)] # incidence CDR
  ## see Appendix: scaled up for incidence
  D[, CDR := pmin((1 + runif(nrow(D))) * CDR, 1)] # scaled mean
  D[, CDRi := pmin((1 + runif(nrow(D))) * CDRi, 1)] # scaled mean
  D[, rrCDR := rbeta(nrow(D), rrcdr.a, rrcdr.b)]
  D[, rrCDRi := rbeta(nrow(D), rrcdr.a, rrcdr.b)] #
  D[rrCDR > CDR, rrCDR := CDR]
  D[rrCDRi > CDRi, rrCDRi := CDRi] # safety
  ## prob. RS ATT if ATT, coprev/omc
  ## (1-p)CDR = RRCDR; p=1-RRCDR/CDR
  D[DST == "RS", pRSATT := 1.0]
  D[DST == "RS", pRSATTi := 1.0] # no FP
  ## guard CDR = 0 (then rrCDR = 0 too, 0/0); value irrelevant as tree uses CDR*pRSATT
  D[DST != "RS", pRSATT := fifelse(CDR > 0, 1 - rrCDR / CDR, 0)]
  D[DST != "RS", pRSATTi := fifelse(CDRi > 0, 1 - rrCDRi / CDRi, 0)]
  print("CDRs added!")
  ## CFR on RS-ATT
  D[, CFRnotx := CFRtxN(acat, hiv, art)] # CFR not on ATT NOTE HIV
  D[DST == "RS", CFRstx := CFRtxY(acat, hiv, art)]
  D[DST != "RS", CFRstx := CFRnotx] # assume like no tx
  ## CFR on RR-ATT
  D[DST == "RS", CFRrtx := CFRstx] # same as RS if actually RS
  D[DST != "RS", CFRrtx := PZ$CFRrtx.RR$r(sum(DST != "RS"))] # Harausz NOTE TODO no age dep
  print("CFRs added!")
  ## RR of incident TB under PT
  D[, RR0 := IPTrr(age, hiv)] # base efficacy of IPT
  D[, RR1 := IPTrr(age, tst = "+ve")] # base efficacy of PT: TST+ve
  D[, RR := RR0] # default
  print("PT variables added!")
  D[, coprev := coprev(age)] # coprevalent TB
  D[, pH := draw.pH(.N, hinc)] # household infection prob., shared below
  D[, ltbi.prev := ltbi.prev(acat, coprev, hinc, iso3, pH = pH)] # LTBI prevalence
  ## HIV
  print("Prevalences added!")
  D[, pprogn := progprob(acat, iso3, hiv, art, hinc, pH = pH)] # prgn in LTBI+
  D[, progn := ltbi.prev * pprogn] # TB incidence, total
  ## inc = progn * RR: only TBI+ folk generate incidence
  print("Progression added!")
  ## PT coverage
  D[, PTcov := 0]
  ## for costing: AEs & symptoms
  D[, fracSymptomatic := PZ$fracSymptomatic$r(nrow(D))]
  ## NOTE these are base rates x age dependent RR
  D[,
    fracAE := PZ$fracAE$r(nrow(D)) * exp(-0.74794 + 0.02704 * acat2agemid(acat))
  ]
  D[,
    fracSAE := PZ$fracSAE$r(nrow(D)) *
      exp(-0.74794 + 0.02704 * acat2agemid(acat))
  ]
  ## D[,fracAE:=0]
  ## D[,fracSAE:=0]
}


## function to enlarge template PSA to include the DR types using concordance
splitbyDRtypes <- function(D) {
  ## split out rows by DST
  value0 <- D$value # baseline value
  D <- D[rep(1:nrow(D), each = 3)] # triplicate
  D[, DST := rep(c("RS", "FS", "FR"), nrow(D) / 3)]
  ## hhc = (notes fraction: age, sex) x (HHC | age,sex)
  ## rr-hhc = (RR index cases) x hhc
  D[, value := rrmdr_15plus_tx * hhc]
  ## prob 'concordance' match source; rest RS
  D[DST == "RS", value := value0 * (1 - concord)]
  D[DST == "FS", value := value0 * concord * (1 - FQR)]
  D[DST == "FR", value := value0 * concord * FQR]
  return(D)
}

## function to enlarge the PSA template to additionally (and independently) include HIV/ART status
splitbyHIV <- function(D) {
  ## split out rows by DST
  D <- D[rep(1:nrow(D), each = 3)] # triplicate
  D[, hiv := rep(c(0, 1, 1), nrow(D) / 3)]
  D[, art := rep(c(0, 0, 1), nrow(D) / 3)]
  ## prob using props
  valuehn <- D[hiv == 0 & art == 0, value]
  valuehp <- D[hiv == 1 & art == 0, value]
  valueha <- D[hiv == 1 & art == 1, value] # cautiously align baseline values
  D[hiv == 0, value := valuehn * (1 - hivprop)]
  D[hiv == 1 & art == 0, value := valuehp * hivprop * (1 - artprop)]
  D[hiv == 1 & art == 1, value := valueha * hivprop * artprop]
  return(D)
}


## function for setting PT efficacies wrt intervention
## also includes settings costs, which depend on:
## strategy x regimen
setPTeff <- function(
  D, # data
  regimen = c("INH", "FQ"), # representative regimen for PT eff
  tst = "all" # TST strategy
) {
  ## TODO check works for none
  ## --- efficacies
  ## RR1 is the sampled efficacy in TST+, RR0 in all TST
  D[, RR := 1.0] # null effect
  D[DST == "RS", RR := RR0] # base PT efficacy, no efficacy for in RR-Mtb NOTE lumping HR and in here
  if (regimen != "INH") {
    D[DST == "FS", RR := RR0]
  } # efficacy
  if (tst != "all") {
    # switching to efficacy in TST+ve
    ## NOTE set coverage to equal LTBI prevalence in intervention defn below
    D[DST == "RS" & hiv == 0 & acat == "[5,15)", RR := RR1]
    if (regimen != "INH") {
      D[DST == "FS" & hiv == 0 & acat == "[5,15)", RR := RR1]
    }
  }
}


setCosts <- function(
  D, # data
  intervention = c(
    "No HHCM",
    "HHCM, no PT",
    "TPT for eligible" #CHECK use
  ),
  regimen = c("INH", "FQ"), # efficacy only
  rgc = "LVX",
  tbitest = FALSE
) {
  PTuse <- "TPT for eligible" # shorthand

  ## cost of TB screen - per HH contact (both CXR + GXP)
  D[,
    c_tbscreen := c_hh_visit *
      (acat == "[0,5)") +
      ## NOTE only include the HH visit cost once^^
      fracSymptomatic * (c_cxr_exam + c_opd_visit) +
      fracSymptomatic *
        ifelse(acat == "[0,5)", c_xpert_test.04, c_xpert_test.514) # applies to all O5
  ]

  if (intervention == "No HHCM") {
    D[, c_tbscreen := 0.0]
  } # no screening here

  if (intervention == PTuse) {
    ## costs of treatment of prevalent TB: note OPD visit not included
    D[,
      c_rsatt := ifelse(
        acat %in% c("[0,5)", "[5,15)"),
        c_hiv_test + c_dstb_tx014,
        c_hiv_test + c_dstb_txO15 #adult TB tx costs
      )
    ] # HIV test + ATT, not age dept

    D[,
      c_rratt := c_hiv_test +
        ifelse(
          acat == "[0,5)",
          c_mdrtb_tx1.04 * FQR + c_mdrtb_tx2.04 * (1 - FQR),
          ifelse(
            acat == "[5,15)",
            c_mdrtb_tx1.514 * FQR + c_mdrtb_tx2.514 * (1 - FQR),
            c_mdrtb_tx1O15 * FQR + c_mdrtb_tx2O15 * (1 - FQR)
          ) # adult costs currently not FQR dependent
        )
    ]

    ## HIV test + MDR ATT
    ## costs of treatment for incident TB (+/- PT): treatment, but also dx
    ## assumes future presumptive TB proportional to how much TB there is
    ## NOTE: incremental vs total costs & careful reporting
    D[,
      c_dxrsatt := c_rsatt +
        (c_cxr_exam + c_opd_visit) +
        ifelse(acat == "[0,5)", c_xpert_test.04, c_xpert_test.514)
    ]

    D[,
      c_dxrratt := ifelse(
        acat == "[0,5)",
        c_mdrtb_tx1.04 * FQR + c_mdrtb_tx2.04 * (1 - FQR),
        ifelse(
          acat == "[5,15)",
          c_mdrtb_tx1.514 * FQR + c_mdrtb_tx2.514 * (1 - FQR),
          c_mdrtb_tx1O15 * FQR + c_mdrtb_tx2O15 * (1 - FQR)
        )
      ) +
        (c_cxr_exam + c_opd_visit) +
        ifelse(acat == "[0,5)", c_xpert_test.04, c_xpert_test.514)
    ]

    ## PT screen costs: TST cost only if using
    D[, c_ptscreen := 0] # applies to <5 years only
    D[
      acat != "[0,5)",
      c_ptscreen := (c_hiv_test + c_tst_test * tbitest)
    ] # > 5 years only
    ## PT costs: NB PTcov is applied by onward computation
    D[, c_pt := 0.0] # for safety & no PT
    if (regimen == "INH") {
      # children 0-15 years
      D[
        acat %in% c("[0,5)", "[5,15)"),
        c_pt := c_tpt_fu +
          c_monit_INH +
          c_aes_INH * fracAE +
          c_saes_INH * fracSAE +
          ifelse(acat == "[0,5)", c_tpt_INH.04, c_tpt_INH.514)
      ]
      # adults > 15 years: splitting this in case fracAE & fracSAE differ. Same for now
      D[
        !acat %in% c("[0,5)", "[5,15)"),
        c_pt := c_tpt_fu +
          c_monit_INH +
          c_aes_INH * fracAE +
          c_saes_INH * fracSAE +
          c_tpt_O15 # placeholder for now - same with FQ
      ]
    }

    if (regimen == "FQ" & rgc == "LVX") {
      # children 0-15 years
      D[
        acat %in% c("[0,5)", "[5,15)"),
        c_pt := c_tpt_fu +
          c_monit_FQ +
          c_aes_FQ * fracAE +
          c_saes_FQ * fracSAE +
          ifelse(acat == "[0,5)", c_tpt_LVX.04, c_tpt_LVX.514)
      ]
      # adults > 15 years: splitting this in case fracAE & fracSAE differ. Same for now
      D[
        !acat %in% c("[0,5)", "[5,15)"),
        c_pt := c_tpt_fu +
          c_monit_FQ +
          c_aes_FQ * fracAE +
          c_saes_FQ * fracSAE +
          c_tpt_O15 # placeholder for now - same with INH
      ]
    }
  } else {
    D[,
      c_rsatt := ifelse(
        acat %in% c("[0,5)", "[5,15)"),
        c_hiv_test + c_dstb_tx014,
        c_hiv_test + c_dstb_txO15
      )
    ] # HIV test + ATT
    D[,
      c_rratt := c_hiv_test +
        ifelse(
          acat == "[0,5)",
          c_mdrtb_tx1.04 * FQR + c_mdrtb_tx2.04 * (1 - FQR),
          ifelse(
            acat == "[5,15)",
            c_mdrtb_tx1.514 * FQR + c_mdrtb_tx2.514 * (1 - FQR),
            c_mdrtb_tx1O15 * FQR + c_mdrtb_tx2O15 * (1 - FQR)
          ) # adult costs currently not FQR dependent
        )
    ]

    ## HIV test + MDR ATT

    ## costs of treatment for incident TB (+/- PT): treatment, but also dx
    ## assumes future presumptive TB proportional to how much TB there is
    ## NOTE: incremental vs total costs & careful reporting
    D[,
      c_dxrsatt := c_rsatt +
        (c_cxr_exam + c_opd_visit) +
        ifelse(acat == "[0,5)", c_xpert_test.04, c_xpert_test.514)
    ]

    D[,
      c_dxrratt := ifelse(
        acat == "[0,5)",
        c_mdrtb_tx1.04 * FQR + c_mdrtb_tx2.04 * (1 - FQR),
        ifelse(
          acat == "[5,15)",
          c_mdrtb_tx1.514 * FQR + c_mdrtb_tx2.514 * (1 - FQR),
          c_mdrtb_tx1O15 * FQR + c_mdrtb_tx2O15 * (1 - FQR)
        )
      ) +
        (c_cxr_exam + c_opd_visit) +
        ifelse(acat == "[0,5)", c_xpert_test.04, c_xpert_test.514)
    ]

    ## PT screen costs
    D[, c_ptscreen := 0]

    ## PT costs
    D[, c_pt := 0.0]
  }
}


## function to get results & sum over HIV strata
resultnoHIV <- function(D) {
  IT <- copy(D[, ..tosaveh]) # save answer
  IT[, hhc := 1.0] # gets multiplied by value=hhc
  IT <- IT[,
    lapply(.SD, function(x) sumxy(x, value)),
    by = .(iso3, repn, acat, DST),
    .SDcols = tosavev2
  ] # collapse over HIV
  IT[, value := NULL]
  return(IT)
}
