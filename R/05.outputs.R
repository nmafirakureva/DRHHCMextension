## calculations from outdatas
rm(list = ls())

## flags for sensitivity analyses
shell <- TRUE # whether running from shell script or not NOTE needs changing before using shell script!
if (shell) {
  ## running from shell:
  ## R --slave --vanilla --args < 04.calculations.R "[0,5)"
  args <- commandArgs(trailingOnly = TRUE) #get argsm
  print(args)
  ACAT <- args[1] #which acat are we using?
} else { # set by hand
  ACAT <- "[15,25)"
}
cat("*** (using acat =", ACAT, ") ***\n")

## plotting flag
plt <- TRUE
cat("*** (plot flag set to =", plt, "!) ***\n")

## post-TB flag
posttb <- TRUE
cat("*** (posttb flag set to =", posttb, "!) ***\n")
## TODO take as argument and save output separately

## =================================
## PACKAGES
## =================================

library(here)
library(data.table)
library(ggplot2)
library(scales)
library(ggthemes)
library(ggpubr)
library(ggrepel)
library(glue)
library(stringr)

## =================================
## UTILITY FUNCTIONS
## =================================


## data utilities
see <- function(x, ns = 3) {
  formatC(signif(x, ns),
    big.mark = ",",
    format = "fg"
  )
} # for reading big numbers
lo <- function(x) quantile(x, .025)
hi <- function(x) quantile(x, .975)
tv <- function(x) tableHTML::tableHTML(x) # looking at tables
fmean <- function(x) mean(x[is.finite(x)]) # a mean for finite (no NA or Inf)
gh <- function(x) glue(here(x))
seehere <- function(x) {
  paste0(
    see(mean(x)),
    " (", see(lo(x)), " - ",
    see(hi(x)), ")"
  )
}



## NOTE costs: LVX < MXF; DLM < BDQ
## function for doing by regimen and intervention
makehilo <- function(X, cls) {
  Xm <- X[, lapply(.SD, mean),
    by = .(`PT regimen`, intervention),
    .SDcols = cls
  ]
  Xh <- X[, lapply(.SD, hi),
    by = .(`PT regimen`, intervention),
    .SDcols = cls
  ]
  Xl <- X[, lapply(.SD, lo),
    by = .(`PT regimen`, intervention),
    .SDcols = cls
  ]
  clslo <- paste0(cls, ".lo")
  clshi <- paste0(cls, ".hi")
  names(Xl)[names(Xl) %in% cls] <- clslo
  names(Xh)[names(Xh) %in% cls] <- clshi
  Xlmh <- merge(Xm, Xl, by = c("PT regimen", "intervention"))
  Xlmh <- merge(Xlmh, Xh, by = c("PT regimen", "intervention"))
  acls <- c(cls, clslo, clshi)
  Xlmh[, (acls) := lapply(.SD, see), .SDcols = acls]
  for (nm in cls) {
    nnm <- paste0(nm, ".all")
    Xlmh[, (nm) := paste0(
      Xlmh[[nm]],
      " (",
      Xlmh[[paste0(nm, ".lo")]],
      " - ",
      Xlmh[[paste0(nm, ".hi")]],
      ")"
    )]
  }
  Xlmh
}



## graph utilities
absspace <- function(x, ...) {
  format(abs(x), ..., big.mark = " ", scientific = FALSE, trim = TRUE)
}
rot45 <- theme(axis.text.x = element_text(angle = 45, hjust = 1))
pnlth <- theme(
  axis.text.x = element_text(angle = 45, hjust = 1),
  panel.grid.major = element_line(colour = "grey"),
  panel.grid.minor = element_line(colour = "grey"),
  strip.background = element_blank(),
  legend.position = "top",
  panel.border = element_rect(colour = "black", fill = NA)
)



## =================================
## DATA
## =================================

cat("==== DATA preparation =======\n")


## load or create LYs
source(here("R/utils/makeLYs.R"))

## NOTE discount rate sensitivity analses set here!
drv <- 3
drx <- ifelse(drv == 1, "1", ifelse(drv == 5, "5", ""))
cat("....(discount =", drv, "!) \n")
cat("....(drx =", drx, "!) \n")
cat("....(posttb =", posttb, "!) \n")

LY <- LYD[dr == 0] # using 0 and explicitly handing discounting
LY <- melt(LY[, .(iso3,
  `[0,5)` = u5, `[5,15)` = o5, `[15,25)` = o1524,
  `[25,35)` = o2534, `[35,45)` = o3544, `[45,55)` = o4554,
  `[55,65)` = o5564, `[65,Inf)` = o65
)], id = "iso3")

## explicitly discounting
LY[, discounted_le := (1 - exp(-drv * value / 100)) / (drv / 100)]
median_dw_menzies <- 0.036
posttb_mhr_menzies <- 1.78
LY[
  , discounted_ptb :=
    (1 - median_dw_menzies) * # HRQoL decrement
      (1 - exp(-drv * value / (100 * posttb_mhr_menzies))) /
      (drv / 100) # shorter LE (discounted also)
]
LY <- LY[, .(iso3,
  acat = variable,
  lys = discounted_le, #LY saved by averting death
  qlg = discounted_le - discounted_ptb #QoL gain for non-death
)] # rename




## load all results
# load(here('data/IV.Rdata'))
load(here("data/FRF.Rdata"))
## load(here('data/GDP.Rdata'))
load(here("data/gdp.Rdata"))
WK <- fread(here("data/TB_notifications_2020-10-15.csv"))
WK <- unique(WK[, .(iso3, g_whoregion, country)]) # key!
setkey(WK, iso3)
load(here("data/HBC.Rdata")) # HBC lists NOTE copied in
WB <- fread(here("data/WBIL.csv")) # income

## NOTE creating from object in GDP.Rdata
GDP <- gdp[, .(iso3 = `Country Code`, gdp = `2023`)]

## ## parameters for AE outdata only
## PZ <- HEdtree::parse.parmtable(data = read.csv(here('data/DRHHCMparms.csv'))) #build parameter object no test

load(gh("tmpdata/IV_{ACAT}.Rdata"))
# IV <- IV

## safety
(bad <- IV[!is.finite(cost), unique(iso3)])
IV <- IV[!iso3 %in% bad]

if (drx == "") {
  cat(IV[, length(unique(iso3))], file = here("outdata/isolistN.txt"))
  cat(IV[, unique(iso3)], file = here("outdata/isolist.txt"), sep = ", ")
}


## =================================
## DATA WORK
## =================================

## === AE outdata
AE <- IV[
  `PT regimen` == "FQ",
  .(iso3, repn, acat, ptc, fracAE0, fracSAE0, intervention)
]
AE <- merge(AE,
  WK[, .(iso3, g_whoregion)],
  by = "iso3"
)
AE <- AE[, .(ae = sum(fracAE0), sae = sum(fracSAE0)),
  by = .(acat, g_whoregion, repn)
]
AE <- AE[,
  .(`Adverse Events` = seehere(ae), `Serious Adverse Events` = seehere(sae)),
  by = .(`WHO region` = g_whoregion, `Age cateogory (years)` = acat)
]

if (drx == "") {
  fwrite(AE, file = gh("outdata/AEests_{ACAT}.csv"))
}


## === cost x country data for appendix
KK <- IV[, .(
  cost = sum(cost), costacf = sum(costacf),
  costtpt = sum(costtpt), costatt = sum(costatt)
),
by = .(repn, iso3, acat, intervention, `PT regimen`)
]

KK <- KK[, .(
  cost = mean(cost), costacf = mean(costacf),
  costtpt = mean(costtpt), costatt = mean(costatt)
),
by = .(iso3, acat, intervention, `PT regimen`)
]
KK[`PT regimen` == "FQ", `PT regimen` := "Lfx"]
KK[, `PT regimen` := str_to_title(`PT regimen`)]
KK[`PT regimen` == "None", `PT regimen` := "none"]
KK[iso3 == "ZWE"]

setnames(KK,
  old = c("cost", "costacf", "costtpt", "costatt"),
  new = c("total", "case-finding", "TPT-related", "ATT-related")
)

KKR <- KK[iso3 %in% HBC[g.hbmdr == 1, iso3]]
KKR[, total := NULL]

KKR <- melt(KKR, id = c("iso3", "acat", "intervention", "PT regimen"))

unique(KKR$intervention)
# [1] "HHCM, no PT"      "TPT for eligible"
KKR$intervention <- factor(KKR$intervention,
  levels = c(
    "HHCM, no PT",
    "TPT for eligible (w/ test)",
    "TPT for eligible (w/o test)"
  ),
  ordered = TRUE
)
KKR[iso3 == "ZWE"]

## BUG TODO: should have different levels of coverage?

## === rename FQR
DX <- FRF[, .(prop = mean(fqr)), by = iso3]

## === data for NNS plot (with safety for FSM)

unique(IV$acat)
# IV[,acat:= factor(acat,
#                   levels = c("[0,5)", "[5,15)", "[15,25)", "[25,35)",
#                              "[35,45)", "[45,55)", "[55,65)", "[65,Inf)"),
#                   ordered = TRUE)]

IVD <- IV[, .(
  deaths = sum((deaths - deaths0)),
  incdeaths = sum((incdeaths - incdeaths0)),
  inctb = sum((inctb - inctb0)),
  rsatt = sum((rsatt - rsatt0)),
  rratt = sum((rratt - rratt0)),
  ptc = sum((ptc - ptc0)), hhc = sum(hhc)
),
by = .(repn, acat, intervention, `PT regimen`)
]


midi <- IVD[, .(
  rsatt = mean(rsatt / abs(inctb)),
  rratt = mean(rratt / abs(inctb)),
  ptc = mean(ptc / abs(inctb)),
  hhc = mean(hhc / abs(inctb))
),
by = .(acat, intervention, `PT regimen`)
]

midd <- IVD[, .(
  rsatt = mean(rsatt / abs(deaths)),
  rratt = mean(rratt / abs(deaths)),
  ptc = mean(ptc / abs(deaths)),
  hhc = mean(hhc / abs(deaths))
),
by = .(acat, intervention, `PT regimen`)
]
midi[, quantity := "per TB case averted"]
midd[, quantity := "per TB death averted"]

B <- rbind(midi, midd)
BM <- melt(B, id = c("acat", "intervention", "PT regimen", "quantity"))
## BM
## BM[variable=='ptc' & `PT regimen`=='FQ'] #right pattern


BMR <- BM[variable %in% c("ptc", "hhc") &
  quantity %in% c("per TB case averted", "per TB death averted")]


# BMR[grep('BDQ',`PT regimen`),`PT regimen`:='Bdq/Dlm']
BMR[grep("FQ", `PT regimen`), `PT regimen` := "Fq"]
BMR[grepl("death", quantity), quantity := "Death"]
BMR[grepl("case", quantity), quantity := "Incident TB"]
BMR[grepl("ptc", variable), variable := "Preventive therapy courses"]
BMR[grepl("hhc", variable), variable := "Household contacts screened"]
unique(BMR$intervention)
BMR$intervention <- factor(BMR$intervention,
  levels = c(
    "HHCM, no PT",
    "TPT for eligible (w/ test)",
    "TPT for eligible (w/o test)"
  ),
  ordered = TRUE
)

# BMR <- BMR[!is.na(intervention)]    #NOTE this is to drop the no PT
BMR <- BMR[!grepl("HHCM", intervention)] # NOTE this is to drop the no PT
# BMR[,intervention2:=gsub('PT','TPT',intervention)]
BMR[, intervention2 := intervention]
BMR[quantity == "Incident TB", quantity := "Incident tuberculosis"]
BMR$intervention2 <- factor(BMR$intervention2,
  levels = c(
    "TPT for eligible (w/ test)",
    "TPT for eligible (w/o test)"
  ),
  ordered = TRUE
)


BMR$`PT regimen` <- factor(BMR$`PT regimen`, levels = c("Fq"), ordered = TRUE)

## === data for FQR figures
## NNT vs prop RR that are FQR (by country)
IVC <- IV[, .(
  deaths = sum((deaths - deaths0)), inctb = sum((inctb - inctb0)),
  rsatt = sum((rsatt - rsatt0)), rratt = sum((rratt - rratt0)),
  ptc = sum((ptc - ptc0))
),
by = .(repn, iso3, acat, intervention, `PT regimen`)
]

## per qty with safety for 0
ICM1 <- IVC[, .(ptc = mean(ptc / (abs(inctb) + 1e-10))),
  by = .(iso3, acat, intervention, `PT regimen`)
]

ICM2 <- IVC[, .(ptc = mean(ptc / (abs(deaths) + 1e-10))),
  by = .(iso3, acat, intervention, `PT regimen`)
]


## FQR data
ICM1 <- merge(ICM1, DX, by = "iso3", all.x = TRUE)
ICM2 <- merge(ICM2, DX, by = "iso3", all.x = TRUE)
## whoregion
ICM1 <- merge(ICM1, WK, by = "iso3", all.x = TRUE)
ICM2 <- merge(ICM2, WK, by = "iso3", all.x = TRUE)

## === compile CE results (needed for CE plot and tables)
## NOTE check
IV[, table(`PT regimen`, intervention)]

## adding coprevalence deaths
IV[, prevdeaths := deaths - incdeaths]
IV[, prevdeaths0 := deaths0 - incdeaths0]

## add in DALYS
IV <- merge(IV, LY, by = c("iso3", "acat"))
IV[, c("lys0", "lys1") := .(lys * deaths0, lys * deaths)] #dLY lost by deaths

## post-TB extras:
## add on dQoL lost in survivors
## NOTE not worrying about post-TB in prevalent TB (cancels)
## TODO check consistent with other reporting
if (posttb) {
  IV[
    ,
    c("lys0", "lys1") := .(
      lys0 + (inctb0 - incdeaths0) * qlg,
      lys1 + (inctb - incdeaths) * qlg
    )
  ]
}


## regional global numbers
IV <- merge(IV, WK, by = "iso3", all.x = TRUE)


## restrict to LVX for CEACs
unique(IV$`PT regimen`)
IVE <- IV[!`PT regimen` %in% c("MXF", "BDQ")]
IVE[`PT regimen` == "FQ", `PT regimen` := "Lfx"]

## data for CEACs
EAC <- IVE[iso3 %in% HBC[g.hbmdr == 1, iso3]]
EAC <- EAC[, .(dDALYs = sum(lys - lys0), dcost = sum(cost - cost0)),
  by = .(iso3, acat, `PT regimen`, intervention, repn)
]

threshold <- seq(from = 0, to = 5e3, by = 100)
CEAC <- list()
for (th in threshold) {
  tmp <- EAC[, .(prob = mean(-th * dDALYs - dcost > 0)),
    by = .(iso3, acat, `PT regimen`, intervention)
  ]
  tmp[, threshold := th]
  CEAC[[paste0(th)]] <- tmp
}
CEAC <- rbindlist(CEAC)


## --- data for CE plot

## by country
IVc <- IVE[, .(deaths = sum(deaths), cost = sum(cost), lys = sum(lys1)),
  by = .(repn, acat, iso3, intervention, `PT regimen`)
]
IVc <- IVc[, .(deaths = mean(deaths), cost = mean(cost), lys = mean(lys)),
  by = .(iso3, acat, intervention, `PT regimen`)
]
IVc0 <- IVE[, .(deaths = sum(deaths0), cost = sum(cost0), lys = sum(lys0)),
  by = .(repn, acat, iso3, intervention, `PT regimen`)
]
IVc0 <- IVc0[, .(deaths0 = mean(deaths), cost0 = mean(cost), lys0 = mean(lys)),
  by = .(iso3, acat, intervention, `PT regimen`)
]


CEC <- merge(IVc, IVc0)
# CEC |> filter(if_any(everything(), is.na))
CEC <- merge(CEC, GDP, by = "iso3", all.x = TRUE, all.y = FALSE)
CEC[, cpda := (cost - cost0) / (lys0 - lys + 1e-6)]

tmp <- unique(CEC[!is.na(gdp), .(gdp, iso3)])
lvls <- tmp[order(gdp), iso3]
tmp[, c("intervention", "PT regimen") := NA]

setdiff(unique(CEC$iso3), lvls)
setdiff(lvls, unique(CEC$iso3))
CEC[iso3 %in% setdiff(unique(CEC$iso3), lvls)]

CEC <- CEC[!is.na(gdp)] # temporary fix for NAs
CEC$iso3 <- factor(CEC$iso3, levels = lvls, ordered = TRUE)
tmp$iso3 <- factor(tmp$iso3, levels = lvls, ordered = TRUE)



## =================================
## FIGURES
## =================================
cat("==== doing FIGURES =======\n")


colz1 <- c('Fq'="#000000")

if (drx == "") { # begin SA exclusion

  ## also save data
  fwrite(BMR[, .(intervention, `PT regimen`, quantity, variable, value)],
    file = gh("outdata/etable_NN_{ACAT}.csv")
  )

  ## === figure_NN
  GP <- ggplot(BMR, aes(intervention2, value, fill = `PT regimen`)) +
    geom_bar(stat = "identity", position = "dodge") +
    facet_grid(variable ~ quantity, scales = "free") +
    scale_fill_manual(values = colz1, name = "TPT regimen") +
    xlab("Intervention") +
    ylab("Additional resource (row) per quantity averted (column)") +
    pnlth
  ## GP
  if (plt) {
    ggsave(GP, file = here("outdata/figure_NN.eps"), w = 6, h = 7)
    ggsave(GP, file = here("outdata/figure_NN.png"), w = 6, h = 7)
  }

  ## === figure_FQR
  ## checking countries etc
  unique(ICM1$intervention)
  unique(ICM1$`PT regimen`)
  tmp <- ICM1[`PT regimen` != "INH" & intervention == "TPT for eligible"]
  tmp[, lbl := as.character(iso3)]
  tmp[`PT regimen` != "FQ", lbl := NA]
  tmp[, region := g_whoregion]
  tmp <- merge(tmp, WB[, .(iso3, hic = (income == "High income"))], by = "iso3")
  tmp <- tmp[hic != TRUE] # strip out high income countries
  tmp <- tmp[ptc > 0] # the zeros are pacific islands with 0 across the board
  tmp[`PT regimen` != "FQ", `PT regimen` := "Bdq/Dlm"]

  ## face validity checks
  GPd <- ggplot(
    tmp,
    aes(prop, ptc, col = region, shape = `PT regimen`)
  ) +
    geom_point() +
    facet_wrap(~acat, scales = "free") +
    scale_x_continuous(label = percent) +
    guides(shape = "none") +
    scale_color_colorblind(position = "top") +
    xlab("Proportion of RR/MDR in children that is FQR") +
    ylab("PT courses to prevent a TB case") +
    expand_limits(y = 0) +
    geom_text_repel(aes(label = lbl)) +
    theme_classic() +
    ggpubr::grids() +
    theme(legend.position = c(0.82, 0.1)) +
    guides(colour = guide_legend(nrow = 1))
  ## GPd
  if (plt) {
    ggsave(GPd, file = here("outdata/figure.labelled.FQRscatter.pdf"),
           w = 18, h = 15)
  }


  ## -- panel a
  ## plot
  GPa <- ggplot(
    tmp,
    aes(prop, ptc, col = `PT regimen`, shape = intervention)
  ) +
    geom_point() +
    scale_x_continuous(label = percent) +
    guides(shape = "none") +
    facet_wrap(~acat, scales = "free") +
    scale_color_manual(values = colz1, name = "TPT regimen") +
    xlab("Proportion of RR/MDR-TB that is fluoroquinolone-resistant") +
    ylab("TPT courses to prevent one occurrence of tuberculosis") +
    geom_smooth(method = "lm") +
    expand_limits(y = 0) +
    ggpubr::stat_cor(show.legend = FALSE) +
    theme_classic() +
    ggpubr::grids()
  ## GPa

  if (plt) {
    ggsave(GPa, file = here("outdata/figure_FQR.eps"), w = 6, h = 5)
    ggsave(GPa, file = here("outdata/figure_FQR.png"), w = 6, h = 5)
  }
} # end SA exclusion
## === figure_CE
## restrict to hbmdr
CECR <- CEC[cpda > 0 & iso3 %in% unique(tmp$iso3)]
CECR <- CECR[iso3 %in% HBC[g.hbmdr == 1, iso3]]
CECR$iso3 <- factor(CECR$iso3)

tmp <- unique(CEC[!is.na(gdp), .(gdp, iso3)])
tmp <- tmp[iso3 %in% HBC[g.hbmdr == 1, iso3]]
lvls <- as.character(tmp[order(gdp), iso3])

# setdiff(unique(CECR$iso3),lvls)
# setdiff(lvls,unique(CECR$iso3))
# CECR[iso3 %in% setdiff(unique(CECR$iso3),lvls)]
tmp[, c("intervention", "PT regimen") := NA]
CECR$iso3 <- factor(CECR$iso3, levels = lvls, ordered = TRUE)
tmp$iso3 <- factor(tmp$iso3, levels = lvls, ordered = TRUE)
unique(CECR$`PT regimen`)
CECR$`PT regimen` <- factor(CECR$`PT regimen`,
  levels = c("None", "Lfx")
)

unique(CECR$intervention)
unique(tmp$intervention)

CECR[, intervention2 := gsub("no PT", "no TPT", intervention)]
tmp[, intervention2 := gsub("no PT", "no TPT", intervention)]


unique(CECR$intervention2)
unique(tmp$intervention2)

colz <- c("None" = "#56B4E9", "Lfx" = "#000000")
shpz <- c("HHCM, no TPT" = 1, "TPT for eligible" = 2)
shps <- c("HHCM, no TPT" = 1, "TPT for eligible" = 2)


xlb <- "Incremental cost-effectiveness ratio\n(USD per 3%-discounted DALY averted)"
if (drx != "") {
  xlb <- glue("Incremental cost-effectiveness ratio\n(USD per {drx}%-discounted DALY averted)")
}
CECR$intervention2 <- as.factor(CECR$intervention2)
## make plot
tp <- 5e3
GP <- ggplot(
  CECR,
  aes(iso3, cpda,
    shape = intervention2,
    group = iso3,
    col = `PT regimen`
  )
) +
  geom_line(
    data = tmp,
    aes(x = iso3, y = gdp / 1, group = 1),
    col = "darkgrey"
  ) +
  geom_line(
    data = tmp,
    aes(x = iso3, y = gdp / 2, group = 1), lty = 2,
    col = "darkgrey"
  ) +
  geom_point(size = 3) +
  scale_shape_manual(values = shpz, name = "Intervention") +
  scale_color_manual(values = colz, name = "TPT regimen") +
  annotate(geom = "text", y = tp * 0.8, x = 19, label = "1.0xGDP") +
  annotate(geom = "text", y = tp * 0.8, x = 25, label = "0.5xGDP") +
  coord_flip() +
  scale_y_continuous(label = absspace, limits = c(0, tp)) +
  xlab("Country ISO3 code") +
  ylab(xlb) +
  theme_classic() +
  ggpubr::grids() +
  theme(legend.position = c(0.8, 0.2))
GP

## NOTE seems to want to be run interactively?
## ggsave(GP,file=gh('outdata/figure_iCE{drx}.eps'),w=10,h=10)
if (plt) {
  ggsave(GP, file = gh("outdata/figure_iCE_{ACAT}{drx}.jpg"), w = 10, h = 10)
}




## new version under review
inmz <- c(
  "Household contact management, no tuberculosis preventive therapy",
  "Tuberculosis preventive therapy for eligible contacts"
)
unique(CECR$intervention2)
CECR[intervention2 == "HHCM, no TPT", intervention3 := inmz[1]]
CECR[intervention2 == "TPT for eligible", intervention3 := inmz[2]]
CECR[, ptreg := "None"]
CECR[`PT regimen` == "Lfx", ptreg := "Levofloxacin"]
tmp[, c("intervention3", "ptreg") := NA]
colz2 <- c("None" = "#56B4E9", "Levofloxacin" = "#000000")
shpz2 <- shpz
names(shpz2) <- inmz
clbz <- WK[lvls, country] # full country names
## make plot
GP <- ggplot(
  CECR,
  aes(iso3, cpda,
    shape = intervention3,
    group = iso3,
    col = ptreg
  )
) +
  geom_line(data = tmp, aes(x = iso3, y = gdp / 1, group = 1), col = "darkgrey") +
  geom_line(data = tmp, aes(x = iso3, y = gdp / 2, group = 1), lty = 2, col = "darkgrey") +
  geom_point(size = 3) +
  scale_x_discrete(labels = clbz) +
  scale_shape_manual(values = shpz2, name = "Intervention") +
  scale_color_manual(values = colz2, name = "Tuberculosis preventive therapy regimen") +
  annotate(geom = "text", y = tp * 0.8, x = 19, label = "1.0xGDP") +
  annotate(geom = "text", y = tp * 0.8, x = 25, label = "0.5xGDP") +
  coord_flip() +
  scale_y_continuous(label = absspace, limits = c(0, tp)) +
  xlab("") +
  ylab(xlb) +
  theme_classic() +
  ggpubr::grids() +
  theme(legend.position = c(0.65, 0.2))
## GP

## NOTE seems to want to be run interactively?
if (plt) {
  ggsave(GP, file = gh("outdata/figure_nCE_{ACAT}{drx}.pdf"), w = 10, h = 10)
  ggsave(GP, file = gh("outdata/figure_nCE_{ACAT}{drx}.eps"), w = 10, h = 10)
  ggsave(GP, file = gh("outdata/figure_nCE_{ACAT}{drx}.jpg"), w = 10, h = 10)
}


## --- supplementary figure CEACs
GP <- ggplot(CEAC, aes(threshold, prob,
  col = `PT regimen`, lty = intervention
)) +
  scale_color_manual(values = colz) +
  geom_line() +
  facet_wrap(~iso3, ncol = 5) +
  scale_y_continuous(label = scales::percent) +
  scale_x_continuous(label = scales::comma) +
  xlab("Cost-effectiveness threhsold (USD)") +
  ylab("Probability cost-effective")

## GP

if (plt) {
  ggsave(GP, file = gh("outdata/Sfigure_CEAC_{ACAT}{drx}.png"), w = 12, h = 12)
}



## --- supplementary version with all countries
tmp <- unique(CEC[!is.na(gdp), .(gdp, iso3)])
lvls <- tmp[order(gdp), iso3]
tmp[, c("intervention", "PT regimen") := NA]
CEC$iso3 <- factor(CEC$iso3, levels = lvls, ordered = TRUE)
tmp$iso3 <- factor(tmp$iso3, levels = lvls, ordered = TRUE)
tp <- 7e3
unique(CEC$intervention)
CEC[, intervention := gsub("no PT", "no TPT", intervention)]
GP <- ggplot(
  CEC[cpda > 0 & iso3 %in% unique(tmp$iso3)],
  aes(iso3, cpda,
    shape = intervention,
    group = iso3,
    col = `PT regimen`
  )
) +
  geom_line(data = tmp, aes(iso3, gdp / 1, group = 1)) +
  geom_line(data = tmp, aes(iso3, gdp / 2, group = 1), lty = 2) +
  geom_line(data = tmp, aes(iso3, gdp / 5, group = 1), lty = 3) +
  geom_point() +
  annotate(geom = "text", y = tp * 0.8, x = 100, label = "1.0xGDP") +
  annotate(geom = "text", y = tp * 0.8, x = 120, label = "0.5xGDP") +
  annotate(geom = "text", y = tp * 0.8, x = 140, label = "0.2xGDP") +
  coord_flip() +
  scale_shape_manual(values = shps, name = "Intervention") +
  scale_color_manual(values = colz, name = "TPT regimen") +
  scale_y_continuous(label = absspace, limits = c(0, tp)) +
  xlab("Country ISO3 code") +
  ylab(xlb) +
  theme_classic() +
  ggpubr::grids() +
  theme(legend.position = c(0.8, 0.2))

if (plt) {
  ggsave(GP, file = gh("outdata/Sfigure_CE_{ACAT}{drx}.png"), w = 20, h = 25)
}



## --- (really table) ---
## CSV outdata of above data
cecsv <- CEC[cpda > 0 & iso3 %in% unique(tmp$iso3)]
cecsv <- dcast(cecsv,
  iso3 + acat ~ intervention + `PT regimen`,
  value.var = "cpda"
)
rnmz <- names(cecsv)[-c(1, 2)] # format the numbers
cecsv[, c(rnmz) := lapply(
  .SD,
  function(x) format(as.integer(x), nsmall = 0, scientific = FALSE)
),
.SDcols = rnmz
]
if (drx == "") {
  fwrite(cecsv, file = gh("outdata/F3_ICERdata_{ACAT}.csv"))
  save(CEC, file = gh("outdata/HEdata_{ACAT}.Rdata"))
}

if (drx == "") { # begin SA exclusion
  ## --- supplementary figure on cost breakdown
  GP <- ggplot(
    KKR[`PT regimen` %in% c("Lfx", "none")],
    aes(intervention, value, fill = `variable`)
  ) +
    geom_bar(stat = "identity") +
    facet_wrap(~iso3, scales = "free") +
    scale_y_continuous(label = comma) +
    xlab("Intervention (with Lfx-based TPT)") +
    ylab("Cost") +
    theme(
      legend.position = "top",
      legend.title = element_blank(),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
  ## GP

  if (plt) {
    ggsave(GP, file = gh("outdata/Sfigure_costs_{ACAT}.png"), w = 25, h = 15)
  }

  ## --- understanding odd cost countries
  unique(KK$intervention)
  oddcs <- c("RUS", "KAZ", "PER", "BLR")
  KK[
    `PT regimen` %in% "Lfx" &
      intervention == "TPT for eligible",
    attfrac := `ATT-related` / total
  ]
  tmp <- KK[
    is.finite(attfrac) &
      iso3 %in% HBC[g.hbmdr == 1, iso3],
    .(iso3, attfrac)
  ]
  tmp[, odd := ifelse(iso3 %in% oddcs, TRUE, FALSE)]
  tmp <- merge(tmp, DX, by = "iso3", all.x = TRUE, all.y = FALSE)
  tmp[, cl := ifelse(odd, "red", "black")]

  GP <- ggplot(
    tmp,
    aes(prop, attfrac,
      col = I(cl), label = iso3
    )
  ) +
    geom_point() +
    scale_y_continuous(label = percent) +
    scale_x_continuous(label = percent) +
    geom_text_repel() +
    xlab("Proportion of MDR/RR-TB that is FQR") +
    ylab("Proportion of costs that are ATT-related") +
    theme_classic() +
    ggpubr::grids()
  ## GP

  if (plt) {
    ggsave(GP, file = gh("outdata/Sfigure_cost_explore_{ACAT}.png"),
           w = 10, h = 10)
  }

  ## look at unit costs
  C0 <- fread(here("outdata/country_unit_costs.csv"))
  CM <- C0[, .(cost.m = mean(cost.m), cost.me = median(cost.m)), by = unit_cost]
  Codd <- C0[iso3 %in% oddcs, .(iso3, unit_cost, cost.m)]
  Codd <- dcast(Codd, unit_cost ~ iso3, value.var = "cost.m")
  CM <- merge(CM, Codd, by = "unit_cost")
  names(CM)[2:3] <- c("mean", "median")
  fwrite(CM, file = here("outdata/tmp_uc.csv"))
} # end SA exclusion



cat("==== FIGURES done =======\n")

## =================================
## TABLES
## =================================

cat("==== starting TABLES =======\n")

## === outcomes table
IVS <- IV[, .(
  ## absolute
  deaths = sum(deaths),
  lys = sum(lys1),
  incdeaths = sum(incdeaths),
  prevdeaths = sum(prevdeaths),
  inctb = sum(inctb),
  rsatt = sum(rsatt), rratt = sum(rratt),
  ptc = sum(ptc), hhc = sum(hhc), cost = sum(cost)
),
by = .(repn, acat, intervention, `PT regimen`)
]


DIVS <- IV[, .(
  ## increments
  Ddeaths = sum(deaths - deaths0),
  Dlys = sum(lys1 - lys0),
  Dincdeaths = sum(incdeaths - incdeaths0),
  Dprevdeaths = sum(prevdeaths - prevdeaths0),
  Dinctb = sum(inctb - inctb0),
  Drsatt = sum(rsatt - rsatt0), Drratt = sum(rratt - rratt0),
  Dptc = sum(ptc - ptc0), Dhhc = sum(hhc), Dcost = sum(cost - cost0)
), by = .(repn, acat, intervention, `PT regimen`)]


unique(IV$`PT regimen`)
IVS0 <- IV[`PT regimen` == "None", # NOTE otherwise duplicated
  .(
    deaths = sum(deaths0),
    lys = sum(lys0),
    incdeaths = sum(incdeaths0),
    prevdeaths = sum(prevdeaths0),
    inctb = sum(inctb0),
    rsatt = sum(rsatt0),
    rratt = sum(rratt0),
    ptc = sum(ptc0),
    hhc = 0, # hhc not recorded in 04, but =0
    cost = sum(cost0)
  ),
  by = .(repn, acat, intervention, `PT regimen`)
]
## IVS0 <- IVS0[intervention=='PT to <15']
IVS0[, intervention := "No HHCM"]
IVS0[, `PT regimen` := "None"]
IVS <- rbind(IVS, IVS0)
IVS[repn == 1]

## NOTE check
IVS[,table(`PT regimen`,intervention)]

rsIVS <- IV[DST == "RS", .(
  deaths = sum(deaths),
  lys = sum(lys1),
  incdeaths = sum(incdeaths),
  prevdeaths = sum(prevdeaths),
  inctb = sum(inctb)
),
by = .(repn, acat, intervention, `PT regimen`)
]

rrIVS <- IV[DST != "RS", .(
  deaths = sum(deaths),
  lys = sum(lys1),
  incdeaths = sum(incdeaths),
  prevdeaths = sum(prevdeaths),
  inctb = sum(inctb)
),
by = .(repn, acat, intervention, `PT regimen`)
]


rsDIVS <- IV[DST == "RS", .(
  Ddeaths = sum(deaths - deaths0),
  Dlys = sum(lys1 - lys0),
  Dincdeaths = sum(incdeaths - incdeaths0),
  Dprevdeaths = sum(prevdeaths - prevdeaths0),
  Dinctb = sum(inctb - inctb0)
),
by = .(repn, acat, intervention, `PT regimen`)
]

rrDIVS <- IV[DST != "RS", .(
  Ddeaths = sum(deaths - deaths0),
  Dlys = sum(lys1 - lys0),
  Dincdeaths = sum(incdeaths - incdeaths0),
  Dprevdeaths = sum(prevdeaths - prevdeaths0),
  Dinctb = sum(inctb - inctb0)
),
by = .(repn, acat, intervention, `PT regimen`)
]


rsIVS0 <- IV[DST == "RS" & `PT regimen` == "None",
  .(
    deaths = sum(deaths0),
    lys = sum(lys0),
    incdeaths = sum(incdeaths0),
    prevdeaths = sum(prevdeaths0),
    inctb = sum(inctb0)
  ),
  by = .(repn, acat, intervention, `PT regimen`)
]

rsIVS0[, table(intervention, `PT regimen`)]
rrIVS0 <- IV[DST != "RS" & `PT regimen` == "None",
  .(
    deaths = sum(deaths0),
    lys = sum(lys0),
    incdeaths = sum(incdeaths0),
    prevdeaths = sum(prevdeaths0),
    inctb = sum(inctb0)
  ),
  by = .(repn, acat, intervention, `PT regimen`)
]


## rrIVS0 <- rrIVS0[intervention=='PT to <15']
rrIVS0[, intervention := "No HHCM"]
rrIVS <- rbind(rrIVS, rrIVS0)
## rsIVS0 <- rsIVS0[intervention=='PT to <15']
rsIVS0[, intervention := "No HHCM"]
rsIVS <- rbind(rsIVS, rsIVS0)

## outcomes in total
vrs <- c("incdeaths", "prevdeaths", "inctb")
out1 <- makehilo(IVS, cls = vrs)
rstmp <- makehilo(rsIVS, cls = "inctb")
rrtmp <- makehilo(rrIVS, cls = "inctb")
drop <- c(paste(vrs, "lo", sep = "."), paste(vrs, "hi", sep = "."))
out1[, c(drop) := NULL]
out1[, rtype := "total"]
## incremental outcomes
dvrs <- paste0("D", vrs)
out2 <- makehilo(DIVS, cls = dvrs)
drstmp <- makehilo(rsDIVS, cls = "Dinctb")
drrtmp <- makehilo(rrDIVS, cls = "Dinctb")
drop <- c(paste(dvrs, "lo", sep = "."), paste(dvrs, "hi", sep = "."))
out2[, c(drop) := NULL]
out2[, rtype := "incremental"]
setnames(out2, old = dvrs, new = vrs)

## extra data splitting RR/RS inctb
tmp1 <- merge(rstmp[, .(`PT regimen`, intervention, rsinctb = inctb)],
  rrtmp[, .(`PT regimen`, intervention, rrinctb = inctb)],
  by = c("PT regimen", "intervention")
) # split in inctb

tmp2 <- merge(drstmp[, .(`PT regimen`, intervention, rsinctb = Dinctb)],
  drrtmp[, .(`PT regimen`, intervention, rrinctb = Dinctb)],
  by = c("PT regimen", "intervention")
) # split in inctb (incremental)

tmp1[, rtype := "total"]
tmp2[, rtype := "incremental"]
tmp <- rbind(tmp1, tmp2)


## combine & relevel
out <- rbind(out1, out2)
out <- merge(out, tmp, all = TRUE) # dropped no HHCM here

out <- melt(out, id = c("rtype", "intervention", "PT regimen"))
out$rtype <- factor(out$rtype, levels = c("total", "incremental"))
out$variable <- factor(out$variable,
  levels = c("inctb", "rsinctb", "rrinctb", "incdeaths", "prevdeaths")
)


unique(out$intervention)
out$intervention <- factor(out$intervention,
  levels = c(
    "No HHCM", "HHCM, no PT",
    "TPT for eligible"
  )
)
out$`PT regimen` <- factor(out$`PT regimen`,
  levels = c("None", "Lfx")
)


## reshape
outcomes <- dcast(out,rtype  + variable ~
                        intervention + `PT regimen`)

outcomes$acat <- ACAT
## reorder cols
names(outcomes)
resnames <- c(
  "acat", "rtype", "variable", "No HHCM_None", "HHCM, no PT_None",
  "TPT for eligible_Lfx"
)


setcolorder(outcomes, resnames)

if (drx == "") { # SA exclusion
  fwrite(outcomes, file = gh("outdata/table_outcomes_{ACAT}.csv"))
}



## === resources table
rzn <- c("hhc", "ptc", "rsatt", "rratt")
rznl <- c("repn", "intervention", "PT regimen", rzn)

## total
rez1 <- IVS[, ..rznl]
rez1 <- makehilo(rez1, cls = rzn)
rez1[, rtype := "total"]

## incremental
setnames(DIVS, old = paste0("D", rzn), new = rzn)
rez2 <- DIVS[, ..rznl]
rez2 <- makehilo(rez2, cls = rzn)
rez2[, rtype := "incremental"]


## combine & relevel
keep <- c("rtype", rznl[-1])
rez <- rbind(rez1[, ..keep], rez2[, ..keep])

rez <- melt(rez, id = c("rtype", "intervention", "PT regimen"))
rez$rtype <- factor(rez$rtype, levels = c("total", "incremental"))
rez$variable <- factor(rez$variable, levels = rzn)
rez$intervention <- factor(rez$intervention,
  levels = c(
    "No HHCM", "HHCM, no PT",
    "TPT for eligible"
  )
)
rez$`PT regimen` <- factor(rez$`PT regimen`,
  levels = c("None", "Lfx")
)

## reshape
resources <- dcast(rez, rtype + variable ~
  intervention + `PT regimen`)
resources$acat <- ACAT
## reorder cols
setcolorder(resources, resnames)

if (drx == "") {
  fwrite(resources, file = gh("outdata/table_resources_{ACAT}.csv"))
}

## === health economics table
WRa <- IV[, .(deaths0 = sum(deaths0), cost0 = sum(cost0), lys0 = sum(lys0)),
  by = .(repn, acat, intervention, `PT regimen`, g_whoregion)
]
WRc <- IV[, .(deaths = sum(deaths), cost = sum(cost), lys = sum(lys1)),
  by = .(repn, acat, intervention, `PT regimen`, g_whoregion)
]

WRa[, table(`PT regimen`, intervention)]


WRc[`PT regimen` == "FQ", `PT regimen` := "Lfx"]

WR0 <- unique(WRa[, .(repn, acat, deaths0, cost0, lys0, g_whoregion)])

WR <- merge(WRc, WR0, by = c("repn", "acat", "g_whoregion"), all.x = TRUE)
WR[, c("Dcost", "Dlys") := .(cost - cost0, lys0 - lys)]
WR[, Ddeaths := deaths - deaths0]

WR[, table(`PT regimen`, intervention)]

## global numbers
Wa <- IV[, .(deaths0 = sum(deaths0), cost0 = sum(cost0), lys0 = sum(lys0)),
  by = .(repn, acat, intervention, `PT regimen`)
]
Wc <- IV[, .(deaths = sum(deaths), cost = sum(cost), lys = sum(lys1)),
  by = .(repn, acat, intervention, `PT regimen`)
]

Wc[`PT regimen` == "FQ", `PT regimen` := "Lfx"]

unique(Wa[, .(repn, acat, `PT regimen`, deaths0, cost0, lys0)])
W0 <- unique(Wa[, .(repn, acat, deaths0, cost0, lys0)])

W <- merge(Wc, W0, by = c("repn", "acat"), all.x = TRUE)
W[, c("Dcost", "Dlys") := .(cost - cost0, lys0 - lys)]
W[, Ddeaths := deaths - deaths0]


WM <- W[, .(Dcost = mean(Dcost), Dlys = mean(Dlys)),
  by = .(acat, `PT regimen`, intervention)
]
WM[, ICER := Dcost / Dlys]

## rescale costs to millions
W[, c("cost", "cost0", "Dcost") := .(cost / 1e6, cost0 / 1e6, Dcost / 1e6)]
W0[, cost0 := cost0 / 1e6]


## --- compute table from here:-----
## compute mean/hi/lo
qtys <- c(
  "deaths", "cost", "lys",
  "Ddeaths", "Dcost", "Dlys"
)
Wo <- makehilo(W, qtys)

## add ICERS
Wo <- merge(Wo,
  W[, .(ICER = paste0(round(1e6 * mean(Dcost) /
    mean(Dlys)))), # NOTE including 1 mln due to scaling above
  by = .(acat, `PT regimen`, intervention)
  ],
  by = c("PT regimen", "intervention")
)

## reformat
qtys <- c("PT regimen", "intervention", "ICER", qtys)
Wo <- melt(Wo[, ..qtys], id = c("PT regimen", "intervention"))
Wo$intervention <- factor(Wo$intervention,
  levels = c(
    "HHCM, no PT",
    "TPT for eligible"
  ),
  ordered = TRUE
)
Wo$`PT regimen` <- factor(Wo$`PT regimen`,
  levels = c("None", "Lfx"),
  ordered = TRUE
)

Wo <- dcast(Wo, variable ~ intervention + `PT regimen`, value.var = "value")
setkey(Wo, variable)
Wo <- Wo[c("cost", "deaths", "lys", "Dcost", "Ddeaths", "Dlys", "ICER")]



tmp <- W0[, lapply(.SD, seehere), .SDcols = c("deaths0", "cost0", "lys0")]
tmp <- unlist(tmp)
tmp <- tmp[c("cost0", "deaths0", "lys0")]
tmp <- c(unname(tmp), rep(0, 3), "-")

Wo[, None := tmp]
Wo[, acat := ACAT]
nmz <- names(Wo)

setcolorder(Wo, nmz[c(5, 1, 4, 2, 3)]) # NOTE this might be frail



## Wo


fwrite(Wo, file = gh("outdata/table_HE_{ACAT}{drx}.csv"))

## =====================================================

## TODO
## HBC version jj



cat("==== TABLES done =======\n")
## =========== new figure ================
RE <- fread(gh("outdata/table_resources_{ACAT}.csv"))
OU <- fread(gh("outdata/table_outcomes_{ACAT}.csv"))
HE <- fread(gh("outdata/table_HE_{ACAT}{drx}.csv"))

names(RE)[3] <- "quantity"
RE <- melt(RE, id = c("acat", "rtype", "quantity"))
RE[, category := "resources"]

names(OU)[3] <- "quantity"
OU <- melt(OU, id = c("acat", "rtype", "quantity"))
OU[, category := "outcomes"]

names(HE)[2] <- "quantity"
HE[, rtype := "incremental"]
HE[1:3, rtype := "total"]
HE <- melt(HE, id = c("acat", "rtype", "quantity"))
HE[, category := "health economic"]

ALL <- rbindlist(list(RE, OU, HE))

getmid <- function(x) {
  unlist(lapply(x, function(y) strsplit(y, split = " ")[[1]][1]))
}
makenum <- function(x) as.numeric(gsub(",", "", x))

## graph utilities
absspace <- function(x, ...) {
  format(abs(x), ..., big.mark = " ", scientific = FALSE, trim = TRUE)
}



## convert -ve to +ve for prevented
reformatDdeath <- function(x) {
  x <- as.character(x)
  front <- strsplit(x, split = " \\(")
  front <- unlist(lapply(front, function(x) gsub("-", "", x[1])))
  pattern <- "(\\(.*?\\))"
  matches <- gregexpr(pattern, test)
  overlap <- regmatches(test, matches)
  overlapclean <- unlist(overlap)
  overlapclean <- gsub("\\(|\\)", "", overlapclean)
  oversplit <- strsplit(overlapclean, split = " - ")
  oversplit <- lapply(oversplit, rev)
  oversplit <- lapply(oversplit, function(x) gsub("-", "", x))
  oversplit <- lapply(
    oversplit,
    function(x) paste0("(", x[1], " to ", x[2], ")")
  )
  front[front != "0"] <- paste0(front[front != "0"], " ", oversplit)
  front
}

test <- HE[quantity == "Ddeaths", value]
## reformatDdeath(test)
ALL[, txt := as.character(value)]
ALL[quantity == "Ddeaths", txt := reformatDdeath(txt)]
ALL[, value := makenum(getmid(value))]


keep <- c("Dcost", "Ddeaths", "ptc", "ICER")


## prepare data
unique(ALL$variable)
tmp <- ALL[rtype == "incremental" & quantity %in% keep]
tmp <- tmp[variable != "No HHCM_None"]
tmp <- tmp[variable != "None"]
tmp$variable <- factor(tmp$variable,
  levels = c(c("HHCM, no PT_None", "TPT for eligible_Lfx"))
)
tmp[value < 0, value := -value]
tmp[quantity == "ptc", quantity := "Additional PT courses"]
tmp[quantity == "Dcost", quantity := "Cost (million USD)"]
tmp[quantity == "Ddeaths", quantity := "Deaths prevented"]
tmp[quantity == "ICER", quantity := "ICER (USD per DALY averted)"]


inmz <- c(
  "Household contact management,\n no tuberculosis preventive therapy",
  "Tuberculosis preventive therapy for\n all eligible contacts"
)

tmp[, unique(variable)]
tmp[variable == "HHCM, no PT_None", intervention := inmz[1]]
tmp[variable == "TPT for eligible_Lfx", intervention := inmz[2]]
tmp$intervention <- factor(tmp$intervention, levels = inmz, ordered = TRUE)
## with text on
tmp[, v := max(value) / 2, by = quantity] # location for text


ggplot(
  tmp,
  aes(x = intervention, y = value, fill = variable)
) +
  scale_y_continuous(label = absspace) +
  geom_bar(stat = "identity") +
  scale_fill_colorblind() +
  facet_grid(. ~ quantity, scales = "free") +
  coord_flip() +
  xlab("") +
  ylab("") +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.major = element_line(colour = "darkgrey"),
    panel.grid.minor = element_line(colour = "darkgrey"),
    strip.background = element_blank(),
    strip.placement = "outside"
  )

if (plt) {
  ggsave(gh("outdata/Figure_{ACAT}.png"), w = 15, h = 5)
}



ggplot(tmp,
       aes(x=intervention,y=value,fill=variable))+
  scale_y_continuous(label=absspace)+
  geom_bar(stat='identity')+
  scale_fill_colorblind()+
  facet_grid(quantity~.,scales='free',switch='y')+
  xlab('')+ylab('')+
  theme(legend.position='none',
        axis.text.x = element_text(angle=90,hjust=1),
        panel.grid.major = element_line(colour="darkgrey"),
        panel.grid.minor = element_line(colour="darkgrey"),
        strip.background = element_blank(),
        strip.placement = "outside")

if(plt)
  ggsave(gh('outdata/FigureU_{ACAT}.png'),w=5,h=12)

ggplot(tmp,
       aes(x=intervention,y=value,fill=variable))+
  scale_y_continuous(label=absspace)+
  geom_bar(stat='identity')+
  scale_fill_colorblind()+
  facet_grid(. ~ quantity,scales='free')+
  coord_flip() + xlab('')+ylab('')+
  geom_text(aes(x=intervention,y=v,label=txt),col='royalblue')+
  theme(legend.position='none',
        axis.text.x = element_text(angle=45,hjust=1),
        panel.grid.major = element_line(colour="darkgrey"),
        panel.grid.minor = element_line(colour="darkgrey"),
        strip.background = element_blank(),
        strip.placement = "outside")

if(plt){
  ggsave(gh('outdata/FigureB_{ACAT}.png'),w=15,h=5)
  ggsave(gh("outdata/FigureB_{ACAT}.pdf"), w = 15, h = 5)
  ggsave(gh("outdata/FigureB_{ACAT}.eps"), w = 15, h = 5)
}


## ---- appendix figure comparing with old results
# RE2 <- fread('https://raw.githubusercontent.com/petedodd/DRHHCM/main/output/table_resources.csv')
# (ditch <- grep('BDQ|MXF|DLM',names(RE2),value=TRUE))
# RE2[,c(ditch):=NULL]
# names(RE2) <- gsub('FQ','Lfx',names(RE2))
# OU2 <- fread('https://raw.githubusercontent.com/petedodd/DRHHCM/main/output/table_outcomes.csv')
# (ditch <- grep('BDQ|MXF|DLM',names(OU2),value=TRUE))
# OU2[,c(ditch):=NULL]
# names(OU2) <- gsub('FQ','Lfx',names(OU2))
# HE2 <- fread('https://raw.githubusercontent.com/petedodd/DRHHCM/main/output/table_HE.csv')
# (ditch <- grep('BDQ|MXF|DLM',names(HE2),value=TRUE))
# HE2[,c(ditch):=NULL]
# 
# names(RE2)[2] <- 'quantity'
# RE2 <- melt(RE2,id=c('rtype','quantity'))
# RE2[,category:='resources']
# names(OU2)[2] <- 'quantity'
# OU2 <- melt(OU2,id=c('rtype','quantity'))
# OU2[,category:='outcomes']
# names(HE2)[1] <- 'quantity'
# HE2[,rtype:='incremental']
# HE2[1:3,rtype:='total']
# HE2 <- melt(HE2,id=c('rtype','quantity'))
# HE2[,category:='health economic']
# 
# ALL2 <- rbindlist(list(RE2,OU2,HE2))
# ALL2[,txt:=value]
# ALL2[quantity=='Ddeaths',txt:=reformatDdeath(txt)]
# ALL2[,value:=makenum(getmid(value))]
# 
# ## prepare data
# tmp2 <- ALL2[rtype=='incremental' & quantity %in% keep]
# tmp2 <- tmp2[variable!='No HHCM_none']
# tmp2 <- tmp2[variable !='none']
# tmp2$variable <- factor(tmp2$variable,levels=c(c('HHCM, no PT_none','PT to <5/HIV+_Lfx',
#                                                  'PT to <5/HIV+/TST+_Lfx','PT to <15_Lfx')))
# tmp2[value<0,value:=-value]
# tmp2[quantity=='ptc',quantity:='Additional PT courses']
# tmp2[quantity=='Dcost',quantity:='Cost (million USD)']
# tmp2[quantity=='Ddeaths',quantity:='Deaths prevented']
# tmp2[quantity=='ICER',quantity:='ICER (USD per DALY averted)']
# tmp2[,unique(variable)]
# tmp2[variable=="HHCM, no PT_none",intervention:=inmz[1]]
# tmp2[variable=="PT to <5/HIV+_Lfx",intervention:=inmz[2]]
# tmp2[variable=="PT to <5/HIV+/TST+_Lfx",intervention:=inmz[3]]
# tmp2[variable=="PT to <15_Lfx",intervention:=inmz[4]]
# tmp2$intervention <- factor(tmp2$intervention,levels=inmz,ordered=TRUE)
# tmp2[,v:=max(value)/2,by=quantity] #location for text
# 
# 
# ## join
# tmp[,analysis:='original']
# tmp2[,analysis:='updated']
# tmpb <- rbind(tmp,tmp2,fill=TRUE)
# 
# 
# 
# GP <- ggplot(tmpb,
#              aes(x=analysis,y=value,fill=variable))+
#   scale_y_continuous(label=absspace)+
#   geom_bar(stat='identity')+
#   scale_fill_colorblind()+
#   facet_grid(intervention ~ quantity,scales='free',switch='y')+
#   coord_flip() + xlab('')+ylab('')+
#   geom_text(aes(x=analysis,y=v,label=txt),col='royalblue')+
#   theme(legend.position='none',
#         axis.text.x = element_text(angle=45,hjust=1),
#         panel.grid.major = element_line(colour="darkgrey"),
#         panel.grid.minor = element_line(colour="darkgrey"),
#         strip.background = element_blank(),
#         strip.placement = "outside")
# 
# 
# ggsave(GP,file=gh('outdata/FigureC_{ACAT}.png'),w=15,h=11)


## ============================================
## combined table
A <- fread(gh("outdata/table_resources_{ACAT}.csv"))
B <- fread(gh("outdata/table_outcomes_{ACAT}.csv"))
C <- fread(gh("outdata/table_HE_{ACAT}.csv"))


ALL <- rbindlist(list(A, B))
ALL <- ALL[rtype == "incremental"]
ALL <- ALL[variable %in% c("hcc", "ptc", "inctb", "rsinctb", "rrinctb")]

C[, rtype := "incremental"]
C <- C[variable %in% c("Ddeaths", "Dlys", "Dcost", "ICER")]

names(ALL)
names(C)[3] <- names(ALL)[4]

ALL <- rbind(ALL, C, use.names = TRUE)
ALL[, rtype := NULL]
# ALL <- ALL[c(5,1:4,6:8)]
ALL[2:5, `No HHCM_None` := "0"]
ALL[, variable := gsub("D", "", variable)]

fwrite(ALL, file = gh("outdata/AppendixTable_{ACAT}.csv"))


