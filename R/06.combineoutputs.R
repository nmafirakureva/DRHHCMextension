## this is intended for pulling together the outputs across ages groups
## first ICERs
library(here)
library(data.table)
library(ggrepel)
library(ggpubr)
library(paletteer)
library(scales)
source(here("R/utils/packages_and_commonfuns.R"))

load(here("data/HBC.Rdata"))

## read in
F3_ICERdata <- table_resources <- table_outcomes <- table_outcomes_cum <- AEests <- etable_NN <- tabzHE <- list()
HED <- list()
for (ag in agz) {
  ## NOTE this includes no HHCM as baseline
  tmp <- fread(gh("outdata/table_HE_{ag}.csv"))
  tabzHE[[ag]] <- tmp
  ## NOTE this data is relative to no HHCM, for TPT versions only
  tmp <- fread(gh("outdata/etable_NN_{ag}.csv"))
  tmp[, acat := ag]
  etable_NN[[ag]] <- tmp
  ## NOTE now stratified w/ or w/o test
  tmp <- fread(gh("outdata/AEests_{ag}.csv"))
  AEests[[ag]] <- tmp
  ## NOTE this data incnludes no HHCM
  tmp <- fread(gh("outdata/table_outcomes_{ag}.csv"))
  table_outcomes[[ag]] <- tmp
  ## NOTE this data includes no HHCM
  tmp <- fread(gh("outdata/table_outcomes_cum_{ag}.csv"))
  table_outcomes_cum[[ag]] <- tmp
  ## NOTE this data includes no HHCM
  tmp <- fread(gh("outdata/table_resources_{ag}.csv"))
  table_resources[[ag]] <- tmp
  ## NOTE these data include ICERs for HHCM relative to no HHCM
  tmp <- fread(gh("outdata/F3_ICERdata_{ag}.csv"))
  F3_ICERdata[[ag]] <- tmp
  ## NOTE this data is relative to no HHCM
  load(gh("outdata/HEdata_{ag}.Rdata"))
  HED[[ag]] <- CEC
}
tabzHE <- rbindlist(tabzHE)
etable_NN <- rbindlist(etable_NN)
AEests <- rbindlist(AEests)
table_outcomes <- rbindlist(table_outcomes)
table_outcomes_cum <- rbindlist(table_outcomes_cum)
table_resources <- rbindlist(table_resources)
F3_ICERdata <- rbindlist(F3_ICERdata)
tabzHE$acat <- factor(tabzHE$acat, levels = agz, ordered = TRUE)
etable_NN$acat <- factor(etable_NN$acat, levels = agz, ordered = TRUE)
names(AEests)[2] <- "acat"
AEests$acat <- factor(AEests$acat, levels = agz, ordered = TRUE)
table_outcomes$acat <- factor(table_outcomes$acat, levels = agz, ordered = TRUE)
table_outcomes_cum$acat <- factor(table_outcomes_cum$acat, levels = agz, ordered = TRUE)
table_resources$acat <- factor(
  table_resources$acat,
  levels = agz,
  ordered = TRUE
)
F3_ICERdata$acat <- factor(F3_ICERdata$acat, levels = agz, ordered = TRUE)
HED <- rbindlist(HED)

## NNT:
ggplot(etable_NN, aes(acat, value, fill = quantity)) +
  facet_grid(variable ~ intervention) +
  geom_bar(stat = "identity", position = "dodge") +
  xlab("Age") +
  ylab("Number needed to prevent") +
  theme_linedraw() +
  theme(
    legend.title = element_blank(),
    legend.position = "top",
    axis.text.x = element_text(angle = 45, hjust = 1)
  )


ggsave(file = gh("outdata/upload/age_NNT.png"), w = 10, h = 10)

## --- tables
## outcomes: save
## NOTE does not include include no HHCM
TO <- melt(
  table_outcomes[rtype == "incremental"],
  id = c("acat", "variable", "rtype")
)
TO <- TO[variable.1 != "No HHCM_None"]
TO <- dcast(TO, acat + variable.1 ~ variable, value.var = "value")
TO <- TO[, .(
  acat,
  intervention = variable.1,
  inctb,
  rsinctb,
  rrinctb,
  incdeaths,
  prevdeaths
)]

nmz <- intersect(vkey$variable, names(TO))
nmz2 <- vkey$varname[match(nmz, vkey$variable)]
nmz <- c("intervention", "acat", nmz)
nmz2 <- c("Intervention", "Age", nmz2)
setnames(TO, nmz, nmz2)

fwrite(TO, file = gh("outdata/upload/age_inc_outcomes.csv"))

## resources: save
## NOTE does not include include no HHCM
TR <- melt(
  table_resources[rtype == "incremental"],
  id = c("acat", "variable", "rtype")
)
TR <- TR[variable.1 != "No HHCM_None"]
TR <- dcast(TR, acat + variable.1 ~ variable, value.var = "value")
TR <- TR[, .(
  acat,
  intervention = variable.1,
  hhc,
  ptc,
  rratt,
  rsatt
)]

nmz <- intersect(vkey$variable, names(TR))
nmz2 <- vkey$varname[match(nmz, vkey$variable)]
nmz <- c("intervention", "acat", nmz)
nmz2 <- c("Intervention", "Age", nmz2)
setnames(TR, nmz, nmz2)

fwrite(TR, file = gh("outdata/upload/age_inc_resources.csv"))

## graphical version data
tmpo <- table_outcomes[rtype == "incremental"]
tmpr <- table_resources[rtype == "incremental"]
tmp <- rbind(tmpr, tmpo)
## reformat
tmp[, c("A_m", "A_l", "A_h") := xyz_to_mlh(`HHCM, no PT_None`)]
tmp[, c("B_m", "B_l", "B_h") := xyz_to_mlh(`TPT for eligible (w/o test)_Lfx`)]
tmp[, c("C_m", "C_l", "C_h") := xyz_to_mlh(`TPT for eligible (w/ test)_Lfx`)]
tmp <- melt(
  tmp[
    variable %in% c(
      "hhc", "ptc",
      "rsatt", "rratt",
      "rsinctb", "rrinctb",
      "incdeaths", "prevdeaths"
    ),
    .(acat, qty = variable, A_m, A_l, A_h, B_m, B_l, B_h, C_m, C_l, C_h)
  ],
  id = c("acat", "qty")
)
tmp[, c("intervention", "type") := tstrsplit(variable, split = "_")]
tmp <- dcast(tmp, acat + qty + intervention ~ type, value.var = "value")
ikey <- data.table(
  intervention = c("A", "B", "C"),
  Intervention = c(
    "HHCM, no PT",
    "TPT for eligible (w/o test)",
    "TPT for eligible (w/ test)"
  )
)
tmp <- merge(tmp, ikey, by = "intervention", all.x = TRUE)

## graph
paneldat <- data.table(
  var = c(
    "hhc", "ptc",
    "rsatt", "rratt",
    "rsinctb", "rrinctb",
    "incdeaths", "prevdeaths"
  ),
  ttl = c(
    "Household contacts",
    "Preventive treatment courses",
    "Rifampicin-susceptible ATT courses",
    "Rifampicin-resistant ATT courses",
    "Rifampicin-susceptible incident tuberculosis",
    "Rifampicin-resistant incident tuberculosis",
    "Incidence tuberculosis deaths",
    "Prevalence tuberculosis deaths"
  ),
  lbs = c("A", "", "", "", "B", "", "", "")
)

## graph
## 4 rows
## a) HHC, TPT
## b) RS-ATT, RR-ATT
## c) RS, RR inc
## d) inc deaths, prev deaths

## NOTE these outputs are relative to no HHCM
## make graph
GPL <- list()
for (v in paneldat$var) {
  pd <- position_dodge(width = 0.2)
  GPL[[v]] <- ggplot(
    tmp[qty == v],
    aes(acat, m,
      ymin = l, ymax = h,
      col = Intervention, group = Intervention, shape = Intervention
    )
  ) +
    geom_line() +
    scale_colour_paletteer_d("ltc::trio1") +
    geom_hline(yintercept = 0, lty = 2) +
    geom_point(position = pd) +
    scale_shape(solid = FALSE) +
    scale_y_continuous(label = comma) +
    geom_errorbar(width = 0.2, position = pd) +
    theme_linedraw() +
    labs(
      x = "Age (years)", y = "Incremental value",
      title = paneldat[var == v, ttl]
    )
}
GP <- ggarrange(
  plotlist = GPL,
  nrow = 4, ncol = 2,
  common.legend = TRUE, legend = "top",
  labels = paneldat$lbs
)
GP

ggsave(GP,
  filename = gh("outdata/upload/age_outcomes_resources.png"),
  w = 10, h = 15
)

## === AE data
## first trying to reformat above with aggregation & unc
AEG <- copy(AEests)
AEG[, c("MSAE", "MSAE.lo", "MSAE.hi") := xyz_to_mlh(`Adverse Events`)]
AEG[
  ,
  c(
    "G2pSAE",
    "G2pSAE.lo",
    "G2pSAE.hi"
  ) := xyz_to_mlh(`Serious Adverse Events`)
]
AEG <- melt(
  AEG[, .(
    g_whoregion = `WHO region`,
    acat, intervention,
    MSAE, MSAE.S = abs(MSAE.lo - MSAE.hi) / 3.92,
    G2pSAE, G2pSAE.S = abs(G2pSAE.lo - G2pSAE.hi) / 3.92
  )],
  id = c("g_whoregion", "acat", "intervention")
)
AEG[, type := ifelse(grepl("\\.S", variable), "S", "m")]
AEG[, variable := gsub("\\.S", "", variable)]
AEG <- dcast(AEG,
  acat + intervention + g_whoregion + variable ~ type,
  value.var = "value"
)
AEG <- AEG[,
  .(m = sum(m), S = sqrt(sum(S^2))),
  by = .(acat, intervention, variable)
]
AEG <- AEG[, .(acat,
  qty = variable,
  h = m + 1.96 * S, l = m - 1.96 * S, m, Intervention = intervention
)]
AEG <- merge(AEG,
  unique(tmp[, intervention, Intervention]),
  by = "Intervention", all.x = TRUE
)
xtra <- unique(AEG[, .(acat, qty)])
xtra[
  ,
  c("h", "l", "m", "intervention") := .(
    0, 0, 0, "A"
  )
]
xtra <- merge(xtra, unique(tmp[, intervention, Intervention]),
  by = "intervention", all.x = TRUE
)
AEG <- rbind(AEG, xtra)

## add on to main data
tmp2 <- rbind(tmp, AEG)

## graph
paneldat <- data.table(
  var = c(
    "hhc", "ptc",
    "rsatt", "rratt",
    "rsinctb", "rrinctb",
    "incdeaths", "prevdeaths",
    "MSAE", "G2pSAE"
  ),
  ttl = c(
    "Household contacts",
    "Preventive treatment courses",
    "Rifampicin-susceptible ATT courses",
    "Rifampicin-resistant ATT courses",
    "Rifampicin-susceptible incident tuberculosis",
    "Rifampicin-resistant incident tuberculosis",
    "Incidence tuberculosis deaths",
    "Prevalence tuberculosis deaths",
    "Adverse Events",
    "Serious Adverse Events"
  ),
  lbs = c("A", "", "", "", "B", "", "", "", "C", "")
)


## NOTE these outputs are relative to no HHCM
## make graph
GPL <- list()
for (v in paneldat$var) {
  pd <- position_dodge(width = 0.2)
  GPL[[v]] <- ggplot(
    tmp2[qty == v],
    aes(acat, m,
      ymin = l, ymax = h,
      col = Intervention, group = Intervention, shape = Intervention
    )
  ) +
    geom_line() +
    scale_colour_paletteer_d("ltc::trio1") +
    geom_hline(yintercept = 0, lty = 2) +
    geom_point(position = pd) +
    scale_shape(solid = FALSE) +
    scale_y_continuous(label = comma) +
    geom_errorbar(width = 0.2, position = pd) +
    theme_linedraw() +
    labs(
      x = "Age (years)", y = "Incremental value",
      title = paneldat[var == v, ttl]
    )
}

GP <- ggarrange(
  plotlist = GPL,
  nrow = 5, ncol = 2,
  common.legend = TRUE, legend = "top",
  labels = paneldat$lbs
)
GP

ggsave(GP,
  filename = gh("outdata/upload/age_outcomes_resources_long.png"),
  w = 10, h = 16
)
ggsave(GP,
  filename = gh("outdata/upload/Figure5.pdf"),
  w = 10, h = 16
)

ggsave(GP,
       filename = gh("outdata/upload/Figure5.png"),
       w = 10, h = 16
)

## NOTE this can only be about maximal PT in group
AEL <- AEests
AEL[, MSAE := getmidz(`Adverse Events`)]
AEL[, G2pMSAE := getmidz(`Serious Adverse Events`)]
AEL$acat <- factor(AEL$acat, levels = agz, ordered = TRUE)
AES <- AEL[,
  .(MSAE = sum(MSAE), G2pMSAE = sum(G2pMSAE)),
  by = .(acat, intervention)
]
AESM <- melt(AES, id = c("acat", "intervention"))
AELM <- melt(
  AEL,
  id = c("acat", "intervention", "WHO region"),
  measure.vars = c("MSAE", "G2pMSAE")
)
AESM[, varlong := ifelse(variable == "MSAE",
  "Adverse Events", "Serious Adverse Events (Grade 2+)"
)]
AELM[, varlong := ifelse(variable == "MSAE",
  "Adverse Events", "Serious Adverse Events (Grade 2+)"
)]


ggplot(AESM, aes(acat, value, fill = intervention)) +
  geom_bar(stat = "identity", position = "dodge") +
  facet_wrap(~varlong) +
  scale_y_continuous(label = comma) +
  xlab("Age") +
  ylab("Number of Adverse Events") +
  theme_linedraw() +
  theme(
    legend.position = "top",
    legend.title = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

ggsave(file = gh("outdata/upload/age_AE.png"), w = 7, h = 5)

ggplot(
  AELM,
  aes(acat, value,
    col = `WHO region`,
    group = paste(`WHO region`, variable, intervention)
  )
) +
  facet_grid(varlong ~ intervention) +
  geom_line() +
  geom_point() +
  scale_y_continuous(label = comma) +
  xlab("Age") +
  ylab("Number of Adverse Events") +
  theme_linedraw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

ggsave(file = gh("outdata/upload/age_AEreg.png"), w = 8, h = 6)


tmp <- AEests[, .(
  `WHO region`,
  acat, intervention,
  `Adverse Events`, `Serious Adverse Events`
)]

tmp2 <- melt(tmp, id.vars = c("WHO region", "acat", "intervention"))
names(tmp2)[names(tmp2) == "variable"] <- "Type"
names(tmp2)[names(tmp2) == "acat"] <- "Age"
names(tmp2)[names(tmp2) == "intervention"] <- "Intervention"

tmp2 <- dcast(tmp2, `WHO region`+ Intervention + Type ~ Age)

fwrite(tmp2, file = gh("outdata/upload/age_reg_AE.csv"))

## reformat
tabzHE[,
  c("none", "ACF", "TPT_test", "TPT_notest") := .(
    getmidz(`None`),
    getmidz(`HHCM, no PT_None`),
    getmidz(`TPT for eligible (w/ test)_Lfx`),
    getmidz(`TPT for eligible (w/o test)_Lfx`)
  )
]

them <- melt(
  tabzHE[, .(acat, qty = variable, none, ACF, TPT_test, TPT_notest)],
  id = c("acat", "qty")
)

them$acat <- factor(them$acat, levels = agz, ordered = TRUE)
them$variable <- factor(
  them$variable,
  levels = c("none", "ACF", "TPT_test", "TPT_notest"),
  ordered = TRUE
)

## NOTE includes no HHCM
ggplot(them, aes(acat, value, col = variable, group = paste(qty, variable))) +
  geom_line() +
  facet_grid(qty ~ ., scales = "free_y")

## ICERS
## ggplot(them[qty=="ICER"],aes(acat,value,fill=variable,group=variable))+
##   geom_bar(stat="identity",position="dodge")

## NOTE ICERs relative to no HHCM
them[qty == "ICER"]
tmp <- them[qty == "ICER" & grepl("TPT", variable)]
tmp[,
  var := ifelse(
    variable == "TPT_notest",
    "PT with TBI test",
    "PT without TBI test"
  )
]
tmp$var <- factor(
  tmp$var,
  levels = c(
    "PT with TBI test",
    "PT without TBI test"
  ),
  ordered = TRUE
)


ggplot(
  tmp,
  aes(acat, value, fill = var)
) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_y_continuous(label = comma) +
  xlab("Age") +
  ylab("ICER (USD/DALY averted)") +
  theme_classic() +
  ggpubr::grids() +
  theme(legend.position = "top", legend.title = element_blank())

ggsave(file = gh("outdata/upload/age_ICER.png"), w = 7, h = 5)


## NOTE includes no HHCM
## costs: save
ggplot(
  them[qty == "cost"],
  aes(acat, value, fill = variable, group = variable)
) +
  geom_bar(stat = "identity", position = "dodge") +
  xlab("Age") +
  ylab("Costs") +
  theme_classic() +
  theme(legend.title = element_blank(), legend.position = "top") +
  ggpubr::grids()

ggsave(file = gh("outdata/upload/age_costs.png"), w = 7, h = 5)

## NOTE includes no HHCM
## deaths: save
ggplot(
  them[qty == "deaths"],
  aes(acat, value, fill = variable, group = variable)
) +
  geom_bar(stat = "identity", position = "dodge") +
  xlab("Age") +
  ylab("Deaths") +
  theme_classic() +
  theme(legend.title = element_blank(), legend.position = "top") +
  ggpubr::grids()


ggsave(file = gh("outdata/upload/age_deaths.png"), w = 7, h = 5)


## NOTE these cumulators are by age, cumulating across age
## the increments **relative to no HHCM**

## cumulators
tmp <- them[qty == "Dcost"]
tmp[, cc := cumsum(value), by = variable]
ggplot(tmp, aes(acat, cc, col = variable, group = variable)) +
  geom_line() +
  ggtitle("Cost")


tmp <- them[qty == "Ddeaths"]
tmp[, cc := cumsum(value), by = variable]
ggplot(tmp, aes(acat, cc, col = variable, group = variable)) +
  geom_line() +
  ggtitle("Deaths")

## NOTE in each acat the increment relative to no HHCM
## --- new thinking on PT rollout on top of intervention
roll <- them[!acat %in% c("[0,5)", "[5,15)")]
roll <- roll[qty %in% c("cost", "lys")]
roll <- roll[variable != "none"]
roll <- dcast(roll, acat + variable ~ qty, value.var = "value")

ggplot(roll, aes(lys, cost, col = acat, shape = variable)) +
  geom_point() +
  theme_linedraw() +
  expand_limits(x = c(0, NA), y = c(0, NA))

## NOTE this version is incremental against ACF within each acat
## relative to ACF
rollw <- dcast(roll, acat ~ variable, value.var = c("cost", "lys"))
rollw[
  ,
  c("cost_TPT_test", "cost_TPT_notest") := .(
    cost_TPT_test - cost_ACF,
    cost_TPT_notest - cost_ACF
  )
]
rollw[
  ,
  c("lys_TPT_test", "lys_TPT_notest") := .(
    lys_TPT_test - lys_ACF,
    lys_TPT_notest - lys_ACF
  )
]
rollw[, c("cost_ACF", "lys_ACF") := NULL]
rollw <- melt(rollw, id = "acat")
rollw[, c("type", "tpt", "strategy") := tstrsplit(variable, split = "_")]
rollw <- dcast(rollw, acat + strategy ~ type, value.var = "value")

ggplot(rollw, aes(-lys, cost, col = acat, shape = strategy)) +
  geom_point() +
  theme_linedraw() +
  expand_limits(x = c(0, NA), y = c(0, NA))

## NOTE ICER of adding TPT on top of ACF, within each acat
rollw[, icer := 1e6 * cost / -lys]

## extra
rollw <- rbind(
  data.table(
    acat = rep("[0,15)", 2),
    strategy = c("notest", "test"),
    cost = rep(0, 2),
    lys = rep(0, 2),
    icer = rep(0, 2)
  ),
  rollw
)
rollw$acat <- factor(rollw$acat, levels = unique(rollw$acat), ordered = TRUE)

## cumulatives are of adding in acats for TPT on top of ACF, within each strategy
rollw[, rnk := rank(icer), by = strategy]
rollw[, ccost := cumsum(cost), by = strategy]
rollw[, clys := cumsum(lys), by = strategy]
rollw <- rollw[order(strategy, rnk)]
## for annotation
rollw[, ccost2 := c(0, rev(rev(ccost)[-1])), by = strategy]
rollw[, clys2 := c(0, rev(rev(clys)[-1])), by = strategy]
rollw[, ccost2 := (ccost2 + ccost) / 2]
rollw[, clys2 := (clys2 + clys) / 2]
rollw[icer == 0, icer := NA]
rollw[, ccost2 := ccost2 + ifelse(strategy == "notest", -1, +1)]
rollw[
  ,
  `PT strategy` := ifelse(strategy == "notest",
    "without TBI test",
    "with TBI test"
  )
]

## labels & positions
rollw[, icrtxt := ifelse(!is.na(icer), paste0("$", round(icer)), NA_character_)]
rollw[, hj := ifelse(strategy == "notest", 5e2, -5e3)]
rollw[strategy == "notest" & acat == "[65,Inf)", hj := -1.3e3]
rollw[, vj := ifelse(strategy == "notest", 0, -1)]


## expansion
ggplot(
  rollw,
  aes(
    x = -clys, y = ccost, col = acat,
    group = strategy, shape = `PT strategy`
  )
) +
  geom_path() +
  geom_point(size = 3) +
  geom_text_repel(
    aes(x = -clys, y = ccost,
        col = acat, label = acat),
    size = 3,
    fontface = "italic",
    show.legend = FALSE
  ) +
  scale_shape_discrete(solid = FALSE) +
  geom_text(aes(-clys2 + hj,
                ccost2 + vj,
                label = icrtxt),
    col = 1, vjust = 0, hjust = 0, fontface = "bold"
  ) +
  scale_x_continuous(label = comma) +
  xlab("DALYs averted") +
  ylab("Incremental costs (M US$)") +
  theme_classic() +
  guides(colour = guide_legend("Ages additionally\nreceiving PT")) +
  ggpubr::grids()


ggsave(file = gh("outdata/upload/expansion_global.png"), w = 7, h = 5)
ggsave(file = gh("outdata/upload/Figure3.pdf"), w = 7, h = 5)



## ------- CEA plane

## NOTE compared to no HHCM
## this has comparison: do nothing
tmp <- dcast(
  them[qty %in% c("Dcost", "Ddeaths")],
  acat + variable ~ qty,
  value.var = "value"
)
tmp <- tmp[variable != "none"]
tmp$variable <- factor(tmp$variable, ordered = FALSE)

ggplot(
  tmp,
  aes(-Ddeaths, Dcost, label = acat, col = variable, shape = variable)
) +
  geom_point() +
  geom_text_repel() +
  expand_limits(x = c(0, NA), y = c(0, NA)) +
  theme_classic() +
  ggpubr::grids()

## NOTEthis has comparison: TPT vs ACF only
tmp <- dcast(
  them[variable != "none" & qty %in% c("Dcost", "Ddeaths")],
  acat ~ qty + variable,
  value.var = "value"
)

ggplot(
  tmp,
  aes(
    -Ddeaths_TPT_notest + Ddeaths_ACF,
    Dcost_TPT_notest - Dcost_ACF,
    label = acat
  )
) +
  geom_point() +
  geom_text_repel() +
  expand_limits(x = c(0, NA), y = c(0, NA)) +
  theme_classic() +
  ggpubr::grids()

tmp <- dcast(
  them[variable != "none" & qty %in% c("Dcost", "Dlys")],
  acat ~ qty + variable,
  value.var = "value"
)


## NOTE this has comparison: TPT vs ACF only
## global CE
tmp[
  ,
  icer := (Dcost_TPT_notest - Dcost_ACF) / (Dlys_TPT_notest - Dlys_ACF)
]
tmp[, 1e6 * icer]


ggplot(
  tmp,
  aes(Dlys_TPT_notest - Dlys_ACF, Dcost_TPT_notest - Dcost_ACF, label = acat)
) +
  geom_point() +
  geom_text_repel() +
  expand_limits(
    x = c(0, 1.05 * tmp[, max(Dlys_TPT_notest - Dlys_ACF)]),
    y = c(0, 1.05 * tmp[, max(Dcost_TPT_notest - Dcost_ACF)])
  ) +
  theme_classic() +
  ggpubr::grids() +
  xlab("DALYs averted") +
  ylab("Cost (M USD$)") +
  scale_x_continuous(labels = comma, expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  geom_abline(data = tmp, aes(intercept = 0, slope = icer), lty = 3, col = 2)


ggsave(file = gh("outdata/upload/age_CE_global.png"), w = 7, h = 5)


## NOTE CE plane of TPT (no test) vs ACF, in each acat, by country
## 30 HCB list:
HEDR <- HED[iso3 %in% HBC[g.hbc == TRUE, iso3]]
tmp <- dcast(
  HEDR,
  iso3 + acat + gdp ~ intervention + `PT regimen`,
  value.var = c("cost", "lys")
)
tmp[, DC := `cost_TPT for eligible (w/o test)_Lfx` - `cost_HHCM, no TPT_None`]
tmp[, DL := `lys_TPT for eligible (w/o test)_Lfx` - `lys_HHCM, no TPT_None`]
tmp$iso3 <- factor(tmp$iso3, levels = sort(unique(tmp$iso3)), ordered = TRUE)
tmp$acat <- factor(tmp$acat, levels = agz, ordered = TRUE)

GP <- ggplot(tmp, aes(-DL, DC, label = acat, col = acat)) +
  geom_point() +
  geom_text_repel(size = 2) +
  geom_abline(aes(intercept = 0, slope = gdp), col = 2) +
  geom_abline(aes(intercept = 0, slope = gdp / 2), col = 2, lty = 2) +
  geom_abline(aes(intercept = 0, slope = gdp / 3), col = 2, lty = 3) +
  scale_y_continuous(label = comma, limits = c(0, NA)) +
  scale_x_continuous(label = comma, limits = c(0, NA)) +
  theme_linedraw() +
  theme(legend.position = "none") +
  xlab("DALYs averted") +
  ylab("Cost") +
  facet_wrap(~iso3, scales = "free")
GP

ggsave(GP, file = gh("outdata/upload/age_CE_30hbc.png"), w = 14, h = 7)


## exploration
tmp <- dcast(
  them[variable != "none" & qty %in% c("Ddeaths", "Dlys")],
  acat ~ qty + variable,
  value.var = "value"
)
tmp[, rat_ACF := -Dlys_ACF / Ddeaths_ACF]
tmp[, rat_TPT := -Dlys_ACF / Ddeaths_TPT_notest]
tmp <- melt(tmp[, .(acat, rat_ACF, rat_TPT)], id = "acat")

ggplot(tmp, aes(acat, value, fill = variable, group = variable)) +
  geom_bar(stat = "identity", position = "dodge")
## broadly as expected

## NOTE this whole section is as with the above expansion
## i.e. the ICERs are of adding TPT on top of ACF, within each acat, by country
## --------- expansion for countries
tmp <- dcast(
  HEDR,
  iso3 + acat + gdp ~ intervention + `PT regimen`,
  value.var = c("cost", "lys")
)

tmp <- tmp[!acat %in% c("[0,5)", "[5,15)")]

## relative to ACF
tmp[
  ,
  c("cost_TPT_test", "cost_TPT_notest") := .(
    `cost_TPT for eligible (w/ test)_Lfx` - `cost_HHCM, no TPT_None`,
    `cost_TPT for eligible (w/o test)_Lfx` - `cost_HHCM, no TPT_None`
  )
]
tmp[
  ,
  c("lys_TPT_test", "lys_TPT_notest") := .(
    `lys_TPT for eligible (w/ test)_Lfx` - `lys_HHCM, no TPT_None`,
    `lys_TPT for eligible (w/o test)_Lfx` - `lys_HHCM, no TPT_None`
  )
]

tmp <- melt(
  tmp[, .(
    iso3, acat, gdp,
    lys_TPT_test, lys_TPT_notest,
    cost_TPT_test, cost_TPT_notest
  )],
  id = c("iso3", "gdp", "acat")
)

tmp[, c("type", "tpt", "strategy") := tstrsplit(variable, split = "_")]
tmp <- dcast(tmp, iso3 + gdp + acat + strategy ~ type, value.var = "value")

ggplot(tmp, aes(-lys, cost, col = acat, shape = strategy)) +
  geom_point() +
  facet_wrap(~iso3, scales = "free") +
  theme_linedraw() +
  expand_limits(x = c(0, NA), y = c(0, NA))

tmp[, icer := 1e6 * cost / -lys]

xtra <- data.table(
  acat = rep("[0,15)", 2),
  strategy = c("notest", "test"),
  cost = rep(0, 2),
  lys = rep(0, 2),
  icer = rep(0, 2)
)
xtra[, k := 1]

tmp[, k := 1]
xtra <- merge(unique(tmp[, .(iso3, k, gdp)]), xtra,
  by = "k", allow.cartesian = TRUE
)
tmp <- rbind(xtra, tmp)
tmp$acat <- factor(tmp$acat, levels = unique(tmp$acat), ordered = TRUE)


tmp[, rnk := rank(icer), by = .(iso3, strategy)]
tmp[, ccost := cumsum(cost), by = .(iso3, strategy)]
tmp[, clys := cumsum(lys), by = .(iso3, strategy)]
tmp <- tmp[order(iso3,strategy, rnk)]
tmp[, ccost2 := c(0, rev(rev(ccost)[-1])), by = .(iso3, strategy)]
tmp[, clys2 := c(0, rev(rev(clys)[-1])), by = .(iso3, strategy)]
tmp[, ccost2 := (ccost2 + ccost) / 2]
tmp[, clys2 := (clys2 + clys) / 2]
tmp[icer == 0, icer := NA]
tmp[, `CE @ GDP/3` := ifelse(icer / 1e6 < gdp / 3, "yes", "no")]
tmp[, `CE @ GDP/2` := ifelse(icer / 1e6 < gdp / 2, "yes", "no")]
tmp[, `CE @ GDP` := ifelse(icer / 1e6 < gdp / 1, "yes", "no")]
tmp

tmp[iso3 == "PNG"]


## cuts
cutkey <- tmp[,
  .(
    mark3 = as.integer(min(which(`CE @ GDP/3` == "no"))),
    mark2 = as.integer(min(which(`CE @ GDP/2` == "no"))),
    mark1 = as.integer(min(which(`CE @ GDP` == "no")))
  ),
  by = .(iso3, strategy)
]
cut3 <- merge(
  cutkey[!is.na(mark3), .(iso3, strategy, rnk = mark3, acat = NA)],
  tmp[, .(iso3, strategy, rnk, clys2, ccost2, gdp)],
  by = c("iso3", "strategy", "rnk"),
  all.x = TRUE, all.y = FALSE
)
cut2 <- merge(
  cutkey[!is.na(mark3), .(iso3, strategy, rnk = mark2, acat = NA)],
  tmp[, .(iso3, strategy, rnk, clys2, ccost2, gdp)],
  by = c("iso3", "strategy", "rnk"),
  all.x = TRUE, all.y = FALSE
)
cut1 <- merge(
  cutkey[!is.na(mark3), .(iso3, strategy, rnk = mark1, acat = NA)],
  tmp[, .(iso3, strategy, rnk, clys2, ccost2, gdp)],
  by = c("iso3", "strategy", "rnk"),
  all.x = TRUE, all.y = FALSE
)


## create plot
ggplot(
  tmp, ## [iso3 == "CHN"],
  aes(
    x = -clys, y = ccost,
    col = acat, group = strategy, shape = strategy, label = acat
  )
) +
  geom_point() +
  geom_path() +
  geom_point(
    data = cut3,
    aes(x = -clys2, y = ccost2),
    pch = "\\", size = 3, stroke = 5, col = 2
  ) +
  geom_point(
    data = cut2,
    aes(x = -clys2, y = ccost2),
    pch = "\\", size = 3, stroke = 5, col = 2, alpha=0.75
  ) +
  geom_point(
    data = cut1,
    aes(x = -clys2, y = ccost2),
    pch = "\\", size = 3, stroke = 5, col = 2, alpha=0.5
  ) +
  geom_text_repel(size = 2) +
  facet_wrap(~iso3, scales = "free") +
  scale_y_continuous(label = comma, limits = c(0, NA)) +
  scale_x_continuous(label = comma, limits = c(0, NA)) +
  xlab("DALYs averted") +
  ylab("Incremental costs (US$)") +
  theme_linedraw() +
  guides(colour = guide_legend("Age"))

ggsave(file = gh("outdata/upload/expansion_HBC.png"), w = 18, h = 10)

## counts CE
length(unique(tmp$iso3))
txto_HBC30 <- tmp[acat != "[0,15)",
  .(
    ce_1_o_3 = sum(`CE @ GDP/3` == "yes"),
    ce_1_o_2 = sum(`CE @ GDP/2` == "yes"),
    ce_1_o_1 = sum(`CE @ GDP` == "yes")
  ),
  by = .(acat, strategy)
]

fwrite(txto_HBC30, file = gh("outdata/upload/txto_HBC30.csv"))


## ===== map version of figure
library(sf)
library(wbmapdata) ## https://github.com/petedodd/wbmapdata

## NOTE these are relative to no HHCM within age group

## ---- loop
clz <- c(
  "Cost-saving" = "#1B7837FF",
  "<30%" = "#007FFFFF",
  "30-50%" = "#4CC3FFFF",
  "50-100%" = "#99EDFFFF",
  "100-300%" = "#CCFFFFFF",
  "300-500%" = "#FFEE99FF",
  ">500%" = "#FF7F00FF"
)
agzr <- agz[-c(1, 2)]
count_tab <- list()
for (a in seq_along(agzr)) {
  ## prepare data
  mpd1 <- HED[
    intervention == "TPT for eligible (w/o test)" &
      `PT regimen` == "Lfx"
  ]
  mpd2 <- HED[
    intervention == "HHCM, no TPT" &
      `PT regimen` == "None"
  ]

  ## restrict to ages
  cat("Including up to age group:", agzr[a], "\n")
  okacat <- agzr[1:a]
  mpd1 <- mpd1[acat %in% okacat]
  mpd2 <- mpd2[acat %in% okacat]

  ## sum and merge
  mpd1 <- mpd1[,
    .(
      cost1 = sum(cost), cost10 = sum(cost0),
      lys1 = sum(lys), lys10 = sum(lys0),
      gpd = unique(gdp)
    ),
    by = iso3
  ]
  mpd2 <- mpd2[,
    .(
      cost2 = sum(cost), cost20 = sum(cost0),
      lys2 = sum(lys), lys20 = sum(lys0),
      gpd = unique(gdp)
    ),
    by = iso3
  ]
  mpd <- merge(mpd1, mpd2, by = c("iso3", "gpd"), all = TRUE)

  ## CE of adding TPT on top of ACF, average 15-45, by country
  mpd[, cpda := (cost1 - cost2) / (lys2 - lys1 + 1e-9)]
  mpd[, cpda_over_gdp := 100 * cpda / gpd]

  ## using forcats to order by cpda_over_gdp
  ggplot(mpd, aes(
    forcats::fct_reorder(iso3, cpda_over_gdp),
    cpda_over_gdp
  )) +
    geom_point() +
    coord_flip() +
    geom_hline(yintercept = 0, lty = 2, col = "red") +
    theme_minimal()

  ## do as categorical colors
  ## use cost saving as darkest etc
  mpd[, cpda_cat := cut(
    cpda_over_gdp,
    breaks = c(-Inf, 0, 25, 50, 100, 250, 500, Inf),
    labels = c(
      "Cost-saving",
      "<30%",
      "30-50%",
      "50-100%",
      "100-300%",
      "300-500%",
      ">500%"
    )
  )]

  tmpc <- mpd[, table(cpda_cat)]
  tmpc <- as.data.table(tmpc)
  tmpc[, acat := agzr[a]]
  count_tab[[a]] <- tmpc

  ## merge in
  mpdata <- sp::merge(mpd, world, by = "iso3", all.y = TRUE)

  ## convert & add mid-coords
  mp <- st_as_sf(mpdata)

  ## choose a projection
  mpt <- st_transform(mp, 4326)

  ##  version without points
  p <- ggplot(data = mpt) +
    geom_sf(aes(fill = cpda_cat)) +
    scale_fill_manual(
      name = "ICER / pcGDP (%)",
      values = clz,
      na.value = "grey"
    ) +
    theme_minimal() +
    theme(
      legend.position = "right",
      legend.title = element_text(hjust = 0.5),
      axis.text.x = element_blank(),
      axis.text.y = element_blank(),
      legend.key.width = unit(2, "lines"),
      legend.key.height = unit(1, "lines")
    )
  p

  ## save out
  ggsave(p,
    file = gh("outdata/map_ICER_{agzr[a]}.png"),
    w = 12, h = 10
  )

  if (a == 3) {
    ggsave(p,
      file = gh("outdata/upload/Figure4.pdf"),
      w = 12, h = 10
    )
  }
} # end map loop

count_tab <- rbindlist(count_tab)
tot <- count_tab[acat == agzr[1], sum(N)]
count_tab[, pc := round(1e2 * N / tot, 1)]
count_tab <- dcast(count_tab, cpda_cat ~ acat, value.var = c("N", "pc"))
count_tab$cpda_cat <- factor(
  count_tab$cpda_cat,
  levels = names(clz),
  ordered = TRUE
)
setkey(count_tab, cpda_cat)
nmz <- c(outer(c("N_", "pc_"), agzr, paste0))
nmz <- c("cpda_cat", nmz)
setcolorder(count_tab, nmz)
names(count_tab)[1] <- "ICER / pcGDP (%)"
names(count_tab) <- gsub("N_", "N, ", names(count_tab))
names(count_tab) <- gsub("pc_", "%, ", names(count_tab))

fwrite(count_tab, file = gh("outdata/upload/txto_map_ICER_counts.csv"))


## === cumulative RS/RR outcomes
names(table_outcomes_cum)
cum_outcome_inc <- table_outcomes_cum[ 
  rtype == "incremental", .(
    inctb  = cumsum(inctb),
    rsinctb  = cumsum(rsinctb),
    rrinctb  = cumsum(rrinctb),
    incdeaths  = cumsum(incdeaths),
    prevdeaths  = cumsum(prevdeaths)
  ),
  by = .(repn, intervention)
]
cum_outcome_inc[, acat := rep(agz, nrow(cum_outcome_inc) / length(agz))]
cum_outcome_inc$acat <- factor(cum_outcome_inc$acat, levels = agz, ordered = TRUE)

## summarize
cum_outcome_incs <- cum_outcome_inc[, .(
  inctb_m = mean(inctb), inctb_l = lo(inctb), inctb_h = hi(inctb),
  rsinctb_m = mean(rsinctb), rsinctb_l = lo(rsinctb), rsinctb_h = hi(rsinctb),
  rrinctb_m = mean(rrinctb), rrinctb_l = lo(rrinctb), rrinctb_h = hi(rrinctb),
  incdeaths_m = mean(incdeaths),
  incdeaths_l = lo(incdeaths), incdeaths_h = hi(incdeaths),
  prevdeaths_m = mean(prevdeaths),
  prevdeaths_l = lo(prevdeaths), prevdeaths_h = hi(prevdeaths)
),
by = .(intervention, acat)
]
cum_outcome_incs$acat <- factor(cum_outcome_incs$acat, levels = agz, ordered = TRUE)
cum_outcome_incs[intervention == "TPT for eligible (w/o test)"]


## make into table
tmp <- melt(cum_outcome_incs,
            id.vars = c("intervention", "acat")
)
tmp[, c("metric", "stat") := tstrsplit(variable, "_", fixed = TRUE)]
tmp <- dcast(tmp, intervention + acat + metric ~ stat, value.var = "value")
tmp[, txt := paste0(see(m), " (", see(l), " to ", see(h), ")")]
TRR <- dcast(tmp, intervention + acat ~ metric, value.var = "txt")

nmz <- intersect(vkey$variable, names(TRR))
nmz2 <- vkey$varname[match(nmz, vkey$variable)]
nmz <- c("intervention", "acat", nmz)
nmz2 <- c("Intervention", "Age", nmz2)

setcolorder(TRR, nmz)
setnames(TRR, nmz2)