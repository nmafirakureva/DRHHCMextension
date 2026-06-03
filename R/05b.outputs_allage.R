## this is looping over ages
library(here)
library(data.table)

source(here("R/utils/packages_and_commonfuns.R"))

## age categories
agz <- c(
  "[0,5)",
  "[5,15)",
  "[15,25)",
  "[25,35)",
  "[35,45)",
  "[45,55)",
  "[55,65)",
  "[65,Inf)"
)

## key for variable names
vkey <- data.table(
  variable = c(
    "hhc", "ptc", "rratt", "rsatt", "cost",
    "AEs", "SAEs",
    "inctb", "incdeaths", "prevdeaths", "deaths", "lys"
  ),
  varname = c(
    "Household contacts", "PT courses", "RR-ATT", "RS-ATT", "Cost",
    "Adverse Events", "Serious Adverse Events",
    "Incident TB episodes", "Incident TB deaths",
    "Prevalent TB deaths", "Total TB deaths", "DALYs"
  )
)


## read in
PSA <- list()
for (ag in agz) {
  load(here(glue("tmpdata/psa_{ag}.Rdata")))
  PSA[[ag]] <- psa
}
PSA <- rbindlist(PSA)
PSA[, `PT regimen` := NULL]
PSA$acat <- factor(PSA$acat, levels = agz, ordered = TRUE)

## === cumulative resources
PSA <- PSA[order(intervention, repn, acat)]

cum_resource <- PSA[
  g_whoregion == "Global", .(
    hhc = cumsum(Dhhc),
    ptc = cumsum(Dptc),
    rsatt = cumsum(Drsatt),
    rratt = cumsum(Drratt),
    cost = cumsum(Dcost)
  ),
  by = .(repn, intervention)
]
cum_resource[, acat := rep(agz, nrow(cum_resource) / length(agz))]
cum_resource$acat <- factor(cum_resource$acat, levels = agz, ordered = TRUE)

## summarize
cum_resources <- cum_resource[, .(
  hhc_m = mean(hhc), hhc_l = lo(hhc), hhc_h = hi(hhc),
  ptc_m = mean(ptc), ptc_l = lo(ptc), ptc_h = hi(ptc),
  rsatt_m = mean(rsatt), rsatt_l = lo(rsatt), rsatt_h = hi(rsatt),
  rratt_m = mean(rratt), rratt_l = lo(rratt), rratt_h = hi(rratt),
  cost_m = mean(cost), cost_l = lo(cost), cost_h = hi(cost)
),
by = .(intervention, acat)
]
cum_resources$acat <- factor(cum_resources$acat, levels = agz, ordered = TRUE)
cum_resources[intervention == "HHCM, no PT"]

## CHECK
ggplot(cum_resources,
       aes(x = acat, y = cost_m, group = intervention, color = intervention)) +
  geom_line() +
  theme_bw() +
  labs(x = "Age category",
       y = "Cumulative cost",
       title = "Cumulative cost by age category and intervention") +
  theme(legend.position = "bottom")

## make into table
tmp <- melt(cum_resources,
  id.vars = c("intervention", "acat")
)
tmp[, c("metric", "stat") := tstrsplit(variable, "_", fixed = TRUE)]
tmp <- dcast(tmp, intervention + acat + metric ~ stat, value.var = "value")
tmp[, txt := paste0(see(m), " (", see(l), " to ", see(h), ")")]
TOR <- dcast(tmp, intervention + acat ~ metric, value.var = "txt")

nmz <- intersect(vkey$variable, names(TOR))
nmz2 <- vkey$varname[match(nmz, vkey$variable)]
nmz <- c("intervention", "acat", nmz)
nmz2 <- c("intervention", "acat", nmz2)

setcolorder(TOR, nmz)
setnames(TOR, nmz2)

fwrite(TOR, file = gh("outdata/upload/age_inc_resources_cumulative.csv"))


## === cumulative outcomes
cum_outcome <- PSA[
  g_whoregion == "Global", .(
      inctb  = cumsum(Dinctb),
      incdeaths  = cumsum(Dincdeaths),
      prevdeaths  = cumsum(Dprevdeaths),
      AEs  = cumsum(DAEs),
      SAEs  = cumsum(DSAEs),
      lys  = cumsum(Dlys)
  ),
  by = .(repn, intervention)
]
cum_outcome[, acat := rep(agz, nrow(cum_outcome) / length(agz))]
cum_outcome$acat <- factor(cum_outcome$acat, levels = agz, ordered = TRUE)

## summarize
cum_outcomes <- cum_outcome[, .(
  inctb_m = mean(inctb), inctb_l = lo(inctb), inctb_h = hi(inctb),
  incdeaths_m = mean(incdeaths),
  incdeaths_l = lo(incdeaths), incdeaths_h = hi(incdeaths),
  prevdeaths_m = mean(prevdeaths),
  prevdeaths_l = lo(prevdeaths), prevdeaths_h = hi(prevdeaths),
  AEs_m = mean(AEs), AEs_l = lo(AEs), AEs_h = hi(AEs),
  SAEs_m = mean(SAEs), SAEs_l = lo(SAEs), SAEs_h = hi(SAEs),
  lys_m = mean(lys), lys_l = lo(lys), lys_h = hi(lys)
),
by = .(intervention, acat)
]
cum_outcomes$acat <- factor(cum_outcomes$acat, levels = agz, ordered = TRUE)
cum_outcomes[intervention == "HHCM, no PT"]

## CHECK
ggplot(cum_outcomes,
       aes(x = acat, y = lys_m, group = intervention, color = intervention)) +
  geom_line() +
  theme_bw() +
  labs(x = "Age category",
       y = "Cumulative cost",
       title = "Cumulative cost by age category and intervention") +
  theme(legend.position = "bottom")

## make into table
tmp <- melt(cum_outcomes,
  id.vars = c("intervention", "acat")
)
tmp[, c("metric", "stat") := tstrsplit(variable, "_", fixed = TRUE)]
tmp <- dcast(tmp, intervention + acat + metric ~ stat, value.var = "value")
tmp[, txt := paste0(see(m), " (", see(l), " to ", see(h), ")")]
TRR <- dcast(tmp, intervention + acat ~ metric, value.var = "txt")

nmz <- intersect(vkey$variable, names(TRR))
nmz2 <- vkey$varname[match(nmz, vkey$variable)]
nmz <- c("intervention", "acat", nmz)
nmz2 <- c("intervention", "acat", nmz2)

setcolorder(TRR, nmz)
setnames(TRR, nmz2)

fwrite(TRR, file = gh("outdata/upload/age_inc_outcomes_cumulative.csv"))

## === regional all-age combo

keepcols <- setdiff(
  names(PSA),
  c("repn", "intervention", "g_whoregion", "acat")
)

allage <- PSA[,
  lapply(.SD, sum),
  by = .(repn, intervention, g_whoregion),
  .SDcols = keepcols
]
allage <- melt(allage,
  id.vars = c("repn", "intervention", "g_whoregion")
)

## --- for pc diff
allagepc <- allage[intervention != "HHCM, no PT"]
allagepc <- dcast(allagepc,
  repn + g_whoregion + variable ~ intervention,
  value.var = "value"
)[, pc := 100 * `TPT for eligible (w/ test)` / `TPT for eligible (w/o test)`]
allagepc <- allagepc[,
  .(m = mean(pc), l = lo(pc), h = hi(pc)),
  by = .(g_whoregion, variable)
]
allagepc[, pc := paste0(see(m), " (", see(l), " to ", see(h), ")")]
allagepc[
  ,
  metric := fifelse(substr(variable, 1, 1) == "D", "incremental", "total")
]
allagepc[, variable := gsub("^D", "", variable)]
allagepc <- merge(
  allagepc,
  vkey,
  by = "variable",
  all.x = TRUE
)
allagepc <- dcast(allagepc,
  g_whoregion + metric ~ varname,
  value.var = "pc"
)
setcolorder(allagepc, vkey$varname)

## NOTE Household contacts and Prevalent TB deaths are unaffected
allagepc[, c("Household contacts", "Prevalent TB deaths") := NULL]

fwrite(allagepc,
  file = gh("outdata/upload/all_age_regional_ptpc.csv")
)

## --- summaries
allages <- allage[,
  .(m = mean(value), l = lo(value), h = hi(value)),
  by = .(intervention, g_whoregion, variable)
]
allages[, txt := paste0(see(m), " (", see(l), " to ", see(h), ")")]
## if first letter of variable is D, then it's incremental
allages[
  ,
  metric := fifelse(substr(variable, 1, 1) == "D", "incremental", "total")
]
allages[,variable := gsub("^D", "", variable)]
allages <- dcast(allages,
  intervention + g_whoregion + variable ~ metric,
  value.var = "txt"
)

allages <- merge(allages,
  vkey,
  by.x = "variable",
  by.y = "variable",
  all.x = TRUE
)

allages$varname <- factor(allages$varname,
  levels = vkey$varname, ordered = TRUE
)
allages$g_whoregion <- factor(allages$g_whoregion,
  levels = c("AFR", "AMR", "EMR", "EUR", "SEA", "WPR", "Global"),
  ordered = TRUE
)
allages$intervention <- factor(allages$intervention,
  levels = c(
    "HHCM, no PT",
    "TPT for eligible (w/ test)",
    "TPT for eligible (w/o test)"
  ),
  ordered = TRUE
)

## two separate:
tmp_total <- dcast(
  allages[, .(g_whoregion, intervention, varname, total)],
  g_whoregion + intervention ~ varname,
  value.var = "total"
)

tmp_incremental <- dcast(
  allages[, .(g_whoregion, intervention, varname, incremental)],
  g_whoregion + intervention ~ varname,
  value.var = "incremental"
)

## save out
fwrite(tmp_total,
  file = gh("outdata/upload/all_age_regional_total.csv")
)
fwrite(tmp_incremental,
  file = gh("outdata/upload/all_age_regional_incremental.csv")
)


## --- reg totals pc
pc_total <- allage[
  intervention != "HHCM, no PT" &
    variable %in% c("Dcost", "Dlys")
]
pc_total <- dcast(pc_total,
  repn + intervention + variable ~ g_whoregion,
  value.var = "value"
)
pc_total[,
  c("AFR", "AMR", "EMR", "EUR", "SEA", "WPR") :=
    lapply(.SD, function(x) 100 * x / `Global`),
  .SDcols = c("AFR", "AMR", "EMR", "EUR", "SEA", "WPR")
]
pc_total[, quantity := fifelse(variable == "Dcost", "Cost", "DALYs")]
pc_total[, c("Global","variable") := NULL]
pc_total <- melt(pc_total, id.vars = c("repn", "intervention", "quantity"))
pc_total <- pc_total[,
  .(m = mean(value), l = lo(value), h = hi(value)),
  by = .(intervention, quantity, variable)
]
pc_total[, txt := paste0(see(m), " (", see(l), " to ", see(h), ")")]
pc_total[, c("m", "l", "h") := NULL]
pc_total <- dcast(pc_total,
  intervention + variable ~ quantity,
  value.var = "txt"
)
pc_total <- pc_total[order(intervention, variable)]
names(pc_total)[names(pc_total) == "variable"] <- "Region"

fwrite(pc_total,
  file = gh("outdata/upload/all_age_regional_pc_total.csv")
)

## --- ICERs
ICER <- PSA[
  intervention != "HHCM, no PT",
  .(repn, g_whoregion, acat, intervention, Dcost, Dlys)
]
ICER <- ICER[
  , .(icer = see(-mean(Dcost) / mean(Dlys))),
  by = .(g_whoregion, acat, intervention)
]

ICER <- dcast(ICER, intervention + g_whoregion ~ acat, value.var = "icer")
names(ICER)[names(ICER) == "g_whoregion"] <- "Region"

fwrite(ICER, file = gh("outdata/upload/icers_v_nohhcm_by_ageregion.csv"))
