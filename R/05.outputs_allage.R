## this is looping over ages
library(here)
library(data.table)

source(here("R/utils/packages_and_commonfuns.R"))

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


## read in
PSA <- list()
for (ag in agz) {
  load(here(glue("tmpdata/psa_{ag}.Rdata")))
  PSA[[ag]] <- psa
}
PSA <- rbindlist(PSA)
PSA[, `PT regimen` := NULL]
PSA$acat <- factor(PSA$acat, levels = agz, ordered = TRUE)

## cumulative resources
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
  hh_m = mean(hhc), hh_l = lo(hhc), hh_h = hi(hhc),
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
tmp[, txt := paste0(see(m), " (", see(l), " - ", see(h), ")")]
TOR <- dcast(tmp, intervention + acat ~ metric, value.var = "txt")

fwrite(TOR, file = gh("outdata/upload/age_inc_outcomes_resources.csv"))


## cumulative outcomes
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
tmp[, txt := paste0(see(m), " (", see(l), " - ", see(h), ")")]
TRR <- dcast(tmp, intervention + acat ~ metric, value.var = "txt")

fwrite(TRR, file = gh("outdata/upload/age_inc_outcomes_cumulative.csv"))


## TODO check lys are actually DALYs
## TODO better column names
## TODO regional global all-age combo
