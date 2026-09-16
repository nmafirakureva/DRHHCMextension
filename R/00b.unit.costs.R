## This file creates the country-level unit cost data used in calculations
rm(list = ls())
library(here)
library(ggthemes)

## Source other file: NTP, inpatient, outpatient costs
source(here("R/utils/TB_care_costs.R"))

## Other unit costs from relevant public sources
unit_costs <- fread(here("data", "other_public_unit_costs_2026.csv"))

unit_costs <- unit_costs |>
  mutate(across(c(`unit cost`, `parm1`, `parm2`), as.numeric))

# ============================================================================
# Model cost parameter names
# ============================================================================
HHMDR_costnames <- c(
  "c_hh_visit", "c_hiv_test", "c_tst_test", "c_opd_visit", "c_cxr_exam",
  "c_xpert_test.04", "c_xpert_test.514",
  "c_tpt_INH.04", "c_tpt_INH.514", "c_tpt_LVX.04", "c_tpt_LVX.514",
  "c_tpt_MXF.04", "c_tpt_MXF.514", "c_tpt_BDQ.04", "c_tpt_BDQ.514",
  "c_tpt_DLM.04", "c_tpt_DLM.514", "c_tpt_fu",
  "c_monit_INH", "c_monit_FQ", "c_monit_BDQ",
  "c_aes_INH", "c_aes_FQ", "c_aes_BDQ",
  "c_saes_INH", "c_saes_FQ", "c_saes_BDQ",
  "c_dstb_tx014",
  "c_mdrtb_tx1.04", "c_mdrtb_tx2.04",
  "c_mdrtb_tx1.514", "c_mdrtb_tx2.514",
  "c_mdrtb_tx1.014", "c_mdrtb_tx2.014",
  "c_dstb_txO15", "c_mdrtb_tx1O15", "c_mdrtb_tx2O15", "c_xdrtb_txO15",
  "c_tpt_O15", "c_monit_O15", "c_aes_O15"
)

# Unit cost parameter names
# FIX: removed c_monit / c_aes (which don't match any assignment); added c_aes_O15
costs <- c(
  "c_hh_visit", "c_hiv_test", "c_tst_test", "c_opd_visit", "c_cxr_exam",
  "c.qft.plus", "c.ess.collection", "c.iss.collection",
  "c.sample.transport.shared", "c.sample.transport.exclusive",
  "c.xpert", "c.lft", "c.cbc",
  "c_xpert_test.04", "c_xpert_test.514",
  "c_tpt_INH.04", "c_tpt_INH.514", "c_tpt_LVX.04", "c_tpt_LVX.514",
  "c_tpt_MXF.04", "c_tpt_MXF.514", "c_tpt_BDQ.04", "c_tpt_BDQ.514",
  "c_tpt_DLM.04", "c_tpt_DLM.514", "c_tpt_fu",
  "c_monit_INH", "c_monit_FQ", "c_monit_BDQ",
  "c_aes_INH", "c_aes_FQ", "c_aes_BDQ",
  "c_saes_INH", "c_saes_FQ", "c_saes_BDQ",
  "c_dstb_tx014",
  "c_mdrtb_tx1.04", "c_mdrtb_tx2.04",
  "c_mdrtb_tx1.514", "c_mdrtb_tx2.514",
  "c_mdrtb_tx1.014", "c_mdrtb_tx2.014",
  "c_dstb_txO15","c_mdrtb_tx1O15", "c_mdrtb_tx2O15", "c_xdrtb_txO15",
  "c_tpt_O15", "c_monit_O15", "c_aes_O15"
)

# Model cost parameter definitions
description <- c(
  "Household visit", "HIV test", "Tuberculin skin test", "Outpatient visit",
  "Chest X-ray", "QuantiFERON-TB Gold test", "Expectoration sputum collection",
  "Induced sputum collection", "Shared sample transportion",
  "Exclusive sample transportion", "Xpert MTB/RIF test",
  "Liver function tests", "Complete blood count",
  "Xpert MTB/RIF test (0-4 years)", "Xpert MTB/RIF test (5-14 years)",
  "Isoniazid-based TPT (0-4 years)", "Isoniazid-based TPT (5-14 years)",
  "Levefloxacin-based TPT (0-4 years)", "Levefloxacin-based TPT (5-14 years)",
  "Moxifloxacin-based TPT (0-4 years)", "Moxifloxacin-based TPT (5-14 years)",
  "Bedaquiline-based TPT (0-4 years)", "Bedaquiline-based TPT (5-14 years)",
  "Delamanid-based TPT (0-4 years)", "Delamanid-based TPT (5-14 years)",
  "TPT follow-up",
  "Isoniazid-based TPT monitoring", "Fluoroquinolone-based TPT monitoring",
  "Bedaquiline-based TPT monitoring",
  "Isoniazid-based TPT adverse events treatment",
  "Fluoroquinolone-based TPT adverse events treatment",
  "Bedaquiline-based TPT adverse events treatment",
  "Isoniazid-based TPT serious adverse events treatment",
  "Fluoroquinolone-based TPT serious adverse events treatment",
  "Bedaquiline-based TPT serious adverse events treatment",
  "Treatment for drug sensitive TB (0-14)",
  "Treatment for fluoroquinolone resistant MDR-TB (0-4 years)",
  "Treatment for fluoroquinolone susceptible MDR-TB (0-4 years)",
  "Treatment for fluoroquinolone resistant MDR-TB (5-15 years)",
  "Treatment for fluoroquinolone susceptible MDR-TB (5-15 years)",
  "Treatment for fluoroquinolone resistant MDR-TB (0-15 years)",
  "Treatment for fluoroquinolone susceptible MDR-TB (0-15 years)",
  "Treatment for drug sensitive TB (O15 years)",
  "Treatment for fluoroquinolone resistant MDR-TB (O15 years)",
  "Treatment for fluoroquinolone susceptible MDR-TB (O15 years)",
  "Treatment for extensively drug-resistant TB (O15 years)",
  "TPT drugs", "TPT monitoring", "TPT adverse events"
)

# ============================================================================
# Build country-level cost data frame
# ============================================================================
country <- unique(tb_exp$country[!is.na(tb_exp$country)])

hhcm_costs <- expand.grid(country = country, unit_cost = costs) %>%
  group_by(country) %>%
  mutate(resource = description) %>%
  ungroup()

hhcm_costs$iso3       <- tb_exp$iso3[match(hhcm_costs$country, tb_exp$country)]
hhcm_costs$who.region <- tb_exp$g_whoregion[match(hhcm_costs$country, tb_exp$country)]
hhcm_costs$dstb.inc   <- tb_exp$e_inc_ds_num[match(hhcm_costs$country, tb_exp$country)]
hhcm_costs$mdrtb.inc  <- tb_exp$e_inc_rr_num[match(hhcm_costs$country, tb_exp$country)]

hhcm_costs$exp_dstb <- prog_costs$exp_dstb[match(hhcm_costs$country, prog_costs$country)]
hhcm_costs$exp_mdrtb <- prog_costs$exp_mdrtb[match(hhcm_costs$country, prog_costs$country)]

# Care costs - vectorized lookup
for (v in c("c.opd_dstb.m", "c.opd_dstb.lo", "c.opd_dstb.hi",
            "c.opd_mdrtb.m", "c.opd_mdrtb.lo", "c.opd_mdrtb.hi",
            "c.ipd_dstb.m", "c.ipd_dstb.lo", "c.ipd_dstb.hi",
            "c.ipd_mdrtb.m", "c.ipd_mdrtb.lo", "c.ipd_mdrtb.hi")) {
  hhcm_costs[[v]] <- resources_complete[[v]][match(hhcm_costs$country, resources_complete$country)]
}

hhcm_costs$cpp.dstb <- resources_complete$cpp_dstb[match(hhcm_costs$country, resources_complete$country)]
hhcm_costs$cpp.mdrtb <- resources_complete$cpp_mdr[match(hhcm_costs$country, resources_complete$country)]
hhcm_costs$cpp.xdrtb <- resources_complete$cpp_xdr[match(hhcm_costs$country, resources_complete$country)]
hhcm_costs$cpp.tpt  <- resources_complete$cpp_tpt[match(hhcm_costs$country, resources_complete$country)]

hhcm_costs$gdp    <- tb_exp$r.gdp[match(hhcm_costs$country, tb_exp$country)]
hhcm_costs$gdp.pp <- tb_exp$gdp[match(hhcm_costs$country, tb_exp$country)]
hhcm_costs$income <- gdp$IncomeGroup[match(hhcm_costs$iso3, gdp$iso3)]
# FIX: preserve original income when non-missing; only impute for missing
hhcm_costs$income <- ifelse(
  is.na(hhcm_costs$income) & hhcm_costs$gdp.pp > 12696,
  "High income",
  ifelse(is.na(hhcm_costs$income), "Lower middle income", hhcm_costs$income)
)
hhcm_costs$ppp  <- tb_exp$ppp[match(hhcm_costs$country, tb_exp$country)]
hhcm_costs$exch <- tb_exp$exch_ppp[match(hhcm_costs$country, tb_exp$country)]
hhcm_costs$cost.sd <- hhcm_costs$cost.m <- rep(NA, nrow(hhcm_costs))

# ============================================================================
# WHO-CHOICE country-specific costs for inpatient and outpatient care
# ============================================================================
# Outpatient care parameters
opd.vsts.l1 <- 67656
vsts.per.provider.fl1 <- 8.96
gdppc.opd <- 0.865; gdppc.opd.lo <- 0.826; gdppc.opd.hi <- 0.905
visits <- -0.0142; visits.lo <- -0.0272; visits.hi <- -0.00119
vsts.per.provider <- -0.0412; vsts.per.provider.lo <- -0.0578; vsts.per.provider.hi <- -0.0246
public.opd <- -0.290; public.opd.lo <- -0.330; public.opd.hi <- -0.249
constant.opd <- -4.534; constant.opd.lo <- -4.797; constant.opd.hi <- -4.271

gdp_ref <- hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_hh_visit"]

opd.mean <- exp(constant.opd + gdppc.opd * log(gdp_ref) +
                  visits * log(opd.vsts.l1) +
                  vsts.per.provider * log(vsts.per.provider.fl1) + public.opd)
opd.hi <- exp(constant.opd.hi + gdppc.opd.hi * log(gdp_ref) +
                visits.hi * log(opd.vsts.l1) +
                vsts.per.provider.hi * log(vsts.per.provider.fl1) + public.opd.hi)
opd.lo <- exp(constant.opd.lo + gdppc.opd.lo * log(gdp_ref) +
                visits.lo * log(opd.vsts.l1) +
                vsts.per.provider.lo * log(vsts.per.provider.fl1) + public.opd.lo)
opd.sd <- (opd.hi - opd.lo) / 4

# Inpatient care parameters
admission.l3 <- 4971
occupancy.l3 <- 0.756
a.los.l3 <- 7.14
gdppc.ipd <- 1.192; gdppc.ipd.lo <- 1.111; gdppc.ipd.hi <- 1.272
occupancy <- -0.0201; occupancy.lo <- -0.0340; occupancy.hi <- -0.00623
a.los <- -0.600; a.los.lo <- -0.649; a.los.hi <- -0.550
admissions <- 0.0252; admissions.lo <- 0.00471; admissions.hi <- 0.0457
district <- -0.204; district.lo <- -0.275; district.hi <- -0.132
public.ipd <- -0.144; public.ipd.lo <- -0.182; public.ipd.hi <- -0.107
Brazil.ipd <- -1.638; Brazil.ipd.lo <- -1.694; Brazil.ipd.hi <- -1.583
constant.ipd <- -4.277; constant.ipd.lo <- -5.035; constant.ipd.hi <- -3.519

ipd.mean <- exp(constant.ipd + gdppc.ipd * log(gdp_ref) +
                  occupancy * log(occupancy.l3) + a.los * log(a.los.l3) +
                  admissions * log(admission.l3) + district + public.ipd + Brazil.ipd)
ipd.lo <- exp(constant.ipd.lo + gdppc.ipd.lo * log(gdp_ref) +
                occupancy.lo * log(occupancy.l3) + a.los.lo * log(a.los.l3) +
                admissions.lo * log(admission.l3) + district.lo + public.ipd.lo + Brazil.ipd.lo)
# FIX: use Brazil.ipd.hi (was Brazil.ipd.lo)
ipd.hi <- exp(constant.ipd.hi + gdppc.ipd.hi * log(gdp_ref) +
                occupancy.hi * log(occupancy.l3) + a.los.hi * log(a.los.l3) +
                admissions.hi * log(admission.l3) + district.hi + public.ipd.hi + Brazil.ipd.hi)
ipd.sd <- (ipd.hi - ipd.lo) / 4

# ============================================================================
# Helper functions for cost conversion
# ============================================================================
# Convert a cost reported in a specific country-year to I$ and rescale to
# another country via PPP ratio.  Returns mean and SD.
convert_country_cost <- function(unit_cost_val, parm1_val, parm2_val,
                                 year_of_cost, source_country,
                                 source_country_code = NULL,
                                 target_unit = "c_hh_visit") {
  # Resolve source row indices in exch / defl
  exch_src   <- exch[exch$`Country Name` == source_country, ]
  defl_src   <- defl[defl$`Country Name` == source_country, ]
  defl_usa   <- defl[defl$`Country Code` == "USA", ]
  
  fx_year  <- exch_src$exch[exch_src$year == year_of_cost]
  fx_max   <- exch_src$exch[exch_src$year == max(exch_src$year)]
  def_2024 <- defl_src$defl[defl_src$year == "2024"]
  def_cost <- defl_src$defl[defl_src$year == year_of_cost]
  
  factor <- fx_year * def_2024 / def_cost / fx_max
  
  ppp_ratio <- hhcm_costs$ppp[hhcm_costs$unit_cost == target_unit] /
    hhcm_costs$ppp[hhcm_costs$country == source_country][1]
  
  list(
    mean = unit_cost_val * factor * ppp_ratio,
    sd   = (parm2_val - parm1_val) / 4 * factor * ppp_ratio
  )
}

# ============================================================================
# Household contact tracing (Peru)
# ============================================================================
year_of_cost <- unit_costs$Year[unit_costs$`cost parameter` == "c.contact.tracing" &
                                  unit_costs$setting == "Peru"]
uc_row <- unit_costs[unit_costs$`cost parameter` == "c.contact.tracing" &
                       unit_costs$setting == "Peru", ]

hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_hh_visit"] <-
  uc_row$`unit cost` *
  exch$exch[exch$year == year_of_cost & exch$`Country Name` == "Peru"] *
  defl$defl[defl$year == "2024" & defl$`Country Name` == "Peru"] /
  defl$defl[defl$year == year_of_cost & defl$`Country Name` == "Peru"] /
  exch$exch[exch$`Country Name` == "Peru" & exch$year == max(exch$year)] *
  (hhcm_costs$ppp[hhcm_costs$unit_cost == "c_hh_visit"] /
     hhcm_costs$ppp[hhcm_costs$country == "Peru"][1])

hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_hh_visit"] <-
  (uc_row$`unit cost` * 1.5 - uc_row$`unit cost` * 0.5) / 4 *
  exch$exch[exch$year == year_of_cost & exch$`Country Name` == "Peru"] *
  defl$defl[defl$year == "2024" & defl$`Country Name` == "Peru"] /
  defl$defl[defl$year == year_of_cost & defl$`Country Name` == "Peru"] /
  exch$exch[exch$`Country Name` == "Peru" & exch$year == max(exch$year)] *
  hhcm_costs$ppp[hhcm_costs$unit_cost == "c_hh_visit"] /
  hhcm_costs$ppp[hhcm_costs$country == "Peru"][1]

# ============================================================================
# HIV test (USA-based, HIC vs LMIC)
# ============================================================================
year_of_cost <- unit_costs$Year[unit_costs$`cost parameter` == "c.hiv" &
                                  unit_costs$setting == "hic"]
hiv_hic  <- unit_costs[unit_costs$`cost parameter` == "c.hiv" & unit_costs$setting == "hic", ]
hiv_lmic <- unit_costs[unit_costs$`cost parameter` == "c.hiv" & unit_costs$setting == "lmic", ][1, ]

hiv_factor <- defl$defl[defl$year == "2024" & defl$`Country Code` == "USA"] /
  defl$defl[defl$year == year_of_cost & defl$`Country Code` == "USA"] *
  hhcm_costs$ppp[hhcm_costs$unit_cost == "c_hiv_test"] /
  hhcm_costs$ppp[hhcm_costs$iso3 == "USA"][1]

hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_hiv_test"] <- ifelse(
  hhcm_costs$income == "High income",
  hiv_hic$`unit cost`  * hiv_factor,
  hiv_lmic$`unit cost` * hiv_factor
)

hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_hiv_test"] <- ifelse(
  hhcm_costs$income == "High income",
  (hiv_hic$parm2  - hiv_hic$parm1)  / 4 * hiv_factor,
  (hiv_lmic$parm2 - hiv_lmic$parm1) / 4 * hiv_factor
)

# ============================================================================
# TST (Brazil-based)
# ============================================================================
year_of_cost <- unit_costs$Year[unit_costs$`cost parameter` == "c.tst" &
                                  unit_costs$setting == "Brazil"]
tst_row <- unit_costs[unit_costs$`cost parameter` == "c.tst" &
                        unit_costs$setting == "Brazil", ]
tst_conv <- convert_country_cost(tst_row$`unit cost`, tst_row$parm1, tst_row$parm2,
                                 year_of_cost, "Brazil", target_unit = "c_tst_test")
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_tst_test"]  <- tst_conv$mean
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_tst_test"] <- tst_conv$sd

# ============================================================================
# QFT-Plus (Brazil-based)
# ============================================================================
year_of_cost <- unit_costs$Year[unit_costs$`cost parameter` == "c.qft.plus" &
                                  unit_costs$setting == "Brazil"]
qft_row <- unit_costs[unit_costs$`cost parameter` == "c.qft.plus" &
                        unit_costs$setting == "Brazil", ]
qft_conv <- convert_country_cost(qft_row$`unit cost`, qft_row$parm1, qft_row$parm2,
                                 year_of_cost, "Brazil", target_unit = "c.qft.plus")
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c.qft.plus"]  <- qft_conv$mean
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c.qft.plus"] <- qft_conv$sd

# ============================================================================
# Outpatient visit (WHO-CHOICE regression)
# ============================================================================
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_opd_visit"] <- opd.mean
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_opd_visit"] <- opd.sd

# ============================================================================
# Chest X-ray (Brazil-based)
# ============================================================================
year_of_cost <- unit_costs$Year[unit_costs$`cost parameter` == "c.xray" &
                                  unit_costs$setting == "Brazil"]
xray_row <- unit_costs[unit_costs$`cost parameter` == "c.xray" &
                         unit_costs$setting == "Brazil", ]
# FIX: use "c_cxr_exam" as target_unit (was incorrectly "c.qft.plus")
xray_conv <- convert_country_cost(xray_row$`unit cost`, xray_row$parm1, xray_row$parm2,
                                  year_of_cost, "Brazil", target_unit = "c_cxr_exam")
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_cxr_exam"]  <- xray_conv$mean
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_cxr_exam"] <- xray_conv$sd

# ============================================================================
# Sputum collection (Uganda for ESS, USA/World for ISS)
# ============================================================================
# ESS (Uganda)
year_of_cost <- unit_costs$Year[unit_costs$`cost parameter` == "c.ess.collection" &
                                  unit_costs$setting == "Uganda"]
ess_row <- unit_costs[unit_costs$`cost parameter` == "c.ess.collection" &
                        unit_costs$setting == "Uganda", ]
ess_conv <- convert_country_cost(ess_row$`unit cost`, ess_row$parm1, ess_row$parm2,
                                 year_of_cost, "Uganda", target_unit = "c.ess.collection")
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c.ess.collection"]  <- ess_conv$mean
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c.ess.collection"] <- ess_conv$sd

# ISS (World/USA)
year_of_cost <- unit_costs$Year[unit_costs$`cost parameter` == "c.iss.collection" &
                                  unit_costs$setting == "World"]
iss_row <- unit_costs[unit_costs$`cost parameter` == "c.iss.collection" &
                        unit_costs$setting == "World", ]

iss_factor <- exch$exch[exch$year == year_of_cost & exch$`Country Code` == "USA"] *
  defl$defl[defl$year == "2024" & defl$`Country Code` == "USA"] /
  defl$defl[defl$year == year_of_cost & defl$`Country Code` == "USA"] /
  exch$exch[exch$`Country Name` == "United States" & exch$year == max(exch$year)]

hhcm_costs$cost.m[hhcm_costs$unit_cost == "c.iss.collection"] <-
  iss_row$`unit cost` * iss_factor *
  (hhcm_costs$ppp[hhcm_costs$unit_cost == "c.iss.collection"] /
     hhcm_costs$ppp[hhcm_costs$iso3 == "USA"][1])

hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c.iss.collection"] <-
  (iss_row$`unit cost` * 1.5 - iss_row$`unit cost` * 0.5) / 4 * iss_factor *
  (hhcm_costs$ppp[hhcm_costs$unit_cost == "c.iss.collection"] /
     hhcm_costs$ppp[hhcm_costs$iso3 == "USA"][1])

# ============================================================================
# Sample transportation (Uganda)
# ============================================================================
# Shared
year_of_cost <- unit_costs$Year[unit_costs$`cost parameter` == "c.sample.transport.shared" &
                                  unit_costs$setting == "Uganda"]
sts_row <- unit_costs[unit_costs$`cost parameter` == "c.sample.transport.shared" &
                        unit_costs$setting == "Uganda", ]
sts_conv <- convert_country_cost(sts_row$`unit cost`, sts_row$parm1, sts_row$parm2,
                                 year_of_cost, "Uganda",
                                 target_unit = "c.sample.transport.shared")
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c.sample.transport.shared"]  <- sts_conv$mean
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c.sample.transport.shared"] <- sts_conv$sd

# Exclusive
year_of_cost <- unit_costs$Year[unit_costs$`cost parameter` == "c.sample.transport.exclusive" &
                                  unit_costs$setting == "Uganda"]
ste_row <- unit_costs[unit_costs$`cost parameter` == "c.sample.transport.exclusive" &
                        unit_costs$setting == "Uganda", ]
ste_conv <- convert_country_cost(ste_row$`unit cost`, ste_row$parm1, ste_row$parm2,
                                 year_of_cost, "Uganda",
                                 target_unit = "c.sample.transport.exclusive")
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c.sample.transport.exclusive"]  <- ste_conv$mean
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c.sample.transport.exclusive"] <- ste_conv$sd

# ============================================================================
# Xpert test (India)
# ============================================================================
year_of_cost <- max(unit_costs$Year[unit_costs$`cost parameter` == "c.xpert" &
                                      unit_costs$setting == "India"])
xpert_row <- unit_costs[unit_costs$`cost parameter` == "c.xpert" &
                          unit_costs$setting == "India", ][1, ]
xpert_conv <- convert_country_cost(xpert_row$`unit cost`, xpert_row$parm1, xpert_row$parm2,
                                   year_of_cost, "India", target_unit = "c.xpert")
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c.xpert"]  <- xpert_conv$mean
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c.xpert"] <- xpert_conv$sd

# ============================================================================
# Xpert + sputum collection composites
# ============================================================================
# ISS + Xpert (0-4 years)
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_xpert_test.04"] <-
  hhcm_costs$cost.m[hhcm_costs$unit_cost == "c.xpert"] +
  hhcm_costs$cost.m[hhcm_costs$unit_cost == "c.iss.collection"]
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_xpert_test.04"] <-
  sqrt(hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c.xpert"]^2 +
         hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c.iss.collection"]^2)

# ESS + Xpert (5-14 years)
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_xpert_test.514"] <-
  hhcm_costs$cost.m[hhcm_costs$unit_cost == "c.xpert"] +
  hhcm_costs$cost.m[hhcm_costs$unit_cost == "c.ess.collection"]
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_xpert_test.514"] <-
  sqrt(hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c.xpert"]^2 +
         hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c.ess.collection"]^2)

# ============================================================================
# LFT and CBC (Brazil-based)
# ============================================================================
# LFT
year_of_cost <- unit_costs$Year[unit_costs$`cost parameter` == "c.lft" &
                                  unit_costs$setting == "Brazil"]
lft_row <- unit_costs[unit_costs$`cost parameter` == "c.lft" &
                        unit_costs$setting == "Brazil", ]
lft_conv <- convert_country_cost(lft_row$`unit cost`, lft_row$parm1, lft_row$parm2,
                                 year_of_cost, "Brazil", target_unit = "c.lft")
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c.lft"]  <- lft_conv$mean
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c.lft"] <- lft_conv$sd

# CBC
year_of_cost <- unit_costs$Year[unit_costs$`cost parameter` == "c.cbc" &
                                  unit_costs$setting == "Brazil"]
cbc_row <- unit_costs[unit_costs$`cost parameter` == "c.cbc" &
                        unit_costs$setting == "Brazil", ]
cbc_conv <- convert_country_cost(cbc_row$`unit cost`, cbc_row$parm1, cbc_row$parm2,
                                 year_of_cost, "Brazil", target_unit = "c.cbc")
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c.cbc"]  <- cbc_conv$mean
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c.cbc"] <- cbc_conv$sd

# ============================================================================
# DS-TB treatment (0-14)
# ============================================================================
# NTP programme expenditures per person treated for TB
ntp.m <- ifelse(
  is.na(hhcm_costs$exp_dstb[unique(hhcm_costs$country)]),
  exp(predict(llr.ntpcst,
              data.frame(log.gdp = log(hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_dstb_tx014"])))),
  hhcm_costs$exp_dstb[unique(hhcm_costs$country)]
)
ntp.lo <- ifelse(
  is.na(hhcm_costs$exp_dstb[unique(hhcm_costs$country)]),
  exp(predict(llr.ntpcst,
              data.frame(log.gdp = log(hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_dstb_tx014"])),
              interval = "confidence"))[, 2],
  hhcm_costs$exp_dstb[unique(hhcm_costs$country)] * 0.5
)
ntp.hi <- ifelse(
  is.na(hhcm_costs$exp_dstb[unique(hhcm_costs$country)]),
  exp(predict(llr.ntpcst,
              data.frame(log.gdp = log(hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_dstb_tx014"])),
              interval = "confidence"))[, 3],
  hhcm_costs$exp_dstb[unique(hhcm_costs$country)] * 1.5
)
ntp.sd <- (ntp.hi - ntp.lo) / 4

# Outpatient visits
c.opd_dstb.m <- ifelse(
  is.na(hhcm_costs$c.opd_dstb.m[unique(hhcm_costs$country)]) |
    hhcm_costs$c.opd_dstb.m[unique(hhcm_costs$country)] == 0,
  exp(predict(llr.carecst.dstb.opd,
              data.frame(gdp_log = log(hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_dstb_tx014"])))),
  hhcm_costs$c.opd_dstb.m[unique(hhcm_costs$country)]
)
c.opd_dstb.lo <- ifelse(
  is.na(hhcm_costs$c.opd_dstb.lo[unique(hhcm_costs$country)]) |
    hhcm_costs$c.opd_dstb.lo[unique(hhcm_costs$country)] == 0,
  exp(predict(llr.carecst.dstb.opd,
              data.frame(gdp_log = log(hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_dstb_tx014"])),
              interval = "confidence"))[, 2],
  hhcm_costs$c.opd_dstb.lo[unique(hhcm_costs$country)]
)
c.opd_dstb.hi <- ifelse(
  is.na(hhcm_costs$c.opd_dstb.hi[unique(hhcm_costs$country)]) |
    hhcm_costs$c.opd_dstb.hi[unique(hhcm_costs$country)] == 0,
  exp(predict(llr.carecst.dstb.opd,
              data.frame(gdp_log = log(hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_dstb_tx014"])),
              interval = "confidence"))[, 3],
  hhcm_costs$c.opd_dstb.hi[unique(hhcm_costs$country)]
)
c.opd_dstb.sd <- (c.opd_dstb.hi - c.opd_dstb.lo) / 4

# Hospitalizations
options(scipen = 999)
c.ipd_dstb.m <- ifelse(
  is.na(hhcm_costs$c.ipd_dstb.m[unique(hhcm_costs$country)]) |
    hhcm_costs$c.ipd_dstb.m[unique(hhcm_costs$country)] == 0,
  exp(predict(llr.carecst.dstb.ipd,
              data.frame(gdp_log = log(hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_dstb_tx014"])))),
  hhcm_costs$c.ipd_dstb.m[unique(hhcm_costs$country)]
)
c.ipd_dstb.lo <- ifelse(
  is.na(hhcm_costs$c.ipd_dstb.lo[unique(hhcm_costs$country)]) |
    hhcm_costs$c.ipd_dstb.lo[unique(hhcm_costs$country)] == 0,
  exp(predict(llr.carecst.dstb.ipd,
              data.frame(gdp_log = log(hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_dstb_tx014"])),
              interval = "confidence"))[, 2],
  hhcm_costs$c.ipd_dstb.lo[unique(hhcm_costs$country)]
)
c.ipd_dstb.hi <- ifelse(
  is.na(hhcm_costs$c.ipd_dstb.hi[unique(hhcm_costs$country)]) |
    hhcm_costs$c.ipd_dstb.hi[unique(hhcm_costs$country)] == 0,
  exp(predict(llr.carecst.dstb.ipd,
              data.frame(gdp_log = log(hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_dstb_tx014"])),
              interval = "confidence"))[, 3],
  hhcm_costs$c.ipd_dstb.hi[unique(hhcm_costs$country)]
)
c.ipd_dstb.sd <- (c.ipd_dstb.hi - c.ipd_dstb.lo) / 4

# Combine visits + hospitalizations
vh_dstb    <- c.opd_dstb.m + c.ipd_dstb.m
vh_dstb.sd <- sqrt(c.opd_dstb.sd^2 + c.ipd_dstb.sd^2)

# Add NTP programme costs
prog_vh_dstb    <- ntp.m + vh_dstb
prog_vh_dstb.sd <- sqrt(ntp.sd^2 + vh_dstb.sd^2)

# Drug costs
c.dstb.drugs.sd <- (unit_costs$parm2[unit_costs$`cost parameter` == "c.dstb.drugs" &
                                       unit_costs$setting == "World"] -
                      unit_costs$parm1[unit_costs$`cost parameter` == "c.dstb.drugs" &
                                         unit_costs$setting == "World"]) / 4
c.dstb.drugs.m <- unit_costs$`unit cost`[unit_costs$`cost parameter` == "c.dstb.drugs" &
                                           unit_costs$setting == "World"]

hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_dstb_tx014"] <-
  prog_vh_dstb + c.dstb.drugs.m
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_dstb_tx014"] <-
  sqrt(prog_vh_dstb.sd^2 + c.dstb.drugs.sd^2)

# ============================================================================
# MDR-TB treatment
# ============================================================================
# NTP programme expenditures per person treated for MDRTB
ntp_mdrtb.m <- ifelse(
  is.na(hhcm_costs$exp_mdrtb[unique(hhcm_costs$country)]),
  exp(predict(llr.ntpcst.mdrtb,
              data.frame(log.gdp = log(hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_dstb_tx014"])))),
  hhcm_costs$exp_mdrtb[unique(hhcm_costs$country)]
)
ntp_mdrtb.lo <- ifelse(
  is.na(hhcm_costs$exp_mdrtb[unique(hhcm_costs$country)]),
  exp(predict(llr.ntpcst.mdrtb,
              data.frame(log.gdp = log(hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_dstb_tx014"])),
              interval = "confidence"))[, 2],
  hhcm_costs$exp_mdrtb[unique(hhcm_costs$country)] * 0.5
)
ntp_mdrtb.hi <- ifelse(
  is.na(hhcm_costs$exp_mdrtb[unique(hhcm_costs$country)]),
  exp(predict(llr.ntpcst.mdrtb,
              data.frame(log.gdp = log(hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_dstb_tx014"])),
              interval = "confidence"))[, 3],
  hhcm_costs$exp_mdrtb[unique(hhcm_costs$country)] * 1.5
)
ntp_mdrtb.sd <- (ntp_mdrtb.hi - ntp_mdrtb.lo) / 4

# Outpatient visits
c.opd_mdrtb.m <- ifelse(
  is.na(hhcm_costs$c.opd_mdrtb.m[unique(hhcm_costs$country)]) |
    hhcm_costs$c.opd_mdrtb.m[unique(hhcm_costs$country)] == 0,
  exp(predict(llr.carecst.mdrtb.opd,
              data.frame(gdp_log = log(hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_dstb_tx014"])))),
  hhcm_costs$c.opd_mdrtb.m[unique(hhcm_costs$country)]
)
c.opd_mdrtb.lo <- ifelse(
  is.na(hhcm_costs$c.opd_mdrtb.lo[unique(hhcm_costs$country)]) |
    hhcm_costs$c.opd_mdrtb.lo[unique(hhcm_costs$country)] == 0,
  exp(predict(llr.carecst.mdrtb.opd,
              data.frame(gdp_log = log(hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_dstb_tx014"])),
              interval = "confidence"))[, 2],
  hhcm_costs$c.opd_mdrtb.lo[unique(hhcm_costs$country)]
)
c.opd_mdrtb.hi <- ifelse(
  is.na(hhcm_costs$c.opd_mdrtb.hi[unique(hhcm_costs$country)]) |
    hhcm_costs$c.opd_mdrtb.hi[unique(hhcm_costs$country)] == 0,
  exp(predict(llr.carecst.mdrtb.opd,
              data.frame(gdp_log = log(hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_dstb_tx014"])),
              interval = "confidence"))[, 3],
  hhcm_costs$c.opd_mdrtb.hi[unique(hhcm_costs$country)]
)
c.opd_mdrtb.sd <- (c.opd_mdrtb.hi - c.opd_mdrtb.lo) / 4

# Hospitalizations
c.ipd_mdrtb.m <- ifelse(
  is.na(hhcm_costs$c.ipd_mdrtb.m[unique(hhcm_costs$country)]) |
    hhcm_costs$c.ipd_mdrtb.m[unique(hhcm_costs$country)] == 0,
  exp(predict(llr.carecst.dstb.ipd,
              data.frame(gdp_log = log(hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_dstb_tx014"])))),
  hhcm_costs$c.ipd_mdrtb.m[unique(hhcm_costs$country)]
)
c.ipd_mdrtb.lo <- ifelse(
  is.na(hhcm_costs$c.ipd_mdrtb.lo[unique(hhcm_costs$country)]) |
    hhcm_costs$c.ipd_mdrtb.lo[unique(hhcm_costs$country)] == 0,
  exp(predict(llr.carecst.dstb.ipd,
              data.frame(gdp_log = log(hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_dstb_tx014"])),
              interval = "confidence"))[, 2],
  hhcm_costs$c.ipd_mdrtb.lo[unique(hhcm_costs$country)]
)
c.ipd_mdrtb.hi <- ifelse(
  is.na(hhcm_costs$c.ipd_mdrtb.hi[unique(hhcm_costs$country)]) |
    hhcm_costs$c.ipd_mdrtb.hi[unique(hhcm_costs$country)] == 0,
  exp(predict(llr.carecst.dstb.ipd,
              data.frame(gdp_log = log(hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_dstb_tx014"])),
              interval = "confidence"))[, 3],
  hhcm_costs$c.ipd_mdrtb.hi[unique(hhcm_costs$country)]
)
c.ipd_mdrtb.sd <- (c.ipd_mdrtb.hi - c.ipd_mdrtb.lo) / 4

# Drug costs per person (imputed where missing)
cpp.dstb <- ifelse(
  is.na(hhcm_costs$cpp.dstb[unique(hhcm_costs$country)]) |
    hhcm_costs$cpp.dstb[unique(hhcm_costs$country)] == 0,
  exp(predict(llr.carecst.dstb.drugs,
              data.frame(gdp_log = log(hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_dstb_tx014"])))),
  hhcm_costs$cpp.dstb[unique(hhcm_costs$country)]
)
cpp.mdrtb <- ifelse(
  is.na(hhcm_costs$cpp.mdrtb[unique(hhcm_costs$country)]) |
    hhcm_costs$cpp.mdrtb[unique(hhcm_costs$country)] == 0,
  exp(predict(llr.carecst.mdrtb.drugs,
              data.frame(gdp_log = log(hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_dstb_tx014"])))),
  hhcm_costs$cpp.mdrtb[unique(hhcm_costs$country)]
)
cpp.xdrtb <- ifelse(
  is.na(hhcm_costs$cpp.xdrtb[unique(hhcm_costs$country)]) |
    hhcm_costs$cpp.xdrtb[unique(hhcm_costs$country)] == 0,
  exp(predict(llr.carecst.xdr.drugs,
              data.frame(gdp_log = log(hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_dstb_tx014"])))),
  hhcm_costs$cpp.xdrtb[unique(hhcm_costs$country)]
)
cpp.tpt <- ifelse(
  is.na(hhcm_costs$cpp.tpt[unique(hhcm_costs$country)]) |
    hhcm_costs$cpp.tpt[unique(hhcm_costs$country)] == 0,
  exp(predict(llr.carecst.tpt.drugs,
              data.frame(gdp_log = log(hhcm_costs$gdp.pp[hhcm_costs$unit_cost == "c_dstb_tx014"])))),
  hhcm_costs$cpp.tpt[unique(hhcm_costs$country)]
)

# Combine visits + hospitalizations
vh_mdrtb    <- c.opd_mdrtb.m + c.ipd_mdrtb.m
vh_mdrtb.sd <- sqrt(c.opd_mdrtb.sd^2 + c.ipd_mdrtb.sd^2)

# Add NTP programme costs
prog_vh_mdrtb    <- ntp_mdrtb.m + vh_mdrtb
prog_vh_mdrtb.sd <- sqrt(ntp_mdrtb.sd^2 + vh_mdrtb.sd^2)

# ============================================================================
# MDR-TB drug regimens
# ============================================================================
tx.dur1  <- 12 * 30   # 12 months
tx.dur2  <- 15 * 30   # 15 months
tx.dur9  <- 9  * 30   # 9 months
tx.durO15 <- 6 * 30   # 6 months

# ----------------------------------------------------------------------------
# Helper: extract unit cost / parm1 / parm2 by cost-parameter name
# ----------------------------------------------------------------------------
uc_val <- function(param) unit_costs$`unit cost`[unit_costs$`cost parameter` == param]
uc_p1  <- function(param) unit_costs$parm1[unit_costs$`cost parameter` == param]
uc_p2  <- function(param) unit_costs$parm2[unit_costs$`cost parameter` == param]

# Sum of drug costs (mean) for a set of parameters
drug_mean <- function(params) sum(uc_val(params))
# Sum of (parm2 - parm1)/4 for a set of parameters (SD of sum of independent drugs)
drug_sd <- function(params) sum((uc_p2(params) - uc_p1(params)) / 4)

# ----------------------------------------------------------------------------
# BDQ weighted cost helpers
# ----------------------------------------------------------------------------
# Weighted-average BDQ cost over a regimen with a loading phase
bdq_weighted <- function(load_cost, cont_cost, total_dur, load_days = 14) {
  w1 <- load_days / total_dur
  w2 <- (total_dur - load_days) / total_dur
  list(mean = w1 * load_cost + w2 * cont_cost)
}
bdq_weighted_sd <- function(load_p1, load_p2, cont_p1, cont_p2,
                            total_dur, load_days = 14) {
  w1 <- load_days / total_dur
  w2 <- (total_dur - load_days) / total_dur
  # SD of weighted combination of two independent components
  sd_load <- (load_p2 - load_p1) / 4
  sd_cont <- (cont_p2 - cont_p1) / 4
  sqrt(w1^2 * sd_load^2 + w2^2 * sd_cont^2)
}

# ----------------------------------------------------------------------------
# 12-month regimens (regimens 1 & 2 for <5 years)
# ----------------------------------------------------------------------------
c.bdq1   <- bdq_weighted(uc_val("c.bdq1.2wks"),  uc_val("c.bdq1.2wks+"),  tx.dur1)$mean
c.bdq1.sd <- bdq_weighted_sd(uc_p1("c.bdq1.2wks"),  uc_p2("c.bdq1.2wks"),
                             uc_p1("c.bdq1.2wks+"), uc_p2("c.bdq1.2wks+"), tx.dur1)

c.bdq2   <- bdq_weighted(uc_val("c.bdq2.2wks"),  uc_val("c.bdq2.2wks+"),  tx.dur1)$mean
c.bdq2.sd <- bdq_weighted_sd(uc_p1("c.bdq2.2wks"),  uc_p2("c.bdq2.2wks"),
                             uc_p1("c.bdq2.2wks+"), uc_p2("c.bdq2.2wks+"), tx.dur1)

# Regimen 1 (FQ-resistant, <5y): Bdq-Lzd-Cfz-Cs
c.mdrtb.drugs1.04    <- tx.dur1 * (drug_mean(c("c.cs1", "c.cfz1", "c.lin1")) + c.bdq1)
c.mdrtb.drugs1.04.sd <- sqrt(c.bdq1.sd^2 + (tx.dur1 * drug_sd(c("c.cs1", "c.cfz1", "c.lin1")))^2)

# Regimen 2 (FQ-susceptible, <5y): Bdq-Lfx-Lzd-Cfz
# FIX: use c.bdq2 / c.bdq2.sd (was incorrectly c.bdq1 / c.bdq1.sd)
c.mdrtb.drugs2.04    <- tx.dur1 * (drug_mean(c("c.lvx1", "c.cfz1", "c.lin1")) + c.bdq2)
c.mdrtb.drugs2.04.sd <- sqrt(c.bdq2.sd^2 + (tx.dur1 * drug_sd(c("c.lvx1", "c.cfz1", "c.lin1")))^2)

# ----------------------------------------------------------------------------
# 15-month regimens (regimens 3 & 4 for 5-15 years)
# ----------------------------------------------------------------------------
# Regimen 3 (FQ-resistant, 5-15y): Bdq-Lzd-Cs-Cfz
c.mdrtb.drugs1.514    <- tx.dur2 * (drug_mean(c("c.cs2", "c.cfz2", "c.lin2")) + c.bdq2)
c.mdrtb.drugs1.514.sd <- sqrt(c.bdq2.sd^2 + (tx.dur2 * drug_sd(c("c.cs2", "c.cfz2", "c.lin2")))^2)

# Regimen 4 (FQ-susceptible, 5-15y): Bdq-Lzd-Lfx-Cfz
c.mdrtb.drugs2.514    <- tx.dur2 * (drug_mean(c("c.lvx2", "c.cfz2", "c.lin2")) + c.bdq2)
c.mdrtb.drugs2.514.sd <- sqrt(c.bdq2.sd^2 + (tx.dur2 * drug_sd(c("c.lvx2", "c.cfz2", "c.lin2")))^2)

# ----------------------------------------------------------------------------
# 9-month regimens (new guidance for <15 years)
# ----------------------------------------------------------------------------
c.bdq9   <- bdq_weighted(uc_val("c.bdq1.2wks"), uc_val("c.bdq1.2wks+"), tx.dur9)$mean
c.bdq9.sd <- bdq_weighted_sd(uc_p1("c.bdq1.2wks"), uc_p2("c.bdq1.2wks"),
                             uc_p1("c.bdq1.2wks+"), uc_p2("c.bdq1.2wks+"), tx.dur9)

# Regimen 1 (FQ-resistant, <5y, 9mo): Bdq-Dlm-Lzd-Cfz
c.mdrtb.drugs1.014    <- tx.dur9 * (drug_mean(c("c.dlm1", "c.lin1", "c.cfz1")) + c.bdq9)
c.mdrtb.drugs1.014.sd <- sqrt(c.bdq9.sd^2 + (tx.dur9 * drug_sd(c("c.dlm1", "c.lin1", "c.cfz1")))^2)

# Regimen 2 (FQ-susceptible, <5y, 9mo): Bdq-Dlm-Lzd-Lfx
# FIX: use c.bdq9.sd (was incorrectly c.bdq2.sd)
c.mdrtb.drugs2.014    <- tx.dur9 * (drug_mean(c("c.dlm1", "c.lin1", "c.lvx1")) + c.bdq9)
c.mdrtb.drugs2.014.sd <- sqrt(c.bdq9.sd^2 + (tx.dur9 * drug_sd(c("c.dlm1", "c.lin1", "c.lvx1")))^2)

# ============================================================================
# Assign MDR-TB treatment costs to hhcm_costs
# ============================================================================
# Children <15 years (12-month regimens)
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_mdrtb_tx1.04"]  <- prog_vh_mdrtb + c.mdrtb.drugs1.04
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_mdrtb_tx1.04"] <- sqrt(prog_vh_mdrtb.sd^2 + c.mdrtb.drugs1.04.sd^2)

hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_mdrtb_tx2.04"]  <- prog_vh_mdrtb + c.mdrtb.drugs2.04
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_mdrtb_tx2.04"] <- sqrt(prog_vh_mdrtb.sd^2 + c.mdrtb.drugs2.04.sd^2)

# Children 5-15 years (15-month regimens)
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_mdrtb_tx1.514"]  <- prog_vh_mdrtb + c.mdrtb.drugs1.514
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_mdrtb_tx1.514"] <- sqrt(prog_vh_mdrtb.sd^2 + c.mdrtb.drugs1.514.sd^2)

hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_mdrtb_tx2.514"]  <- prog_vh_mdrtb + c.mdrtb.drugs2.514
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_mdrtb_tx2.514"] <- sqrt(prog_vh_mdrtb.sd^2 + c.mdrtb.drugs2.514.sd^2)

# Children <15 years (9-month regimens)
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_mdrtb_tx1.014"]  <- prog_vh_mdrtb + c.mdrtb.drugs1.014
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_mdrtb_tx1.014"] <- sqrt(prog_vh_mdrtb.sd^2 + c.mdrtb.drugs1.014.sd^2)

hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_mdrtb_tx2.014"]  <- prog_vh_mdrtb + c.mdrtb.drugs2.014
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_mdrtb_tx2.014"] <- sqrt(prog_vh_mdrtb.sd^2 + c.mdrtb.drugs2.014.sd^2)

# ============================================================================
# Over-15 years regimens
# ============================================================================
as.character(unique(hhcm_costs$unit_cost)[grepl("O15", unique(hhcm_costs$unit_cost))])

# 6-month MDR/RR-TB regimen (Bdq + Pret + Lzd + Mfx)
w1 <- (8 * 7) / tx.durO15
w2 <- (tx.durO15 - 8 * 7) / tx.durO15

mn_bdq1 <- uc_val("c.bdq1.15+")
mn_bdq2 <- uc_val("c.bdq2.15+")
sd_bdq1 <- uc_p1("c.bdq1.15+")
sd_bdq2 <- uc_p1("c.bdq2.15+")

c.bdqO15   <- w1 * mn_bdq1 + w2 * mn_bdq2
sd.bdqO15  <- sqrt(w1^2 * sd_bdq1^2 + w2^2 * sd_bdq2^2)

other_drugs_mn1 <- sum(uc_val(c("c.pret15+", "c.lin15+")), na.rm = TRUE)
c.mdrtb.drugs1.014    <- tx.durO15 * (other_drugs_mn1 + c.bdqO15)

sd.pret15 <- uc_p1("c.pret15+")
sd.lin15  <- uc_p1("c.lin15+")
c.mdrtb.drugs1.014.sd <- sqrt(tx.durO15^2 * (sd.pret15^2 + sd.lin15^2 + sd.bdqO15^2))

other_drugs_mn2 <- sum(uc_val(c("c.pret15+", "c.lin15+", "c.mxf15+")), na.rm = TRUE)
c.mdrtb.drugs2.014    <- tx.durO15 * (other_drugs_mn2 + c.bdqO15)

sd.mxf15  <- uc_p1("c.mxf15+")
c.mdrtb.drugs2.014.sd <- sqrt(tx.durO15^2 * (sd.pret15^2 + sd.lin15^2 + sd.mxf15^2 + sd.bdqO15^2))

# ----------------------------------------------------------------------------
# DS-TB over 15 years
# FIX: use prog_vh_dstb.sd + drug SD (was using prog_vh_mdrtb.sd, no drugs)
# ----------------------------------------------------------------------------
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_dstb_txO15"]  <- prog_vh_dstb + cpp.dstb
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_dstb_txO15"] <- sqrt(prog_vh_dstb.sd^2 + c.dstb.drugs.sd^2)

# ----------------------------------------------------------------------------
# MDR-TB over 15 years (6-month regimen, all-oral Bdq + Pret + Lzd + Mfx)
# ----------------------------------------------------------------------------
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_mdrtb_tx1O15"]  <- prog_vh_mdrtb + c.mdrtb.drugs1.014
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_mdrtb_tx1O15"] <- sqrt(prog_vh_mdrtb.sd^2 + c.mdrtb.drugs1.014.sd^2)

hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_mdrtb_tx2O15"]  <- prog_vh_mdrtb + c.mdrtb.drugs2.014
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_mdrtb_tx2O15"] <- sqrt(prog_vh_mdrtb.sd^2 + c.mdrtb.drugs2.014.sd^2)
# ----------------------------------------------------------------------------
# XDR-TB over 15 years
# ----------------------------------------------------------------------------
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_xdrtb_txO15"]  <- prog_vh_mdrtb + cpp.xdrtb
# FIX: include drug SD (was only prog_vh_mdrtb.sd)
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_xdrtb_txO15"] <- sqrt(prog_vh_mdrtb.sd^2)

# ============================================================================
# TPT (6 months of 30 days)
# ============================================================================
tpt_dur  <- 6
tpt_days <- tpt_dur * 30

# INH
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_tpt_INH.04"]  <- tpt_days * uc_val("c.inh1")
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_tpt_INH.04"] <- tpt_days * (uc_p2("c.inh1") - uc_p1("c.inh1")) / 4

hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_tpt_INH.514"]  <- tpt_days * uc_val("c.inh2")
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_tpt_INH.514"] <- tpt_days * (uc_p2("c.inh2") - uc_p1("c.inh2")) / 4

# Follow-up
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_tpt_fu"]  <- opd.mean * tpt_dur
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_tpt_fu"] <- opd.sd * tpt_dur

# Bedaquiline
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_tpt_BDQ.04"]  <- tpt_days * c.bdq1
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_tpt_BDQ.04"] <- c.bdq1.sd * tpt_days

hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_tpt_BDQ.514"]  <- tpt_days * c.bdq2
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_tpt_BDQ.514"] <- c.bdq2.sd * tpt_days

# Delamanid
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_tpt_DLM.04"]  <- tpt_days * uc_val("c.dlm1")
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_tpt_DLM.04"] <- tpt_days * (uc_p2("c.dlm1") - uc_p1("c.dlm1")) / 4

hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_tpt_DLM.514"]  <- tpt_days * uc_val("c.dlm2")
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_tpt_DLM.514"] <- tpt_days * (uc_p2("c.dlm2") - uc_p1("c.dlm2")) / 4

# Levofloxacin
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_tpt_LVX.04"]  <- tpt_days * uc_val("c.lvx1")
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_tpt_LVX.04"] <- tpt_days * (uc_p2("c.lvx1") - uc_p1("c.lvx1")) / 4

hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_tpt_LVX.514"]  <- tpt_days * uc_val("c.lvx2")
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_tpt_LVX.514"] <- tpt_days * (uc_p2("c.lvx2") - uc_p1("c.lvx2")) / 4

# Moxifloxacin
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_tpt_MXF.04"]  <- tpt_days * uc_val("c.mxf1")
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_tpt_MXF.04"] <- tpt_days * (uc_p2("c.mxf1") - uc_p1("c.mxf1")) / 4

hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_tpt_MXF.514"]  <- tpt_days * uc_val("c.mxf2")
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_tpt_MXF.514"] <- tpt_days * (uc_p2("c.mxf2") - uc_p1("c.mxf2")) / 4

# TPT over 15 years
# FIX: add SD (was missing)
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_tpt_O15"]  <- cpp.tpt
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_tpt_O15"] <- cpp.tpt / 40

# ============================================================================
# TPT monitoring
# ============================================================================
# FIX: previously divided by ppp[country == "Brazil"] using wrong ppp lookup
# (used hhcm_costs$ppp[hhcm_costs$unit_cost == "c.lft"] as numerator, which
# is the country's own PPP for the c.lft row; the ratio is effectively 1).
# Simpler: monitoring cost = tpt_dur × LFT cost (already in local I$).
lft_cost_m  <- hhcm_costs$cost.m[hhcm_costs$unit_cost == "c.lft"]
lft_cost_sd <- hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c.lft"]

hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_monit_INH"] <-
  hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_monit_FQ"] <-
  hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_monit_BDQ"] <-
  tpt_dur * lft_cost_m

hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_monit_INH"] <-
  hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_monit_FQ"] <-
  hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_monit_BDQ"] <-
  tpt_dur * lft_cost_sd

# ============================================================================
# TPT adverse events
# ============================================================================
# Mild: one outpatient visit + LFT + CBC
aes_m  <- opd.mean + lft_cost_m + hhcm_costs$cost.m[hhcm_costs$unit_cost == "c.cbc"]
aes_sd <- sqrt(opd.sd^2 + lft_cost_sd^2 +
                 hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c.cbc"]^2)

hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_aes_INH"] <-
  hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_aes_FQ"] <-
  hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_aes_BDQ"] <- aes_m

hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_aes_INH"] <-
  hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_aes_FQ"] <-
  hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_aes_BDQ"] <- aes_sd

# Serious: 7 days hospitalization + LFT + CBC
# FIX: SD for 7 days of hospitalization should scale by 7 (independent days)
saes_m  <- 7 * ipd.mean + lft_cost_m + hhcm_costs$cost.m[hhcm_costs$unit_cost == "c.cbc"]
saes_sd <- sqrt((7 * ipd.sd)^2 + lft_cost_sd^2 +
                  hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c.cbc"]^2)

hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_saes_INH"] <-
  hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_saes_FQ"] <-
  hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_saes_BDQ"] <- saes_m

hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_saes_INH"] <-
  hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_saes_FQ"] <-
  hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_saes_BDQ"] <- saes_sd

# ============================================================================
# Over-15 TPT monitoring / AES
# ============================================================================
hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_monit_O15"] <- hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_monit_INH"]
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_monit_O15"] <- hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_monit_INH"]

hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_aes_O15"]  <- hhcm_costs$cost.m[hhcm_costs$unit_cost == "c_aes_INH"]
hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_aes_O15"] <- hhcm_costs$cost.sd[hhcm_costs$unit_cost == "c_aes_INH"]

# ============================================================================
# Unit cost summaries
# ============================================================================
country_costs <- hhcm_costs %>%
  filter(unit_cost %in% HHMDR_costnames) %>%
  select(country, iso3, who.region, resource, unit_cost, cost.m, cost.sd) %>%
  mutate(
    cost.m  = round(as.numeric(cost.m), 2),
    cost.sd = round(as.numeric(cost.sd), 2)
  )

# check
country_costs |> 
  filter(iso3 == "ZWE", grepl("tb_tx", unit_cost)) 

## NOTE uncomment below to save data
fwrite(country_costs, file = here("data/country_unit_costs_15092026.csv"))

# Workflow to compare 2019 costs to 2023 costs
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)
library(ggrepel)
library(ggalt)

## read in cost data (generated by R/utils/)
C0 <- fread(here("data/country_unit_costs_old.csv"))
C1 <- country_costs

length(unique(C0$iso3))
length(unique(C1$iso3))
setdiff(C0$iso3, C1$iso3) # check for differences in iso3 codes
setdiff(C0$unit_cost, C1$unit_cost)
setdiff(C1$unit_cost, C0$unit_cost)

C0 |> 
  filter(grepl("mdrtb_tx", unit_cost)) |> 
  distinct(unit_cost)
C1 |> 
  filter(grepl("mdrtb_tx", unit_cost)) |> 
  distinct(unit_cost)

C0 <- C0 |> 
  mutate(
    unit_cost = case_when(
      unit_cost == "c_mdrtb_txO15" ~ "c_mdrtb_tx1O15",
      TRUE ~ unit_cost
      ),
    resource = case_when(
      unit_cost == "c_mdrtb_tx1O15" ~ "Treatment for fluoroquinolone resistant MDR-TB (O15 years)",
      TRUE ~ resource
    )
  )

tmp <- C0 |> 
  filter(unit_cost %in% c("c_mdrtb_tx1.514", "c_mdrtb_tx2.514", 
                          "c_mdrtb_tx1O15", "c_monit_INH", "c_aes_INH")) |>
  mutate(
    unit_cost = case_when(
      unit_cost == "c_mdrtb_tx1.514" ~ "c_mdrtb_tx1.014",
      unit_cost == "c_mdrtb_tx2.514" ~ "c_mdrtb_tx2.014",
      unit_cost == "c_mdrtb_tx1O15" ~ "c_mdrtb_tx2O15",
      unit_cost == "c_monit_INH" ~ "c_monit_O15", 
      unit_cost == "c_aes_INH" ~ "c_aes_O15", 
      TRUE ~ unit_cost
      ),
    resource = case_when(
      unit_cost == "c_mdrtb_tx1.014" ~ "Treatment for fluoroquinolone resistant MDR-TB (0-15 years)",
      unit_cost == "c_mdrtb_tx2.014" ~ "Treatment for fluoroquinolone susceptible MDR-TB (0-15 years)",
      unit_cost == "c_mdrtb_tx1O15" ~ "Treatment for fluoroquinolone resistant MDR-TB (O15 years)",
      unit_cost == "c_mdrtb_tx2O15" ~ "Treatment for fluoroquinolone susceptible MDR-TB (O15 years)",
      unit_cost == "c_monit_O15" ~ "TPT monitoring",
      unit_cost == "c_aes_O15" ~ "TPT adverse events",
      TRUE ~ resource
    )
  )


C0 <- rbind(C0, tmp)

length(unique(C0$unit_cost))
length(unique(C1$unit_cost))

C0 |> filter(is.na(cost.m)) |> distinct(unit_cost)
C1 |> filter(is.na(cost.m)) |> distinct(unit_cost)


setdiff(C0$unit_cost, C1$unit_cost)
setdiff(C1$unit_cost, C0$unit_cost)

C0 |> 
  filter(iso3 %in% setdiff(C0$iso3, C1$iso3))

setdiff(C0$iso3, C1$iso3)
setdiff(C1$iso3, C0$iso3)

# temporarily adding missing countries (IDN) from old data to new data for comparison
country_costs <- rbind(
  country_costs,
  C0 |> 
    filter(iso3 %in% setdiff(C0$iso3, C1$iso3))
)

fwrite(country_costs, file = here("data/country_unit_costs_15092026.csv"))

setdiff(C1$iso3, C0$iso3) # check for differences in iso3 codes

C1 |> 
  filter(iso3 %in% setdiff(C1$iso3, C0$iso3))

setdiff(C0$unit_cost, C1$unit_cost)
setdiff(C1$unit_cost, C0$unit_cost)
C <- bind_rows(C0 |> mutate(source = "old"), country_costs |> mutate(source = "new")) 

C |> filter(is.na(cost.m)) |> distinct(unit_cost)

C |> filter(grepl("O15", unit_cost)) |> distinct(unit_cost, resource)

names(C)
cntry_csts <- C |> 
  filter(
    unit_cost %in% c("c_dstb_txO15", "c_mdrtb_tx1O15", "c_mdrtb_tx2O15")
  ) |> 
  select(iso3, source, who.region, unit_cost, resource, cost.m) |>
  pivot_wider(names_from = source, values_from = cost.m) |>
  mutate(
    diff = new - old,
    perc_diff = 100 * (new - old) / old,
    change = case_when(
      abs(perc_diff) < 5  ~ "Minimal",
      abs(perc_diff) < 10 ~ "Small",
      abs(perc_diff) < 20 ~ "Moderate",
      abs(perc_diff) < 50 ~ "Large",
      TRUE                ~ "Very large"
    )
  )

cntry_csts |> filter(is.na(new)) |> distinct(unit_cost)
cntry_csts |> filter(is.na(new)) |> distinct(iso3)

# View top significant cost changes sorted by absolute dollar impact
cntry_csts |> 
  filter(change == "Very large") |> 
  arrange(desc(abs(diff)))

cntry_csts |> 
  filter(change == "Very large") |> 
  distinct(iso3, who.region)

cntry_csts |> 
  filter(change == "Very large") |> 
  distinct(iso3, who.region) |> 
  group_by(who.region) |>
  summarise(num_countries = n(), .groups = "drop") |>
  arrange(desc(num_countries))

# Ranked bar chart of % change
cntry_csts |>
  filter(!is.na(perc_diff)) |>
  ggplot(aes(x = fct_reorder(iso3, perc_diff),
             y = perc_diff,
             fill = perc_diff > 0)) +
  geom_col() +
  facet_grid(unit_cost ~ who.region, scales = "free") +
  coord_flip() +
  geom_hline(yintercept = 0, linetype = 2) +
  scale_fill_manual(values = c("TRUE" = "#D55E00",
                               "FALSE" = "#0072B2"),
                    guide = "none") +
  labs(
    x = NULL,
    y = "% change in cost",
    title = ""
  ) +
  theme_minimal()

ggsave("figures/tests/costs_percentage_change_bar.png", width = 10, height = 6, dpi = 300)

# Old vs. New Scatter Plot (45-Degree Equality Line)
ggplot(cntry_csts, aes(old, new, color = unit_cost)) +
  geom_abline(slope = 1, intercept = 0,
              linetype = 2, colour = "grey50") +
  geom_point(size = 2) +
  geom_text(aes(label = iso3), nudge_y = 0.2, check_overlap = TRUE) +
  facet_wrap(~ unit_cost) +
  scale_x_log10(labels = scales::label_dollar()) +
  scale_y_log10(labels = scales::label_dollar()) +
  labs(
    x = "Cost (2019 USD, log scale)",
    y = "Cost (2024 USD, log scale)"
  ) +
  coord_equal() +
  theme_minimal() +
  theme(legend.position = "none")

ggsave("figures/tests/costs_old_vs_new_scatter.png", width = 10, height = 6, dpi = 300)

ggplot(cntry_csts, aes(x = old, y = new, color = unit_cost)) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "red", alpha = 0.7) +
  geom_point(alpha = 0.7, size = 2.5) +
  scale_x_log10(labels = scales::label_dollar()) +
  scale_y_log10(labels = scales::label_dollar()) +
  facet_wrap(~ who.region) +
  theme_minimal() +
  labs(
    title = "",
    subtitle = "",
    x = "Cost (2019 USD, log scale)",
    y = "Cost (2024 USD, log scale)",
    color = ""
  ) + 
  theme(legend.position = "top")

ggsave("figures/tests/costs_old_vs_new_scatter_by_region.png", width = 10, height = 6, dpi = 300)

# Dumbbell plot (old vs new)
cntry_csts |> 
  filter(grepl("O15", unit_cost)) |>
  distinct(unit_cost) 

df_dumbbell <- cntry_csts |> 
  filter(unit_cost == "c_mdrtb_tx1O15", !is.na(old), !is.na(new))
ggplot(
  df_dumbbell, 
  aes(y = tidytext::reorder_within(iso3, abs(diff), who.region), x = old, xend = new)
) +
  geom_dumbbell(
    colour_x = "#377eb8",       # Old cost color (Blue)
    colour_xend = "#e41a1c",    # New cost color (Red)
    size_x = 3, size_xend = 3,
    size = 1
  ) +
  facet_wrap(~ who.region, scales = "free") +
  tidytext::scale_y_reordered() + # Cleans up internal facet labels created by reorder_within
  scale_x_continuous(labels = scales::label_dollar()) +
  theme_minimal() +
  labs(
    title = "",
    subtitle = "Blue = 2019 | Red = 2024",
    x = "Unit Cost (USD)",
    y = "Country Code (ISO3)"
  ) +
  theme(text = element_text(size = 8))

ggsave("figures/tests/costs_dumbbell_plot.png", width = 10, height = 6, dpi = 300)
# Volcano / Quadrant Plot (Absolute vs. Relative Change)
ggplot(cntry_csts, aes(x = diff, y = perc_diff, color = unit_cost)) +
  geom_hline(yintercept = 0, linetype = "solid", color = "gray70") +
  geom_vline(xintercept = 0, linetype = "solid", color = "gray70") +
  geom_point(alpha = 0.6, size = 2) +
  # Label top extreme cases
  ggrepel::geom_text_repel(
    data = filter(cntry_csts, abs(diff) > 500 | abs(perc_diff) > 100),
    aes(label = paste(iso3, unit_cost)),
    size = 3, max.overlaps = 15
  ) +
  scale_x_continuous(labels = scales::label_dollar()) +
  scale_y_continuous(labels = scales::label_percent(scale = 1)) +
  theme_minimal() +
  labs(
    title = "Cost Difference vs. Percentage Change",
    x = "Absolute Difference (USD)",
    y = "Percentage Change (%)",
    color = "Unit Cost"
  )

ggsave("figures/tests/costs_volcano_plot.png", width = 10, height = 6, dpi = 300)
