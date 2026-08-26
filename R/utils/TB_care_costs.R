## rm(list = ls())
library(here)
library(tidyverse)
library(data.table)
library(scales)
library(viridis)
library(readxl)
library(httr)
library(broom)
# set_here('~/Dropbox/MDR HHCM')

# Download relevant data from https://www.who.int/teams/global-tuberculosis-programme/data

# Expenditure and utilization of health services for TB since fiscal year 2017
if (!file.exists(here::here('data/df_exp.Rdata'))) {
  df_exp <- fread(
    "https://extranet.who.int/tme/generateCSV.asp?ds=expenditure_utilisation",
    header = T
  )
  save(df_exp, file = here::here('data/df_exp.Rdata'))
} else {
  load(here::here('data/df_exp.Rdata'))
}

# # Budgets for TB since fiscal year 2018 - currently not being used much
if (!file.exists(here::here('data/df_bdg.Rdata'))) {
  df_bdg <- fread(
    "https://extranet.who.int/tme/generateCSV.asp?ds=budget",
    header = T
  )
  save(df_bdg, file = here::here('data/df_bdg.Rdata'))
} else {
  load(here::here('data/df_bdg.Rdata'))
}

# Estimated number of incident cases (all forms)
if (!file.exists(here::here('data/df.Rdata'))) {
  df <- fread(
    "https://extranet.who.int/tme/generateCSV.asp?ds=estimates",
    header = T
  )
  save(df, file = here::here('data/df.Rdata'))
} else {
  load(here::here('data/df.Rdata'))
}

# Estimated number of incident cases (MDR TB)
if (!file.exists(here::here('data/df_mdr.Rdata'))) {
  df_mdr <- fread(
    "https://extranet.who.int/tme/generateCSV.asp?ds=mdr_rr_estimates",
    header = T
  )
  save(df_mdr, file = here::here('data/df_mdr.Rdata'))
} else {
  load(here::here('data/df_mdr.Rdata'))
}

# TB Data dictionary
if (!file.exists(here::here('data/df_dic.Rdata'))) {
  df_dic <- fread("https://extranet.who.int/tme/generateCSV.asp?ds=dictionary")
  save(df_dic, file = here::here('data/df_dic.Rdata'))
} else {
  load(here::here('data/df_dic.Rdata'))
}

# load ISO country codes - for cleaning up
load(here::here('data/isodict.Rdata'))
code <- read_csv(here::here("data", "all.csv")) # has more details on codes
code <- code %>%
  dplyr::rename(country = name, iso3 = `alpha-3`) %>%
  select(country, `country-code`, iso3, region, `sub-region`)

# country names differ from those in WHO data
ISO$country <- as.character(ISO$country)
ISO$country[ISO$country == "Czech Republic"] <- "Czechia"
ISO$country[ISO$country == "Serbia & Montenegro"] <- "Serbia"
ISO$country[ISO$country == "Swaziland"] <- "Eswatini"
ISO$country[
  ISO$country == "The Former Yugoslav Republic of Macedonia"
] <- "North Macedonia"

SM <- code %>%
  filter(country %in% c("Serbia", "Montenegro")) %>%
  select(country, iso3, `sub-region`)
names(SM)[3] <- "g_whoregion"
SM$g_whoregion[SM$g_whoregion == "Southern Europe"] <- "EUR"

df_ISO <- ISO %>% select(country, iso3, g_whoregion)
df_ISO <- rbind(df_ISO, SM)
df_exp <- df_ISO %>% left_join(df_exp, by = c("country", "iso3", "g_whoregion"))
df_bdg <- df_ISO %>% left_join(df_bdg, by = c("country", "iso3", "g_whoregion"))

# Other relevant data - some are used later in the MDRHHCM unit costs code

# World Bank GDP data & Country and Lending Groups
if (!file.exists(here::here('data/r.gdp.Rdata'))) {
  url <- 'https://api.worldbank.org/v2/en/indicator/NY.GDP.MKTP.CD?downloadformat=excel'
  GET(url, write_disk(tf <- tempfile(fileext = ".xls")))
  r.gdp <- setDT(readxl::read_excel(tf, sheet = 'Data', skip = 3)) # GDP (current US$)
  save(r.gdp, file = here::here('data/r.gdp.Rdata'))
} else {
  load(here::here('data/r.gdp.Rdata'))
}

names(r.gdp)
indicators <- c(
  'Country Name',
  'Country Code',
  '2016',
  '2017',
  '2018',
  '2019',
  '2020',
  '2021',
  '2022',
  '2023',
  '2024'
)
r.gdp <- r.gdp %>% select(indicators)

r.gdp |>  
  group_by(`Country Name`) |> 
  filter(n() > 1)

# World Bank GDP per capita data & Country and Lending Groups
if (!file.exists(here::here('data/gdp.Rdata'))) {
  url <- 'https://api.worldbank.org/v2/en/indicator/NY.GDP.PCAP.CD?downloadformat=excel'
  GET(url, write_disk(tf <- tempfile(fileext = ".xls")))
  gdp <- setDT(readxl::read_excel(tf, sheet = 'Data', skip = 3))
  # income_group <- fread(here('data', 'income.csv'), blank.lines.skip=TRUE)
  # world_bank <- data.table(read_csv(here('data', 'gdppc_current.csv')))
  income_group <- setDT(readxl::read_excel(
    tf,
    sheet = 'Metadata - Countries',
    skip = 0
  ))
  save(gdp, income_group, file = here::here('data/gdp.Rdata'))
} else {
  load(here::here('data/gdp.Rdata'))
}

names(gdp)
gdp <- gdp %>% select(all_of(indicators))

gdp |>  
  group_by(`Country Name`) |> 
  filter(n() > 1)

# World Bank Exchange rates
if (!file.exists(here::here('data/exch.Rdata'))) {
  url <- 'https://api.worldbank.org/v2/en/indicator/PA.NUS.FCRF?downloadformat=excel'
  GET(url, write_disk(tf <- tempfile(fileext = ".xls")))
  exch <- setDT(readxl::read_excel(tf, sheet = 'Data', skip = 3)) # Official exchange rate (LCU per US$, period average)
  save(exch, file = here::here('data/exch.Rdata'))
} else {
  load(here::here('data/exch.Rdata'))
}

names(exch)
exch <- exch %>% select(indicators)

exch |>  
  group_by(`Country Name`) |> 
  filter(n() > 1)

# World Bank Price level ratio of PPP conversion factor (GDP) to market exchange rate
if (!file.exists(here::here('data/exch_ppp.Rdata'))) {
  url <- 'https://api.worldbank.org/v2/en/indicator/PA.NUS.PPP?downloadformat=excel'
  GET(url, write_disk(tf <- tempfile(fileext = ".xls")))
  exch_ppp <- setDT(readxl::read_excel(tf, sheet = 'Data', skip = 3)) # PPP conversion factor, GDP (LCU per international $)
  # ppp <- setDT(read_csv(here('data','ppp.csv')))
  save(exch_ppp, file = here::here('data/exch_ppp.Rdata'))
} else {
  load(here::here('data/exch_ppp.Rdata'))
}

names(exch_ppp)
exch_ppp <- exch_ppp %>% select(indicators)

exch_ppp |>  
  group_by(`Country Name`) |> 
  filter(n() > 1)

# World Bank Purchasing power parity conversion factors
if (!file.exists(here::here('data/ppp.Rdata'))) {
  url <- 'https://api.worldbank.org/v2/en/indicator/PA.NUS.PPPC.RF?downloadformat=excel'
  GET(url, write_disk(tf <- tempfile(fileext = ".xls")))
  ppp <- setDT(readxl::read_excel(tf, sheet = 'Data', skip = 3)) # Price level ratio of PPP conversion factor (GDP) to market exchange rate
  # ppp <- setDT(read_csv(here('data','ppp.csv')))
  save(ppp, file = here::here('data/ppp.Rdata'))
} else {
  load(here::here('data/ppp.Rdata'))
}

names(ppp)
ppp <- ppp %>% select(indicators)

ppp |>  
  group_by(`Country Name`) |> 
  filter(n() > 1)

ppp <- ppp |> 
  group_by(`Country Name`) |> 
  # Keep row with fewest NAs (with_ties = FALSE ensures exactly 1 row is kept if both are NA)
  slice_min(
    order_by = rowSums(is.na(across(`2016`:`2024`))), 
    n = 1, 
    with_ties = FALSE
  ) |> 
  ungroup()

ppp |>  
  group_by(`Country Name`) |> 
  filter(n() > 1)

# World Bank GDP deflators
if (!file.exists(here::here('data/defl.Rdata'))) {
  url <- 'https://api.worldbank.org/v2/en/indicator/NY.GDP.DEFL.ZS?downloadformat=excel'
  GET(url, write_disk(tf <- tempfile(fileext = ".xls")))
  defl <- setDT(readxl::read_excel(tf, sheet = 'Data', skip = 3)) # GDP deflator (base year varies by country)
  # ppp <- setDT(read_csv(here('data','ppp.csv')))
  save(defl, file = here::here('data/defl.Rdata'))
} else {
  load(here::here('data/defl.Rdata'))
}

names(defl)
defl <- defl %>%
  select(
    `Country Name`,
    `Country Code`,
    `2010`,
    `2011`,
    `2012`,
    `2013`,
    `2014`,
    `2015`,
    `2016`,
    `2017`,
    `2018`,
    `2019`,
    `2020`,
    `2021`,
    `2022`,
    `2023`,
    `2024`
  )

defl |>  
  group_by(`Country Name`) |> 
  filter(n() > 1)

# un_gdp1 <- setDT(read_csv(here('data', 'ungdppc.csv')))
un_gdp <- setDT(read_csv(here('data', 'UNdata_Export_20260710_090816241.csv')))
un_gdp <- un_gdp |> 
  filter(Year %in% c(2019, 2024)) 

# un_gdppp <- setDT(read_csv(here('data', 'ungdppcpp.csv')))
tb_budget <- setDT(df_bdg)
df_exp <- setDT(df_exp)

tb_budget |>  
  filter(year %in% c(2019, 2024)) |>
  group_by(iso3, year) |> 
  filter(n() > 2)

#  Replace Missing Values with previous year data
# setnames(income_group, 'Economy', 'Country Name'); setnames(income_group, 'Code', 'Country Code');
r.gdp <- r.gdp %>%
  pivot_longer(
    cols = matches("^\\d{4}$"),
    names_to = "year",
    values_to = "r.gdp"
  ) %>%
  mutate(year = as.integer(year)) %>%
  group_by(`Country Name`, `Country Code`) %>%
  fill(r.gdp) |> 
  ungroup()

gdp <- gdp %>%
  pivot_longer(
    cols = matches("^\\d{4}$"),
    names_to = "year",
    values_to = "gdp"
  ) %>%
  mutate(year = as.integer(year)) %>%
  group_by(`Country Name`, `Country Code`) %>%
  fill(gdp) |> 
  ungroup()

gdp |> filter(is.na(gdp)) |> 
  distinct(`Country Name`, `Country Code`)

exch <- exch %>%
  pivot_longer(
    cols = matches("^\\d{4}$"),
    names_to = "year",
    values_to = "exch"
  ) %>%
  mutate(year = as.integer(year)) %>%
  group_by(`Country Name`, `Country Code`) %>%
  fill(exch) |> 
  ungroup()

ppp <- ppp %>%
  pivot_longer(
    cols = matches("^\\d{4}$"),
    names_to = "year",
    values_to = "ppp"
  ) %>%
  mutate(year = as.integer(year)) %>%
  group_by(`Country Name`, `Country Code`) %>%
  fill(ppp) |> 
  ungroup()

exch_ppp <- exch_ppp %>%
  pivot_longer(
    cols = matches("^\\d{4}$"),
    names_to = "year",
    values_to = "exch_ppp"
  ) %>%
  mutate(year = as.integer(year)) %>%
  group_by(`Country Name`, `Country Code`) %>%
  fill(exch_ppp) |> 
  ungroup()

defl <- defl %>%
  pivot_longer(
    cols = matches("^\\d{4}$"),
    names_to = "year",
    values_to = "defl"
  ) %>%
  mutate(year = as.integer(year)) %>%
  group_by(`Country Name`, `Country Code`) %>%
  fill(defl)

gdp |> 
  filter(year %in% c(2019, 2024)) |> 
  group_by(`Country Name`, year) |> 
  filter(n() > 1)

gdp <- r.gdp %>%
  select(c('Country Code', year, r.gdp)) %>%
  left_join(gdp, by = c('Country Code', 'year'))

gdp <- exch %>%
  select(c('Country Code', year, exch)) %>%
  left_join(gdp, by = c('Country Code', 'year'))

ppp |> 
  filter(year %in% c(2019, 2024)) |> 
  group_by(`Country Name`, year) |> 
  filter(n() > 1)

gdp <- ppp %>%
  select(c('Country Code', year, ppp)) %>%
  left_join(gdp, by = c('Country Code', 'year'))

gdp <- exch_ppp %>%
  select(c('Country Code', year, exch_ppp)) %>%
  left_join(gdp, by = c('Country Code', 'year'))
# gdp <- gdp %>% select(`Country Name`, `Country Code`, year, r.gdp, gdp, exch, ppp)

# TODO: Use UN GDP per capita - looks more complete
# gdp <- un_gdp %>% mutate('Country Name'='Country or Area', year=Year, 'Indicator Name'=Item, gdp=)

# More cleaning up

# gdp$`Country Name`[!gdp$`Country Code` %in% df_exp$iso3]

gdp <- gdp %>%
  filter(
    !`Country Name` %in%
      c(
        "Arab World",
        "Caribbean small states",
        "Central Europe and the Baltics",
        "Channel Islands",
        "Early-demographic dividend",
        "East Asia & Pacific",
        "Africa Eastern and Southern",
        "Africa Western and Central",
        "East Asia & Pacific (excluding high income)",
        "East Asia & Pacific (IDA & IBRD countries)",
        "Euro area",
        "Europe & Central Asia",
        "Europe & Central Asia (excluding high income)",
        "Europe & Central Asia (IDA & IBRD countries)",
        "European Union",
        "Faroe Islands",
        "Fragile and conflict affected situations",
        "Gibraltar",
        "Heavily indebted poor countries (HIPC)",
        "High income",
        "IBRD only",
        "IDA & IBRD total",
        "IDA blend",
        "IDA only",
        "IDA total",
        "Isle of Man",
        "Kosovo",
        "Late-demographic dividend",
        "Latin America & Caribbean",
        "Latin America & Caribbean (excluding high income)",
        "Latin America & the Caribbean (IDA & IBRD countries)",
        "Least developed countries: UN classification",
        "Liechtenstein",
        "Low & middle income",
        "Low income",
        "Lower middle income",
        "Middle East & North Africa",
        "Middle East & North Africa (excluding high income)",
        "Middle East & North Africa (IDA & IBRD countries)",
        "Middle East, North Africa, Afghanistan & Pakistan (excluding high income)",
        "Middle income",
        "North America",
        "Not classified",
        "OECD members",
        "Other small states",
        "Pacific island small states",
        "Post-demographic dividend",
        "Pre-demographic dividend",
        "Small states",
        "South Asia",
        "South Asia (IDA & IBRD)",
        "St. Martin (French part)",
        "Sub-Saharan Africa",
        "Sub-Saharan Africa (excluding high income)",
        "Sub-Saharan Africa (IDA & IBRD countries)",
        "Upper middle income",
        "Virgin Islands (U.S.)",
        "World"
      )
  )

# name_mismatch <- gdp$`Country Name`[!gdp$`Country Name` %in% df_exp$country]
# name_mismatch_codes <- gdp$`Country Code`[gdp$`Country Name` %in% name_mismatch]
# unique(df_exp$country[df_exp$iso3 %in% name_mismatch_codes])

# b<- df_ISO %>% filter(!country %in% births_2$country)
# births_1$country[grep("Czechia", births_1$country) ]
# df_ISO$country[grep("Greenland", df_ISO$country) ]
# Changing some country names to match the WHO TB data and ISO codes #

gdp$`Country Name` <- (plyr::mapvalues(
  (gdp$`Country Name`),
  from = c(
    "Bahamas, The",
    "Bolivia",
    "Congo, Dem. Rep.",
    "Congo, Rep.",
    "Cote d'Ivoire",
    "Curacao",
    "Czech Republic",
    "Egypt, Arab Rep.",
    "Gambia, The",
    "Hong Kong SAR, China",
    "Iran, Islamic Rep.",
    "Korea, Dem. People’s Rep.",
    "Korea, Rep.",
    "Kyrgyz Republic",
    "Lao PDR",
    "Macao SAR, China",
    "Micronesia, Fed. Sts.",
    "Moldova",
    "Slovak Republic",
    "St. Kitts and Nevis",
    "St. Lucia",
    "St. Vincent and the Grenadines",
    "Tanzania",
    "United Kingdom",
    "United States",
    "Venezuela, RB",
    "Vietnam",
    "West Bank and Gaza",
    "Yemen, Rep."
  ),
  to = c(
    "Bahamas",
    "Bolivia (Plurinational State of)",
    "China, Hong Kong SAR",
    "China, Macao SAR",
    "Congo",
    "CÃ´te d'Ivoire",
    "CuraÃ§ao",
    "Czechia",
    "Democratic People's Republic of Korea",
    "Democratic Republic of the Congo",
    "Egypt",
    "Gambia",
    "Iran (Islamic Republic of)",
    "Kyrgyzstan",
    "Lao People's Democratic Republic",
    "Micronesia (Federated States of)",
    "occupied Palestinian territory, including east Jerusalem",
    "Republic of Korea",
    "Republic of Moldova",
    "Saint Kitts and Nevis",
    "Saint Lucia",
    "Saint Vincent and the Grenadines",
    "Slovakia",
    "United Kingdom of Great Britain and Northern Ireland",
    "United Republic of Tanzania",
    "United States of America",
    "Venezuela (Bolivarian Republic of)",
    "Viet Nam",
    "Yemen"
  )
))

gdp |> 
  filter(is.na(gdp)) |> 
  distinct(`Country Name`, `Country Code`)

gdp |> 
  filter(`Country Code` == "PRK") |> 
  select(contains("Name"))

# GDP <- gdp |>  filter(year==max(year))
names <- unique(df_exp$country[!df_exp$iso3 %in% gdp$`Country Code`])
codes <- unique(df_exp$iso3[!df_exp$iso3 %in% gdp$`Country Code`])
years <- c(2019, 2024)
# r.gdp <- un_gdp$Value[un_gdp$`Country or Area` %in% names]

gdps <- un_gdp$Value[un_gdp$`Country or Area` %in% names]
# df_exp$country[(is.na(gdp$gdp))] <- names
# df_exp$country[is.na(df_exp$gdp)] <- c(25529, 21603, 13487, 5800, 6275, 12640) # value for Anguilla  for now
# unique(df_exp$country[!df_exp$country %in% gdp$`Country Name`])
# codes <- unique(df_exp$iso3[!df_exp$iso3 %in% gdp$`Country Code`])
# unique(world_bank$`Country Name`[world_bank$`Country Code` %in% codes])
# unique(world_bank$`Country Name`[world_bank$`Country Name` %in% names])

missing_gdp <- data.table(
  "Country Name" = names,
  "Country Code" = codes,
  "year" = years,
  "ppp" = NA,
  "exch" = NA,
  "exch_ppp" = NA,
  "r.gdp" = NA,
  "gdp" = gdps
)
gdp <- rbind(gdp, missing_gdp)

gdp <- gdp %>% mutate(ppp = ifelse(is.na(ppp), 1, ppp))

gdp |> 
  filter(is.na(gdp)) |> 
  distinct(`Country Name`, `Country Code`)

exch_ppp |> filter(`Country Code` == "INX")

# just drop this
gdp <- gdp %>%
  filter(!is.na(`Country Name`))

mis_gdp <- gdp |> 
  filter(is.na(gdp)) |> 
  distinct(`Country Name`, `Country Code`) |> 
  mutate(
    cntry = countrycode::countrycode(
      `Country Code`,
      origin = "iso3c",
      destination = "country.name"
    )
  ) |> 
  left_join(
    un_gdp |> 
      mutate(
        cntry = countrycode::countrycode(
          `Country or Area`,
          origin = "country.name",
          destination = "country.name"
        )
      ) |> 
      # filter(Year %in% c(2019, 2024)) |> 
      select(cntry, Year, Value),
    by = "cntry"
  )

gdp <- gdp |> 
  left_join(
    mis_gdp |> select(`Country Code`, year = Year, Value),
    by = c("Country Code", "year")
  ) |> 
  mutate(
    gdp = coalesce(gdp, Value)
  ) |> 
  select(-Value)

gdp |> 
  filter(is.na(gdp), year %in% c(2019, 2024)) |> 
  distinct(`Country Name`, `Country Code`, year)

# a <- !(df_exp$country %in% gdp$`Country Name`)
# df_2 <- df_exp %>% dplyr::filter(!country %in% gdp$`Country Name`)
# df_3 <- df_exp %>% dplyr::filter(!iso3 %in% gdp$`Country Code`)
GDP <- gdp |>
  filter(year == max(year)) |>
  select(iso3 = `Country Code`, gdp) |>
  distinct()

save(GDP, file = here("data/GDP1.RData")) 
names(tb_budget)
# budget data currently not being used in this analysis
tb_budget <- tb_budget[, c(
  "country",
  "iso2",
  "iso3",
  "iso_numeric",
  "g_whoregion",
  "year",
  "budget_cpp_dstb",
  "budget_cpp_mdr",
  "budget_cpp_tpt",
  "budget_cpp_xdr",
  "budget_fld",
  "budget_lab",
  "budget_mdrmgt",
  "budget_orsrvy",
  "budget_oth",
  "budget_patsup",
  "tx_dstb",
  "tx_mdr",
  "tx_tpt",
  "tx_xdr"
)]

tb_budget <- tb_budget %>%
  mutate(bdstb = rowSums(across(c(
    budget_fld, 
    budget_lab, 
    budget_mdrmgt, 
    budget_orsrvy, 
    budget_oth, 
    budget_patsup
  )), na.rm = TRUE))

budget <- c(
  'budget_cpp_dstb',
  'budget_cpp_mdr',
  'budget_cpp_tpt',
  'budget_cpp_xdr',
  'tx_dstb',
  'tx_mdr',
  'tx_tpt',
  'tx_xdr'
)

# selecting the relevant expenditure categories
expend <- c(
  'hcfvisit_dstb',
  'hcfvisit_mdr',
  'hosp_type_mdr',
  'hospd_dstb_dur',
  'hospd_dstb_prct',
  'hospd_mdr_dur',
  'hospd_mdr_prct',
  'exp_fld',
  'exp_lab',
  'exp_mdrmgt',
  'exp_prog',
  'exp_sld',
  'exp_staff',
  'exp_orsrvy',
  'exp_oth'
)

# take a look at variable definitions using the package getTBinR which can be installed using devtools::install_github("seabbs/getTBinR")
# getTBinR::search_data_dict(var = expend)

df_exp |> 
  filter(year %in% c(2019, 2024)) |> 
  group_by(iso3, year) |> 
  filter(n() > 1)

df_exp |> 
  filter(iso3 %in% c("MNE", "SRB"), year %in% c(2019, 2024)) |> 
  distinct()

df_exp |> 
  filter(iso3 %in% c("MNE", "SRB"), year %in% c(2019, 2024)) |> 
  # Drop columns where ALL values are NA for these 8 rows
  select(where(~ !all(is.na(.)))) |> 
  arrange(iso3, year)

# drop duplicates
df_exp <- df_exp |> 
  distinct(iso3, year, .keep_all = TRUE) 

tb_exp <- df_exp |> 
  select(
    country,
    iso2,
    iso3,
    iso_numeric,
    g_whoregion,
    year,
    hcfvisit_dstb,
    hcfvisit_mdr,
    hosp_type_mdr,
    hospd_dstb_dur,
    hospd_dstb_prct,
    hospd_mdr_dur,
    hospd_mdr_prct,
    exp_fld,
    exp_lab,
    exp_mdrmgt,
    exp_prog,
    exp_sld,
    exp_staff,
    exp_orsrvy,
    exp_patsup,
    exp_cpp_dstb,
    exp_cpp_mdr,
    exp_cpp_xdr,
    exp_cpp_tpt)

tb_budget <- tb_budget[year %in% c(2019, 2024)] 

tb_budget |> 
  filter(year %in% c(2019, 2024)) |> 
  summarise(n = n(), .by = c(iso3, year)) |> 
  filter(n > 1)

# drop duplicates
tb_budget <- tb_budget |> 
  distinct(iso3, year, .keep_all = TRUE) 

tb_exp <- tb_exp[year %in% c(2019, 2024)]
gdp <- data.table(gdp)
gdp <- gdp[year %in% c(2019, 2024), ]
tb_exp <- tb_budget %>%
  select(iso3, year, tx_dstb, tx_mdr, tx_xdr) %>%
  left_join(tb_exp, by = c("iso3", "year"))
gdp$iso3 <- gdp$`Country Code`

income_group$`Country Name`[
  income_group$`Country Name` == 'Venezuela, RB'
] <- 'Venezuela (Bolivarian Republic of)'
gdp <- income_group %>%
  select(`Country Name`, `Country Code`, IncomeGroup) %>%
  filter(`Country Code` %in% gdp$`Country Code`) %>%
  right_join(gdp, by = c('Country Name', 'Country Code'))

isos <- c("IDN", "MEA", "TMN", "NLD", "TUR", "PSE",
          "BES", "ANT", "SCG", "VIR", "WLF")

gdp |> 
  filter(`Country Code` %in% isos) 

# these countries do not have expenditure data in the WHO TB database
tb_exp |> 
  filter(iso3 %in% isos)

# gdp$gdp <- gdp$'2019'
length(unique(tb_exp$iso3))
length(unique(df$iso3))
setdiff(df$iso3, tb_exp$iso3)
setdiff(tb_exp$iso3, df$iso3)
tb_exp <- df %>%
  filter(year %in% c(2019, 2024)) %>%
  select(iso3, g_whoregion, year, e_inc_num, c_cdr) %>%
  left_join(tb_exp |> select(-g_whoregion), by = c("iso3", "year"))
tb_exp <- df_mdr %>%
  filter(year %in% c(2019, 2024)) %>%
  select(iso3, year, e_inc_rr_num) %>%
  left_join(tb_exp, by = c("iso3", "year"))
tb_exp <- gdp %>%
  select(iso3, year, r.gdp, gdp, ppp, exch_ppp) %>%
  left_join(tb_exp, by = c("iso3", "year"))

tb_exp |> 
  filter(is.na(g_whoregion)) |> 
  distinct(iso3, country)

isos_missing <- tb_exp |>
  filter(is.na(g_whoregion)) |>
  distinct(iso3, country) |>
  pull(iso3)

gdp |>
  filter(`Country Code` %in% isos_missing)|> 
  distinct(`Country Code`, `Country Name`)

# no recent incidence data for these countries in the WHO TB database
df |> 
  filter(iso3 %in% isos_missing) |>
  distinct(iso3, country, g_whoregion,
           year, e_inc_num, c_cdr)

tb_exp <- tb_exp |> 
  mutate(
    g_whoregion = case_when(
      iso3 == "ANT" ~ "AMR",
      iso3 == "SCG" ~ "EUR",
      TRUE ~ g_whoregion
    )
  )

tb_exp |> 
  filter(is.na(g_whoregion)) |> 
  distinct(iso3, country)

# search_data_dict(var = c("e_inc_num", "e_inc_rr_num"))#

df_dic |> filter(variable_name %in% c("e_inc_num", "e_inc_ds_num", "e_inc_rr_num"))
df_dic |> filter(grepl("e_inc", variable_name),
                 grepl("num", variable_name))

tb_exp |> 
  select(iso3, year, e_inc_num, e_inc_rr_num)
tb_exp <- tb_exp |> 
  mutate(
    e_inc_ds_num := ifelse(
      is.na(e_inc_num) & is.na(e_inc_rr_num),
      NA_real_,
      e_inc_num - e_inc_rr_num)
  )

tb_exp |> 
  select(iso3, year, e_inc_num, e_inc_ds_num, e_inc_rr_num)

# should probably use notifications data to calculate unit costs instead of incidence data
N <- fread(here("data/whotb/TB_notifications_2026-06-18.csv"))
load(here("data/HBC.Rdata"))
names(N)

nots <- N |> 
  filter(year >= 2018) |>
  select(iso3, g_whoregion, year, notifications=c_newinc, conf_rrmdr_tx, unconf_rrmdr_tx)


nots |>
  # filter(year %in% c(2019, 2024)) |>
  pivot_longer(
    cols = c(notifications, conf_rrmdr_tx, unconf_rrmdr_tx),
    names_to = "indicator",
    values_to = "value"
  ) |> 
  mutate(
    indicator = factor(indicator,
                       levels = c("notifications",
                                  "conf_rrmdr_tx",
                                  "unconf_rrmdr_tx")
                       )
    ) |>
  left_join(HBC, by = "iso3") |>
  filter(g.hbmdr == TRUE) |> 
  ggplot(aes(x = year, y = value, colour = indicator)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.5) +
  facet_wrap(~ iso3, scales = "free_y") +
  scale_x_continuous(breaks = unique(nots$year)) +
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

ggsave(here("figures/tests", "notifications_hbmdr.png"), 
       width = 10,
       height = 8, 
       units = "in", 
       dpi = 300)

nots |>
  filter(year %in% c(2019, 2024)) |>
  pivot_longer(
    cols = c(notifications, conf_rrmdr_tx, unconf_rrmdr_tx),
    names_to = "indicator",
    values_to = "value"
  ) |> 
  mutate(
    indicator = factor(indicator,
                       levels = c("notifications",
                                  "conf_rrmdr_tx",
                                  "unconf_rrmdr_tx")
    )
  ) |>
  left_join(HBC, by = "iso3") |>
  filter(g.hbmdr == TRUE) |> 
  ggplot(aes(x = year, y = value, colour = indicator)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.5) +
  facet_wrap(~ iso3, scales = "free_y") +
  scale_x_continuous(breaks = c(2019, 2024)) +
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
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)
  )

ggsave(here("figures/tests", "2019_2024_notifications_hbmdr.png"), 
       width = 10,
       height = 8, 
       units = "in", 
       dpi = 300)

nots |>
  filter(year >= 2019) |>
  pivot_longer(
    cols = c(notifications),
    names_to = "indicator",
    values_to = "value"
  ) |> 
  group_by(g_whoregion, year, indicator) |> 
  summarise(value = mean(value, na.rm = TRUE), .groups = "drop") |>
  ggplot(aes(x = year, y = value, colour = indicator)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.5) +
  facet_wrap(~ g_whoregion, scales = "free_y") +
  # scale_x_continuous(breaks = c(2019, 2024)) +
  scale_y_continuous(trans = "log10", labels = scales::comma) +
  labs(
    x = NULL,
    y = "Number treated (log scale)",
    colour = NULL
  ) +
  theme_bw() +
  theme(
    legend.position = "none",
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)
  )

ggsave(here("figures/tests", "g_whoregion_notifications.png"), 
       width = 10,
       height = 8, 
       units = "in", 
       dpi = 300)

cntry_nots <- nots |> 
  filter(year %in% c(2019, 2024)) |> 
  select(iso3, year, g_whoregion, notifications) |>
  pivot_wider(names_from = year, values_from = notifications) |>
  select(iso3, g_whoregion, old = `2019`, new = `2024`) |>
  mutate(
    diff = new - old,
    perc_diff = 100 * (new - old) / old,
    change = case_when(
      is.na(perc_diff) ~ NA_character_,
      abs(perc_diff) < 5  ~ "Minimal",
      abs(perc_diff) < 10 ~ "Small",
      abs(perc_diff) < 20 ~ "Moderate",
      abs(perc_diff) < 50 ~ "Large",
      TRUE ~ "Very large"
    )
  )

plot_data <- cntry_nots |>
  filter(is.finite(perc_diff)) |>
  group_by(g_whoregion) |>
  mutate(
    q1 = quantile(perc_diff, 0.25),
    q3 = quantile(perc_diff, 0.75),
    iqr = q3 - q1,
    lower = q1 - 1.5 * iqr,
    upper = q3 + 1.5 * iqr,
    outlier = perc_diff < lower | perc_diff > upper
  ) |>
  ungroup()

plot_data |>
  ggplot(aes(x = g_whoregion, y = perc_diff)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.15, alpha = 0.4) +
  geom_text_repel(
    data = filter(plot_data, outlier),
    aes(label = iso3),
    size = 3,
    max.overlaps = Inf
  ) +
  labs(
    x = "WHO region",
    y = "% change in notifications",
    title = ""
  ) +
  theme_minimal()

ggsave(
  here("figures/tests/perc_change_nots_by_region.png"),
  width = 10,
  height = 6
)

cntry_nots |>
  filter(is.finite(perc_diff)) |>
  ggplot(aes(x = reorder(iso3, perc_diff), y = perc_diff, group = g_whoregion)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_col() +
  facet_wrap(~ g_whoregion, scales = "free_x") +
  labs(
    x = "",
    y = "% change in notifications",
    title = ""
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1)
  )

ggsave(
  here("figures/tests/perc_change_nots_by_country.png"),
  width = 10,
  height = 6
)

# Missing rr data after 2019, fill with last observation carried forward
nots <- N |> 
  filter(year %in% c(2019, 2024)) |>
  select(iso3, year, notifications=c_newinc, conf_rrmdr_tx, unconf_rrmdr_tx) |> 
  arrange(iso3, year) |>
  group_by(iso3, year) |>
  mutate(
    prop_conf_rrmdr_tx = conf_rrmdr_tx / notifications,
    prop_unconf_rrmdr_tx = unconf_rrmdr_tx / notifications
  ) |>
  group_by(iso3) |>
  fill(prop_conf_rrmdr_tx, prop_unconf_rrmdr_tx, .direction = "down") |>
  mutate(
    rrmdr_tx = notifications * prop_conf_rrmdr_tx + notifications * prop_unconf_rrmdr_tx,
    dstb_tx = notifications - rrmdr_tx
  )  

nots |>
  pivot_longer(
    cols = c(notifications, dstb_tx, rrmdr_tx),
    names_to = "indicator",
    values_to = "value"
  ) |> 
  left_join(HBC, by = "iso3") |>
  filter(g.hbmdr == TRUE) |> 
  mutate(
    indicator = factor(indicator,
                       levels = c("notifications",
                                  "dstb_tx",
                                  "rrmdr_tx")
    )
    ) |>
  ggplot(aes(
    x = year,
    y = value,
    colour = indicator,
    group = indicator
  )) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.5) +
  facet_wrap(~ iso3, scales = "free_y") +
  scale_x_continuous(breaks = c(2019, 2024)) +
  labs(
    x = NULL,
    y = "Notifications",
    colour = NULL
  ) +
  theme_bw() +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1)
  )

ggsave(here("figures/tests", "2019_2024_notifications_hbmdr_imputed.png"), 
       width = 10,
       height = 8, 
       units = "in", 
       dpi = 300)
nots |> 
  select(iso3, year, notifications, dstb_tx, rrmdr_tx) |>
  summary()

nots |> 
  filter(any(dstb_tx < 0))

tb_exp <- tb_exp |> 
  left_join(nots, by = c("iso3", "year"))

names(tb_exp)[grepl("exp_", names(tb_exp))]
expenditures <- c(
  'exp_lab',
  'exp_staff',
  'exp_prog',
  'exp_orsrvy',
  'exp_patsup',
  'exp_mdrmgt'
)
resource.use <- c(
  'hcfvisit_dstb',
  'hospd_dstb_prct',
  'hospd_dstb_dur',
  'hcfvisit_mdr',
  'hospd_mdr_prct',
  'hospd_mdr_dur',
  'hosp_type_mdr'
)

df_dic |> filter(grepl("e_inc", variable_name),
                 grepl("num", variable_name))
incidence <- c('e_inc_ds_num', 'e_inc_rr_num')
# notifications <- c('nots_dstb', 'nots_mdrtb')
notifications <- c('notifications', 'dstb_tx', 'rrmdr_tx')
patients <- c('tx_dstb', 'tx_mdr', 'tx_xdr')
drugs <- c('exp_cpp_dstb', 'exp_cpp_mdr', 'exp_cpp_xdr', 'exp_cpp_tpt')
economics <- c("gdp", "ppp", "exch_ppp")

exp <- names(tb_exp)[grepl("exp_", names(tb_exp))]
exp <- exp[!grepl("_cpp", exp)]
# changes in epi, resource use and expenditure data for 2019 vs 2024 
# Combine variable vectors with category metadata
var_lookup <- tibble(
  metric = c(economics, notifications, incidence, 
             expenditures, resource.use, patients, drugs),
  category = c(
    rep("Economics", length(economics)),
    rep("Notifications", length(notifications)),
    rep("Incidence", length(incidence)),
    rep("Expenditures", length(expenditures)),
    rep("Resource Use", length(resource.use)),
    rep("Patients", length(patients)),
    rep("Drug Cost per Patient", length(drugs))
  )
)

# Reshape and compare 2019 vs 2024
names(tb_exp)
tb_exp |> 
  filter(year %in% c(2019, 2024)) |> 
  summarise(n = n(), .by = c(iso3, year)) |> 
  filter(n > 1)

comp_19_24 <- tb_exp |> 
  filter(year %in% c(2019, 2024)) |> 
  select(iso3, g_whoregion, year, any_of(var_lookup$metric)) |> 
  # 1. Pivot metrics to long format
  pivot_longer(
    cols = -c(iso3, g_whoregion, year),
    names_to = "metric",
    values_to = "val"
  ) |> 
  # 2. Convert character strings to numeric safely
  mutate(val = suppressWarnings(as.numeric(val))) |> 
  # 3. Collapse duplicate entries per iso3, year, metric (takes mean/sum)
  group_by(iso3, g_whoregion, year, metric) |> 
  summarise(val = mean(val, na.rm = TRUE), .groups = "drop") |> 
  # 4. Pivot years cleanly into separate columns
  pivot_wider(
    names_from = year,
    values_from = val,
    names_prefix = "yr_"
  ) |> 
  # 5. Calculate differences safely
  mutate(
    diff = yr_2024 - yr_2019,
    perc_diff = if_else(!is.na(yr_2019) & yr_2019 > 0, (yr_2024 - yr_2019) / yr_2019 * 100, NA_real_)
  ) |> 
  left_join(var_lookup, by = "metric") |> 
  mutate(
    category = factor(category, 
                      levels = c("Incidence","Notifications", "Economics",
                                 "Patients", "Resource Use", 
                                 "Expenditures", "Drug Cost per Patient"))
  )

# Aggregated global or regional median comparison by metric
comp_summary <- comp_19_24 |> 
  group_by(g_whoregion, category, metric) |> 
  summarise(
    median_2019 = median(yr_2019, na.rm = TRUE),
    median_2024 = median(yr_2024, na.rm = TRUE),
    pct_change  = (median_2024 - median_2019) / median_2019 * 100,
    .groups = "drop"
  )

# Plot median percentage changes across metric categories
ggplot(
  comp_summary |> filter(!category %in% c("Incidence", "Economics", "Patients") & !is.na(g_whoregion)), 
  aes(x = pct_change, y = reorder(metric, pct_change), fill = category)
) +
  geom_col(width = 0.7) + # Optional: adjust width for cleaner padding
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  # scales = "free_y" frees the axis levels; space = "free_y" adjusts facet panel heights proportionally
  facet_grid(category ~ g_whoregion, scales = "free_y", space = "free_y") +
  scale_x_continuous(labels = label_percent(scale = 1)) +
  # theme_minimal() +
  theme(
    legend.position = "none",
    strip.text.y = element_text(angle = 0) # Keeps category labels horizontal for readability
  ) +
  labs(
    title = "",
    subtitle = "",
    x = "Percentage Difference (%)",
    y = NULL
  )

ggsave(
  filename = here("figures/tests", "Median_Percentage_Change_TB_Metrics_2019_vs_2024.png"),
  width = 12, height = 8, dpi = 300
)

ggplot(
  comp_summary |> filter(!category %in% c("Incidence", "Economics", "Patients") & !is.na(g_whoregion)), 
  aes(x = pct_change, y = reorder(metric, pct_change), fill = category)
) +
  geom_col(width = 0.7) + # Optional: adjust width for cleaner padding
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  # scales = "free_y" frees the axis levels; space = "free_y" adjusts facet panel heights proportionally
  facet_grid(category ~ g_whoregion, scales = "free", space = "free_y") +
  scale_x_continuous(labels = label_percent(scale = 1)) +
  # theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1), 
    strip.text.y = element_text(angle = 0) # Keeps category labels horizontal for readability
  ) +
  labs(
    title = "",
    subtitle = "",
    x = "Percentage Difference (%)",
    y = NULL
  )

ggsave(
  filename = here("figures/tests", "Median_Percentage_Change_TB_Metrics_2019_vs_20242.png"),
  width = 12, height = 6, dpi = 300
)

# explore data
# missing.exp <- tb_exp %>% select(exp_lab,exp_staff, exp_prog, exp_orsrvy, exp_patsup, exp_mdrmgt)  %>%
#   gather(key = "key", value = "val") %>%
#   mutate(isna = is.na(val)) %>%
#   group_by(key) %>%
#   mutate(total = n()) %>%
#   group_by(key, total, isna) %>%
#   summarise(num.isna = n()) %>%
#   mutate(pct = num.isna / total * 100)
#
# levels <-
#   (missing.exp  %>% filter(isna == T) %>% arrange(desc(pct)))$key
#
# percentage.plot <- missing.exp %>%
#   ggplot() +
#   geom_bar(aes(x = reorder(key, desc(pct)),
#                y = pct, fill=isna),
#            stat = 'identity', alpha=0.8) +
#   scale_x_discrete(limits = levels) +
#   scale_fill_manual(name = "",
#                     values = c('steelblue', 'tomato3'), labels = c("Present", "Missing")) +
#   coord_flip() +
#   labs(title = "Percentage of missing values", x =
#          'Variable', y = "% of missing values")
#
# percentage.plot
# ggsave(plot=percentage.plot, filename = here('output','Missing NTP expenditures.png'), w=10,h=5, dpi = 600)
#
# row.plot <- tb_exp %>% select(expenditures) %>%
#   mutate(id = row_number()) %>%
#   gather(-id, key = "key", value = "val") %>%
#   mutate(isna = is.na(val)) %>%
#   ggplot(aes(key, id, fill = isna)) +
#   geom_raster(alpha=0.8) +
#   scale_fill_manual(name = "",
#                     values = c('steelblue', 'tomato3'),
#                     labels = c("Present", "Missing")) +
#   scale_x_discrete(limits = levels) +
#   labs(x = "Variable",
#        y = "Row Number", title = "Missing values in rows") +
#   coord_flip()
#
# row.plot
# ggsave(plot=row.plot, filename = here('output','Missing NTP expenditures1.png'), w=10,h=5, dpi = 600)
#
# missing.res.use <- tb_exp %>% select(resource.use) %>%
#   gather(key = "key", value = "val") %>%
#   mutate(isna = is.na(val)) %>%
#   group_by(key) %>%
#   mutate(total = n()) %>%
#   group_by(key, total, isna) %>%
#   summarise(num.isna = n()) %>%
#   mutate(pct = num.isna / total * 100)
#
# levels <-
#   (missing.res.use  %>% filter(isna == T) %>% arrange(desc(pct)))$key
#
# percentage.plot <- missing.res.use %>%
#   ggplot() +
#   geom_bar(aes(x = reorder(key, desc(pct)),
#                y = pct, fill=isna),
#            stat = 'identity', alpha=0.8) +
#   scale_x_discrete(limits = levels) +
#   scale_fill_manual(name = "",
#                     values = c('steelblue', 'tomato3'), labels = c("Present", "Missing")) +
#   coord_flip() +
#   labs(title = "Percentage of missing values", x =
#          'Variable', y = "% of missing values")
#
# percentage.plot
# ggsave(plot=percentage.plot, filename = here('output','Missing resource use.png'), w=10,h=5, dpi = 600)
#
# row.plot <- tb_exp %>% select(resource.use) %>%
#   mutate(id = row_number()) %>%
#   gather(-id, key = "key", value = "val") %>%
#   mutate(isna = is.na(val)) %>%
#   ggplot(aes(key, id, fill = isna)) +
#   geom_raster(alpha=0.8) +
#   scale_fill_manual(name = "",
#                     values = c('steelblue', 'tomato3'),
#                     labels = c("Present", "Missing")) +
#   scale_x_discrete(limits = levels) +
#   labs(x = "Variable",
#        y = "Row Number", title = "Missing values in rows") +
#   coord_flip()
#
# row.plot
# ggsave(plot=row.plot, filename = here('output','Missing resource use1.png'), w=10,h=5, dpi = 600)

# summary(tb_exp %>% select(expenditures))
# sum(complete.cases(tb_exp %>% select(expenditures)))
exp_complete <- tb_exp %>%
  drop_na(exp_lab, exp_staff, exp_prog, exp_orsrvy, exp_patsup, exp_mdrmgt)
exp_complete <- setDT(exp_complete)
#
# summary(tb_exp %>% select(resource.use))
# sum(complete.cases(tb_exp %>% select(resource.use)))

# impute resource use - impute missing data with mean by WHO Region
names(tb_exp)
# summary(tb_exp %>% select(expenditures))
summary(tb_exp %>% select(all_of(resource.use)))

tb_exp |> 
  filter(hcfvisit_dstb > 200) |>
  select(iso3, all_of(resource.use))

tb_exp |> 
  group_by(g_whoregion) |>
  summarise(across(all_of(resource.use), ~mean(.x, na.rm = TRUE)))

tb_exp |> 
  filter(is.na(g_whoregion)) |> 
  distinct(iso3, country)

tb_exp <- tb_exp %>%
  mutate(
    hcfvisit_dstb = ifelse(hcfvisit_dstb > 500, 180, hcfvisit_dstb),
  )

summary(tb_exp %>% select(all_of(patients)))

# tb_exp |> filter(tx_dstb > 100000) |> select(iso3, country, all_of(patients))

summary(tb_exp %>% select(all_of(drugs)))

resources_complete <- tb_exp %>%
filter(year == max(year))
resources_complete <- resources_complete %>%
  group_by(g_whoregion) %>%
  mutate(across(
    all_of(c(resource.use, drugs)),
    ~ ifelse(is.na(.x), mean(.x, na.rm = TRUE), .x)
  )) %>%
  ungroup()

# summary(tb_exp %>% drop_na(hcfvisit_dstb, hospd_dstb_prct, hospd_dstb_dur, hcfvisit_mdr, hospd_mdr_prct, hospd_mdr_dur, hosp_type_mdr) %>% select(resource.use))
# summary(resources_complete %>% select(resource.use))

# (tb_exp %>% filter(across(resource.use, ~is.na(.x))) %>% filter(is.na(g_whoregion)) %>% select(iso3, iso2, country, g_whoregion))

# TODO: not sure why i'm doing this
resources_complete <- resources_complete %>%
  drop_na(
    hcfvisit_dstb,
    hospd_dstb_prct,
    hospd_dstb_dur,
    hcfvisit_mdr,
    hospd_mdr_prct,
    hospd_mdr_dur,
    hosp_type_mdr
  )
# sum(complete.cases(resources_complete %>% select(resource.use)))
resources_complete <- setDT(resources_complete)

# WHO-CHOICE country-specific costs for inpatient and outpatient health service delivery
# Based on https://resource-allocation.biomedcentral.com/articles/10.1186/s12962-018-0095-x
# Values of variables used for prediction of the unit cost
# Ownership is set to public provider; location is set to urban location for outpatient care

# Inpatient care
admission.l3 <- 4971
admission.l4.5 <- 14028
occupancy.l3 <- 0.756
occupancy.l4.5 <- 0.810
a.los.l3 <- 7.14
a.los.l4.5 <- 9.75

# Total outpatient visits per facility per year (p80)
opd.vsts.l1 <- 67656
opd.vsts.l2 <- 46434
opd.vsts.l3 <- 93739
opd.vsts.l4.5 <- 281156

# Visits per provider per day (p80)
vsts.per.provider.fl1 <- 8.96
vsts.per.provider.fl2 <- 9.52
vsts.per.provider.fl3 <- 3.22
vsts.per.provider.fl4.5 <- 2.36

# Regression coefficients and 95% confidence interval: natural log of cost per outpatient visit expressed in 2007
gdppc.opd <- 0.865
gdppc.opd.lo <- 0.826
gdppc.opd.hi <- 0.905
visits <- -0.0142
visits.lo <- -0.0272
visits.hi <- -0.00119
vsts.per.provider <- -0.0412
vsts.per.provider.lo <- -0.0578
vsts.per.provider.hi <- -0.0246
urban.opd <- 0.352
urban.opd.lo <- 0.268
urban.opd.hi <- 0.435
public.opd <- -0.290
public.opd.lo <- -0.330
public.opd.hi <- -0.249
private.opd <- 0.0532
private.opd.lo <- 0.00479
private.opd.hi <- 0.102
level.2 <- 0.208
level.2.lo <- 0.144
level.2.hi <- 0.271
level.3 <- 0.304
level.3.lo <- 0.213
level.3.hi <- 0.395
level.4 <- 0.348
level.4.lo <- 0.279
level.4.hi <- 0.417
Colombia.opd <- 0.628
Colombia.opd.lo <- 0.542
Colombia.opd.hi <- 0.713
Brazil.opd <- -1.563
Brazil.opd.lo <- -1.656
Brazil.opd.hi <- -1.470
Brazil.level.3 <- -0.245
Brazil.level.3.lo <- -0.337
Brazil.level.3.hi <- -0.153
constant.opd <- -4.534
constant.opd.lo <- -4.797
constant.opd.hi <- -4.271

# Calculate OPD visit unit costs (Mean, Low, High, and SD)
resources_complete[, `:=`(
  # 1. Mean Cost
  c_opd.m = exp(
    constant.opd +
      gdppc.opd * log(gdp) +
      visits * log(opd.vsts.l1) +
      vsts.per.provider * log(vsts.per.provider.fl1) +
      public.opd
  ),
  
  # 2. Low Estimate
  c_opd.lo = exp(
    constant.opd.lo + 
      gdppc.opd.lo * log(gdp) + 
      visits.lo * log(opd.vsts.l1) + 
      vsts.per.provider.lo * log(vsts.per.provider.fl1) + 
      public.opd.lo
  ),
  
  # 3. High Estimate
  c_opd.hi = exp(
    constant.opd.hi +
      gdppc.opd.hi * log(gdp) +
      visits.hi * log(opd.vsts.l1) +
      vsts.per.provider.hi * log(vsts.per.provider.fl1) +
      public.opd.hi
  )
)]

# Inpatient care

# Total inpatient admissions per facility per year (p80)
admission.l3 <- 4971
admission.l4.5 <- 14028

# Bed occupancy rate (p80)
occupancy.l3 <- 0.756
occupancy.l4.5 <- 0.810

# Average length of stay, inpatient (p80)
a.los.l3 <- 7.14
a.los.l4.5 <- 9.75

# Regression coefficients and 95% confidence interval: natural log of cost per inpatient bed day expressed in 2007
gdppc.ipd <- 1.192
gdppc.ipd.lo <- 1.111
gdppc.ipd.hi <- 1.272
occupancy <- -0.0201
occupancy.lo <- -0.0340
occupancy.hi <- -0.00623
a.los <- -0.600
a.los.lo <- -0.649
a.los.hi <- -0.550
admissions <- 0.0252
admissions.lo <- 0.00471
admissions.hi <- 0.0457
district <- -0.204
district.lo <- -0.275
district.hi <- -0.132
teaching <- 0.257
teaching.lo <- 0.163
teaching.hi <- 0.351
public.ipd <- -0.144
public.ipd.lo <- -0.182
public.ipd.hi <- -0.107
private.ipd <- 0.110
private.ipd.lo <- 0.0710
private.ipd.hi <- 0.148
Brazil.ipd <- -1.638
Brazil.ipd.lo <- -1.694
Brazil.ipd.hi <- -1.583
constant.ipd <- -4.277
constant.ipd.lo <- -5.035
constant.ipd.hi <- -3.519

# TODO: To consider using data on hospital type used for MRD-TB hospitalization
# getTBinR::search_data_dict('hosp_type_mdr')
# table(tb_exp$g_whoregion,tb_exp$hosp_type_mdr)

# IPD stay unit costs
# Calculate IPD admission unit costs (Mean, Low, High, and SD)
resources_complete <- resources_complete %>%
  mutate(
    # 1. Mean Cost
    c_ipd.m = exp(
      constant.ipd +
        gdppc.ipd * log(gdp) +
        occupancy * log(occupancy.l3) +
        a.los * log(a.los.l3) +
        admissions * log(admission.l3) +
        district +
        public.ipd +
        Brazil.ipd
    ),
    
    # 2. Low Estimate
    c_ipd.lo = exp(
      constant.ipd.lo +
        gdppc.ipd.lo * log(gdp) +
        occupancy.lo * log(occupancy.l3) +
        a.los.lo * log(a.los.l3) +
        admissions.lo * log(admission.l3) +
        district.lo +
        public.ipd.lo +
        Brazil.ipd.lo
    ),
    
    # 3. High Estimate
    c_ipd.hi = exp(
      constant.ipd.hi +
        gdppc.ipd.hi * log(gdp) +
        occupancy.hi * log(occupancy.l3) +
        a.los.hi * log(a.los.l3) +
        admissions.hi * log(admission.l3) +
        district.hi +
        public.ipd.hi +
        Brazil.ipd.hi
    ),
    
    # 4. Standard Deviation
    c_ipd.sd = (c_ipd.hi - c_ipd.lo) / 4
  )

# OPD visit costs for DSTB
resources_complete[, c.opd_dstb.m := hcfvisit_dstb * c_opd.m]
resources_complete[, c.opd_dstb.lo := hcfvisit_dstb * c_opd.lo]
resources_complete[, c.opd_dstb.hi := hcfvisit_dstb * c_opd.hi]
resources_complete[, c.opd_dstb.sd := (c.opd_dstb.hi - c.opd_dstb.lo) / 4]

# OPD visit costs for MDRTB
resources_complete[, c.opd_mdrtb.m := hcfvisit_mdr * c_opd.m]
resources_complete[, c.opd_mdrtb.lo := hcfvisit_mdr * c_opd.lo]
resources_complete[, c.opd_mdrtb.hi := hcfvisit_mdr * c_opd.hi]
resources_complete[, c.opd_mdrtb.sd := (c.opd_mdrtb.hi - c.opd_mdrtb.lo) / 4]

# IPD stay costs for DSTB
resources_complete[,
                   c.ipd_dstb.m := hospd_dstb_prct / 100 * hospd_dstb_dur * c_ipd.m
]
resources_complete[,
                   c.ipd_dstb.lo := hospd_dstb_prct / 100 * hospd_dstb_dur * c_ipd.lo
]
resources_complete[,
                   c.ipd_dstb.hi := hospd_dstb_prct / 100 * hospd_dstb_dur * c_ipd.hi
]
resources_complete[, c.ipd_dstb.sd := (c.ipd_dstb.hi - c.ipd_dstb.lo) / 4]

# IPD stay costs for MDRTB
resources_complete[,
                   c.ipd_mdrtb.m := hospd_mdr_prct / 100 * hospd_mdr_dur * c_ipd.m
]
resources_complete[,
                   c.ipd_mdrtb.lo := hospd_mdr_prct / 100 * hospd_mdr_dur * c_ipd.lo
]
resources_complete[,
                   c.ipd_mdrtb.hi := hospd_mdr_prct / 100 * hospd_mdr_dur * c_ipd.hi
]
resources_complete[, c.ipd_mdrtb.sd := (c.ipd_mdrtb.hi - c.ipd_mdrtb.lo) / 4]

summary(resources_complete)

# Drug costs
resources_complete[,
                   c('cpp_dstb', 'cpp_mdr', 'cpp_xdr', 'cpp_tpt') := .(
                     exp_cpp_dstb,
                     exp_cpp_mdr,
                     exp_cpp_xdr,
                     exp_cpp_tpt
                   )
]
resources_complete[
  cpp_mdr > 50000,
  .(iso3, country, cpp_dstb, cpp_mdr, cpp_xdr, cpp_tpt)
]

names(tb_exp)
tb_exp |>
  filter(country == 'Marshall Islands') |>
  select(
    iso3,
    country,
    exp_lab,
    exp_staff,
    exp_prog,
    exp_orsrvy,
    exp_patsup,
    tx_dstb,
    tx_mdr,
    tx_xdr,
    exp_mdrmgt,
    exp_cpp_dstb,
    exp_cpp_mdr,
    exp_cpp_xdr,
    exp_cpp_tpt
  )

# these look extremely high
resources_complete %>%
  select(country, iso3, g_whoregion, cpp_dstb, cpp_mdr, cpp_xdr, cpp_tpt) %>%
  pivot_longer(
    cols = c(cpp_dstb, cpp_mdr, cpp_xdr, cpp_tpt),
    names_to = "drug_type",
    values_to = "cost"
  ) %>%
  filter(cost > 20000)

names(tb_exp)
tb_exp |>
  filter(country == 'Marshall Islands') |>
  select(
    iso3,
    country,
    exp_lab,
    exp_staff,
    exp_prog,
    exp_orsrvy,
    exp_patsup,
    tx_dstb,
    tx_mdr,
    tx_xdr,
    exp_mdrmgt,
    exp_cpp_dstb,
    exp_cpp_mdr,
    exp_cpp_xdr,
    exp_cpp_tpt
  )

# Define the threshold for extreme values (e.g., 20000)
extreme_threshold <- 100000 # not doing anything for now

# First replace extreme values with NA, then replace NAs with regional mean
resources_complete <- resources_complete %>%
  mutate(across(
    c(cpp_dstb, cpp_mdr, cpp_xdr, cpp_tpt),
    ~ ifelse(.x > extreme_threshold, NA, .x)
  )) %>%
  group_by(g_whoregion) %>%
  mutate(across(
    c(cpp_dstb, cpp_mdr, cpp_xdr, cpp_tpt),
    ~ ifelse(is.na(.x), mean(.x, na.rm = TRUE), .x)
  )) %>%
  ungroup()

# check
resources_complete %>%
  select(country, iso3, g_whoregion, cpp_dstb, cpp_mdr, cpp_xdr, cpp_tpt) %>%
  pivot_longer(
    cols = c(cpp_dstb, cpp_mdr, cpp_xdr, cpp_tpt),
    names_to = "drug_type",
    values_to = "cost"
  ) %>%
  filter(cost > 20000)

# NTP programme costs

# Correction for Russia as described in the Global TB report 2019
exp_complete <- exp_complete %>%
  filter(year == max(year)) %>%
  mutate(
    # 1. Update exp_mdrmgt FIRST using original lab/staff values for Russian Federation
    exp_mdrmgt = ifelse(
      country == 'Russian Federation',
      exp_mdrmgt + (exp_lab * 71 / 100) + (exp_staff * 71 / 100),
      exp_mdrmgt
    ),
    
    # 2. Now safely scale down exp_lab and exp_staff
    exp_lab = ifelse(
      country == 'Russian Federation',
      exp_lab * 29 / 100,
      exp_lab
    ),
    exp_staff = ifelse(
      country == 'Russian Federation',
      exp_staff * 29 / 100,
      exp_staff
    ),
    
    # 3. Calculate DSTB program costs across specific columns
    exp_dstb = rowSums(across(c(exp_lab, exp_prog, exp_staff, exp_orsrvy, exp_patsup)), na.rm = TRUE),
    
    # 4. Calculate MDRTB program costs
    exp_mdrtb = rowSums(across(c(exp_mdrmgt)), na.rm = TRUE)
  )

# DSTB & MDRTB programme unit costs (dividing total costs by number of patients treated)
# Currently using Number of patients expected to start drug-susceptible TB treatment
# exp_complete[, exp_dstb := exp_dstb / e_inc_ds_num]
# exp_complete[, exp_mdrtb := exp_mdrtb / e_inc_rr_num]

# plot estimate vs notifications
tb_exp |>
  ggplot(aes(x = notifications, y = e_inc_num)) +
  geom_point() +
  geom_abline(slope = 1, intercept = 0, color = "red") +
  facet_grid(. ~ year, scales = "free") +
  # scale_x_log10() +
  # scale_y_log10() +
  labs(x = "WHO notifications (new and relapse cases)",
       y = "WHO estimates (new and relapse cases)",
       title = "Comparison of WHO TB notifications and estimates (2024)",
       subtitle = "Log-log scale") +
  theme_minimal()

tb_exp |>
  pivot_longer(c(notifications, e_inc_num),
               names_to = "version",
               values_to = "value") |>
  filter(value < 200000) |> 
  ggplot(aes(value, fct_reorder(iso3, value, max))) +
  geom_line(aes(group = iso3), colour = "grey70") +
  geom_point(aes(colour = version), size = 2.5) +
  labs(
    x = "Notifications / estimates",
    y = NULL,
    colour = NULL
  ) +
  theme_minimal()

tb_exp |>
  ggplot(aes(x = notifications, y = e_inc_num*(c_cdr/100))) +
  geom_point() +
  geom_abline(slope = 1, intercept = 0, color = "red") +
  facet_grid(. ~ year, scales = "free") +
  # scale_x_log10() +
  # scale_y_log10() +
  labs(x = "WHO notifications (new and relapse cases)",
       y = "WHO estimates (new and relapse cases)",
       title = "Comparison of WHO TB notifications and estimates (2024)",
       subtitle = "Log-log scale") +
  theme_minimal()

tb_exp |>
  mutate(
    nots = e_inc_num*(c_cdr/100)
  ) |> 
  pivot_longer(c(notifications, nots),
               names_to = "version",
               values_to = "value") |>
  filter(value < 200000) |> 
  ggplot(aes(value, fct_reorder(iso3, value, max))) +
  geom_line(aes(group = iso3), colour = "grey70") +
  geom_point(aes(colour = version), size = 2.5) +
  labs(
    x = "Notifications / estimates",
    y = NULL,
    colour = NULL
  ) +
  theme_minimal()

# correction for cases detected and reported (c_cdr) 
exp_complete[, exp_dstb := exp_dstb / e_inc_ds_num*(c_cdr/100)]
exp_complete[, exp_mdrtb := exp_mdrtb / e_inc_rr_num*(c_cdr/100)]


# Drugs are excluded
# exp_complete[,dstb_drugs:=exp_fld]
# exp_complete[,mdrtb_drugs:=exp_sld]
# exp_complete[,xdr_drugs:=exp_cpp_xdr]
# exp_complete[,tpt_drugs:=exp_cpp_tpt]

names(exp_complete)
length(unique(exp_complete$iso3))
# 1. Isolate drug tracking metrics
drugs <- exp_complete %>%
  filter(year == max(year)) %>%
  select(
    country,
    iso3,
    g_whoregion,
    gdp,
    year,
    dstb = exp_cpp_dstb,
    mdrtb = exp_cpp_mdr,
    xdr = exp_cpp_xdr,
    tpt = exp_cpp_tpt
  ) %>%
  distinct()

# Print out unique country count for verification
print(n_distinct(drugs$iso3))

# 2. Isolate program costs and safely scrub numeric anomalies (Infinite / NaN values)
prog_costs <- exp_complete %>%
  filter(year == max(year)) %>%
  select(
    country,
    iso3,
    g_whoregion,
    gdp,
    tx_dstb,
    tx_mdr,
    tx_xdr,
    exp_dstb,
    exp_mdrtb,
    e_inc_ds_num,
    e_inc_rr_num
  ) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.infinite(.x) | is.nan(.x), 0, .x)))

# View summary of program costs
prog_costs %>% 
  select(exp_dstb, exp_mdrtb) %>% 
  summary()

# 3. Extract infrastructure and care component tracking metrics
care_costs <- resources_complete %>%
  select(
    country,
    iso3,
    g_whoregion,
    gdp,
    tx_dstb,
    tx_mdr,
    tx_xdr,
    c.opd_dstb.m,
    c.ipd_dstb.m,
    c.opd_mdrtb.m,
    c.ipd_mdrtb.m,
    cpp_dstb,
    cpp_mdr,
    cpp_xdr,
    cpp_tpt,
    e_inc_ds_num,
    e_inc_rr_num
  )

summary(
  care_costs %>%
    select(
      c.opd_dstb.m,
      c.ipd_dstb.m,
      c.opd_mdrtb.m,
      c.ipd_mdrtb.m,
      cpp_dstb,
      cpp_mdr,
      cpp_xdr,
      cpp_tpt,
    )
)

# NTP program cost regression fitting - to be used for countries with missing expenditure data
ntpcst <- prog_costs %>%
  select(
    country,
    g_whoregion,
    e_inc_ds_num,
    e_inc_rr_num,
    gdp,
    exp_dstb,
    exp_mdrtb
  )
summary(ntpcst %>% select(exp_dstb, exp_mdrtb))

exp <- c('exp_dstb', 'exp_mdrtb')
# (ntpcst %>% filter(across(exp, ~is.na(.x))))

ntpcst <- ntpcst[!(exp_dstb == 0)]
ntpcst <- ntpcst[!(exp_mdrtb == 0)]
ntpcst <- ntpcst %>% gather(tb, ntpexp, exp_dstb, exp_mdrtb)
ntpcst <- setDT(ntpcst)
ntpcst[, log.gdp := log(gdp)]
ntpcst[, log.ntpcst := log(ntpexp)]
ntpcst[, tb := ifelse(tb == 'exp_dstb', 'dstb', 'mdrtb')]
tb <- c('dstb', 'mdrtb')
plot.labels <- c(
  dstb = 'Drug-susceptible TB (DS TB)',
  mdrtb = 'Multidrug-resistant TB (MDR TB)'
)


ntpcst <- ntpcst[!is.na(log.ntpcst)]
ntpcst <- ntpcst[!(log.ntpcst == 'Inf')]

# Log-Log linear regression
# Relationship between gdp and costs “look more normal” after transformation.
# The relationship between the log transformed variables is more linear

# log(cost) = β0 + β1. log(gdp)
llr.ntpcst <- lm(log.ntpcst ~ log.gdp, ntpcst)
llr.ntpcst.dstb <- lm(log.ntpcst ~ log.gdp, subset(ntpcst, tb == 'dstb'))
llr.ntpcst.mdrtb <- lm(log.ntpcst ~ log.gdp, subset(ntpcst, tb == 'mdrtb'))
# summary(llr.ntpcst.dstb)
# summary(llr.ntpcst.mdrtb)

# Ploting the log-log regression model results in the original scales
# ==========================================
# 1. DATA PREPARATION & PREDICTIONS BY TYPE
# ==========================================

# Assuming you have two models: llr.ntpcst.dstb and llr.ntpcst.mdrtb
# We split ntpcst, map them to their respective models via augment(), and bind them back.

ntp_dstb <- ntpcst %>%
  filter(tb == "dstb") %>%
  augment(llr.ntpcst.dstb, data = ., interval = "confidence") %>%
  mutate(
    gdp1   = exp(log.gdp), # original scale x from model
    cstntp = exp(.fitted), # predicted y
    lwr    = exp(.lower),  # confidence intervals
    upr    = exp(.upper)
  )

ntp_mdrtb <- ntpcst %>%
  filter(tb == "mdrtb") %>%
  augment(llr.ntpcst.mdrtb, data = ., interval = "confidence") %>%
  mutate(
    gdp1   = exp(log.gdp), 
    cstntp = exp(.fitted), 
    lwr    = exp(.lower),  
    upr    = exp(.upper)
  )

# Combine the stratified datasets back together
ntp.data <- bind_rows(ntp_dstb, ntp_mdrtb)


# ==========================================
# 2. PLOTTING THE RESULTS
# ==========================================

plot <- ggplot(ntp.data, aes(x = gdp, y = ntpexp)) +
  geom_jitter(alpha = 0.5) +
  
  # Regression Line (using local aesthetics to override master y = ntpexp)
  geom_line(
    aes(y = cstntp),
    color = viridis::viridis(1, end = 0),
    linewidth = 0.7
  ) +
  
  # Confidence Interval Ribbon
  geom_ribbon(
    aes(ymin = lwr, ymax = upr), 
    alpha = 0.15
  ) +
  
  # Facet by TB type with independent scales
  facet_wrap(
    ~tb, 
    scales = "free", 
    labeller = labeller(tb = plot.labels)
  ) +
  
  # Log Scales and Formatting
  scale_x_continuous(
    trans = 'log2',
    labels = comma,
    breaks = c(100, 500, 1000, 5000, 10000, 20000, 50000, 150000)
  ) +
  scale_y_continuous(
    trans = 'log2',
    labels = comma,
    breaks = c(100, 500, 1000, 5000, 10000, 20000)
  ) +
  
  # Styling
  ggthemes::theme_base() +
  labs(
    x = "GDP per capita (2020 US$, log scale)",
    y = "Cost per patient treated (2020 US$, log scale)"
  )

# Display the plot
print(plot)

# ggsave(plot=plot, filename = here('output','NTP prog costs.png'), w=10,h=5, dpi = 600)

# Health care cost regression fitting - to be used for countries with missing opd/ipd data
tbcst.care <- care_costs %>%
  select(
    country,
    g_whoregion,
    e_inc_ds_num,
    e_inc_rr_num,
    gdp,
    c.opd_dstb.m,
    c.opd_mdrtb.m,
    c.ipd_dstb.m,
    c.ipd_mdrtb.m,
    cpp_dstb,
    cpp_mdr,
    cpp_xdr,
    cpp_tpt
  )
summary(
  tbcst.care %>%
    select(
      c.opd_dstb.m,
      c.opd_mdrtb.m,
      c.ipd_dstb.m,
      c.ipd_mdrtb.m,
      cpp_dstb,
      cpp_mdr,
      cpp_xdr,
      cpp_tpt
    )
)

care <- c(
  'gdp',
  'c.opd_dstb.m',
  'c.opd_mdrtb.m',
  'c.ipd_dstb.m',
  'c.ipd_mdrtb.m',
  'cpp_dstb',
  'cpp_mdr',
  'cpp_xdr',
  'cpp_tpt'
)
# (tbcst.care %>% filter(across(care, ~is.na(.x))))

tbcst.care <- tbcst.care %>% filter_at(vars(care), all_vars((.) != 0))
tbcst.care <- tbcst.care %>%
  mutate_at(care, list(log = ~ log(.)))

tb <- c(
  'dstb.opd',
  'mdrtb.opd',
  'dstb.ipd',
  'mdrtb.ipd',
  'cpp_dstb',
  'cpp_mdr',
  'cpp_xdr',
  'cpp_tpt'
)
plot.labels <- c(
  dstb.opd = 'Drug-susceptible TB (DS TB), OPD',
  mdrtb.opd = 'Multidrug-resistant TB (MDR TB), OPD',
  dstb.ipd = 'Drug-susceptible TB (DS TB), IPD',
  mdrtb.ipd = 'Multidrug-resistant TB (MDR TB), IPD',
  cpp_dstb = 'Drug-susceptible TB (DS TB), Drugs',
  cpp_mdr = 'Multidrug-resistant TB (MDR TB), Drugs',
  cpp_xdr = 'Extensively drug-resistant TB (XDR TB), Drugs',
  cpp_tpt = 'Tuberculosis preventive treatment (TPT), Drugs'
)
tbcst.care <- tbcst.care %>%
  gather(
    tb,
    log.cost,
    c.opd_dstb.m_log,
    c.opd_mdrtb.m_log,
    c.ipd_dstb.m_log,
    c.ipd_mdrtb.m_log,
    cpp_dstb_log,
    cpp_mdr_log,
    cpp_xdr_log,
    cpp_tpt_log
  )
tbcst.care <- setDT(tbcst.care)
tbcst.care <- tbcst.care[!is.na(log.cost)]
tbcst.care <- tbcst.care[!(log.cost == 'Inf')]

# Log-Log linear regression
# Relationship between gdp and costs “look more normal” after transformation.
# The relationship between the log transformed variables is more linear

# log(cost) = β0 + β1. log(gdp)
llr.carecst <- lm(log.cost ~ gdp_log, tbcst.care)
llr.carecst.dstb.opd <- lm(
  log.cost ~ gdp_log,
  subset(tbcst.care, tb == 'c.opd_dstb.m_log')
)
llr.carecst.mdrtb.opd <- lm(
  log.cost ~ gdp_log,
  subset(tbcst.care, tb == 'c.opd_mdrtb.m_log')
)
llr.carecst.dstb.ipd <- lm(
  log.cost ~ gdp_log,
  subset(tbcst.care, tb == 'c.ipd_dstb.m_log')
)
llr.carecst.mdrtb.ipd <- lm(
  log.cost ~ gdp_log,
  subset(tbcst.care, tb == 'c.ipd_mdrtb.m_log')
)
llr.carecst.dstb.drugs <- lm(
  log.cost ~ gdp_log,
  subset(tbcst.care, tb == 'cpp_dstb_log')
)
llr.carecst.mdrtb.drugs <- lm(
  log.cost ~ gdp_log,
  subset(tbcst.care, tb == 'cpp_mdr_log')
)
llr.carecst.xdr.drugs <- lm(
  log.cost ~ gdp_log,
  subset(tbcst.care, tb == 'cpp_xdr_log')
)
llr.carecst.tpt.drugs <- lm(
  log.cost ~ gdp_log,
  subset(tbcst.care, tb == 'cpp_tpt_log')
)
# summary(llr.carecst.dstb.opd)
# summary(llr.carecst.mdrtb.opd)
# summary(llr.carecst.dstb.ipd)
# summary(llr.carecst.mdrtb.ipd)

# Ploting the log-log regression model results in the original scales
care.data = data.table(
  x = exp(llr.carecst$model$gdp_log),
  y = exp(predict(llr.carecst)),
  lwr = exp(predict(llr.carecst, interval = "confidence")[, 2]),
  upr = exp(predict(llr.carecst, interval = "confidence")[, 3])
)

names(care.data) <- c("gdp1", "care.cost", 'lwr', 'upr')
care.data <- cbind(tbcst.care, care.data)

care.data <- care.data %>% mutate(tb = factor(tb))
care.data <- care.data %>%
  mutate(
    tb = recode_factor(
      tb,
      'c.opd_dstb.m_log' = 'dstb.opd',
      'c.opd_mdrtb.m_log' = 'mdrtb.opd',
      'c.ipd_dstb.m_log' = 'dstb.ipd',
      'c.ipd_mdrtb.m_log' = 'mdrtb.ipd',
      'cpp_dstb_log' = 'cpp.dstb',
      'cpp_mdr_log' = 'cpp.mdr',
      'cpp_xdr_log' = 'cpp.xdr',
      'cpp_tpt_log' = 'cpp.tpt'
    )
  )
plot <- ggplot(care.data, aes(x = gdp, y = exp(log.cost))) +
  geom_jitter() +
  # geom_point(aes(size=tx_mdr+tx_xdr, fill=g_whoregion), alpha = 0.75, shape = 21) +
  # geom_smooth(span   = 1,    color = viridis(1, begin = 0.6), se = FALSE, linetype =
  #               "dashed")  +
  geom_line(
    data = care.data,
    aes(x = gdp, y = care.cost),
    color = viridis::viridis(1, end = 0),
    size = 0.7
  ) +
  geom_ribbon(data = care.data, aes(ymin = lwr, ymax = upr), alpha = .15) +
  scale_x_continuous(
    trans = 'log2',
    labels = comma,
    breaks = c(100, 500, 1000, 5000, 10000, 20000, 50000, 150000)
  ) +
  scale_y_continuous(
    trans = 'log2',
    labels = comma,
    breaks = c(100, 1000, 5000, 20000)
  ) +
  facet_wrap(~tb, scales = "free_y", labeller = labeller(tb = plot.labels)) +
  ggthemes::theme_base() +
  # ggthemes::theme_economist_white() +
  labs(
    x = "GDP per capita (2020 US$, log scale)",
    y = "Cost per patient treated (2020 US$, log scale)"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, vjust = 0.5, hjust = 0.4),
    text = element_text(size = 14)
  )
# plot
# ggsave(plot=plot, filename = here('output','TB care costs1.png'), w=10,h=5, dpi = 600)

write.csv(resources_complete, here('outdata','resources_complete_new.csv'), row.names = FALSE)
write.csv(prog_costs, here('outdata','prog_costs_new.csv'), row.names = FALSE)
