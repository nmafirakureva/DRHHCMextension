rm(list = ls())
library(here)
library(data.table)
library(haven)
library(ggplot2)
library(future.apply)
library(parallel)

dta2dt <- function(x) as.data.table(read_dta(x)) #utility function

## see MAP file for mapping
varz <- c(
  'hhid', #id
  'hv000', #country code and phase
  'hv005', #weight
  'hv007', #year
  'hv012', #n usual hh member
  'hv013', #de facto hh members
  'hv014', #n usual 0-5 hh members
  'hv021', #cluster id
  'hv022', #strata var
  'hv025' #rural/urban
)
## 'hv104', #sex 'hv105'  #age

if (!all(c("all.Rdata", "India.Rdata") %in% list.files(here("dhs")))) {
  # source code to process DHS data

  # Create a named vector of countries with their corresponding DHS folder codes
  country_codes <- c(
    "AFHR71DT" = "Afghanistan",
    "ALHR71DT" = "Albania",
    "AOHR71DT" = "Angola",
    "AMHR72DT" = "Armenia",
    "AZHR52DT" = "Azerbaijan",
    "BDHR81DT" = "Bangladesh",
    "BJHR71DT" = "Benin",
    "BOHR51DT" = "Bolivia",
    "BRHR31DT" = "Brazil",
    "BFHR81DT" = "Burkina Faso",
    "BUHR71DT" = "Burundi",
    "KHHR82DT" = "Cambodia",
    "CMHR71DT" = "Cameroon",
    "CFHR31DT" = "Central African Republic",
    "TDHR71DT" = "Chad",
    "COHR72DT" = "Colombia",
    "KMHR61DT" = "Comoros",
    "CDHR61DT" = "Congo Democratic Republic",
    "CGHR61DT" = "Congo Republic",
    "CIHR81DT" = "Cote d'Ivoire",
    "DRHR61DT" = "Dominican Republic",
    "EGHR61DT" = "Egypt",
    "SZHR51DT" = "Eswatini (Swaziland)",
    "ETHR81DT" = "Ethiopia",
    "GAHR71DT" = "Gabon",
    "GMHR81DT" = "Gambia",
    "GHHR8BDT" = "Ghana",
    "GUHR71DT" = "Guatemala",
    "GNHR71DT" = "Guinea",
    "GYHR5IDT" = "Guyana",
    "HTHR71DT" = "Haiti",
    "HNHR62DT" = "Honduras",
    "IAHR7EDT" = "India",
    "IDHR71DT" = "Indonesia",
    "JOHR81DT" = "Jordan",
    "KEHR8CDT" = "Kenya",
    "KKHR42DT" = "Kosovo",
    "KYHR61DT" = "Kyrgyz Republic",
    "LBHR7ADT" = "Lebanon",
    "LSHR71DT" = "Lesotho",
    "MWHR7ADT" = "Malawi",
    "MVHR71DT" = "Maldives",
    "MLHR7ADT" = "Mali",
    "MRHR71DT" = "Mauritania",
    "MBHR53DT" = "Mauritius",
    "MDHR81DT" = "Moldova",
    "MAHR43DT" = "Morocco",
    "MZHR81DT" = "Mozambique",
    "MMHR71DT" = "Myanmar",
    "NMHR61DT" = "Namibia",
    "NPHR82DT" = "Nepal",
    "NCHR41DT" = "New Caledonia",
    "NIHR61DT" = "Nicaragua",
    "NGHR7BDT" = "Nigeria",
    "PKHR71DT" = "Pakistan",
    "PGHR71DT" = "Papua New Guinea",
    "PYHR21DT" = "Paraguay",
    "PEHR6IDT" = "Peru",
    "PHHR82DT" = "Philippines",
    "RWHR81DT" = "Rwanda",
    "STHR51DT" = "Sao Tome and Principe",
    "SNHR8RDT" = "Senegal",
    "SLHR7ADT" = "Sierra Leone",
    "ZAHR71DT" = "South Africa",
    "TJHR72DT" = "Tajikistan",
    "TZHR82DT" = "Tanzania",
    "TLHR71DT" = "Timor-Leste",
    "TGHR61DT" = "Togo",
    "TRHR71DT" = "Turkey",
    "UGHR7BDT" = "Uganda",
    "UAHR51DT" = "Ukraine",
    "UZHR31DT" = "Uzbekistan",
    "VNHR41DT" = "Vietnam",
    "YEHR61DT" = "Yemen",
    "ZMHR71DT" = "Zambia",
    "ZWHR72DT" = "Zimbabwe"
  )

  # Generate the full file paths based on a base directory
  base_dir <- "~/Downloads/DHS"
  dhsfilelist <- sapply(names(country_codes), function(code) {
    # Create the folder path based on the country name and code
    folder_name <- file.path(country_codes[code], code)
    file_name <- paste0(gsub("DT$", "FL.DTA", code))
    file.path(base_dir, folder_name, file_name)
  })

  # Print the full list of file paths
  dhsfilelist[1]

  # Create a vector of paths without names
  dhsfilelist <- unname(dhsfilelist)

  # Display the vector of paths
  dhsfilelist[1:5]

  # Define a function to extract country name from file path
  extract_country_name <- function(fn) {
    # Split by '/' and get the third element, which is the country folder
    country <- strsplit(fn, "/")[[1]][4] # Adjust this index to match the country position
    return(country)
  }

  dhsindia <- dhsfilelist[grepl('IAHR7EDT', dhsfilelist)] # India only
  dhsfilelist <- dhsfilelist[!grepl('IAHR7EDT', dhsfilelist)] # issues with India, file too big

  ## make a list and save
  all <- list()

  # Set up parallel processing
  plan(multisession, workers = 6)

  all <- future_lapply(dhsfilelist, function(fn) {
    cat('working on ', fn, '...\n')
    P <- dta2dt(fn) # Read in data
    # Define the variables to keep
    keep <- c(
      varz,
      grep('hv104', names(P), value = TRUE),
      grep('hv105', names(P), value = TRUE)
    )
    if (P[, all(is.na(hv021))] & 'sh021' %in% names(P)) {
      P[, hv021 := sh021]
    } #for India
    P <- P[, keep, with = FALSE] # Restrict to variables of interest
    return(P) # Return the processed data
  })

  # Name each element of the list 'all' with the country name
  names(all) <- unname(sapply(dhsfilelist, extract_country_name))

  save(all, file = here('dhs', 'all.RData'))

  # load saved cohort data
} else {
  load(here('dhs/all.Rdata'))
  load(here('dhs/India.Rdata'))
}

if (!("ALLRAW.Rdata" %in% list.files(here("dhs")))) {
  ## combine and tidy
  ALL <- list()
  cnt <- 0
  for (i in 1:(length(all) + length(india))) {
    if (i <= length(all)) {
      LV <- all[[i]]
    } else {
      LV <- india[[i - length(all)]]
    }
    # for(i in 1:(length(all))){
    #   if(i<=length(all)){
    #     LV <- all[[i]]
    #   }
    if (!LV[1, hv000] %in% names(ALL)) {
      #if not done already
      cat('working on', LV[1, hv000], '\n')
      cnt <- cnt + 1
      tmp <- melt(data = LV, id.vars = varz)
      tmp[, N2 := length(variable), by = hhid] #no records for hh
      # tmp <- tmp[,age:=value[(N2[1]/2+1):N2[1]],by=hhid] #add age from bottom half
      tmp <- tmp[,
        age := rep(value[(N2[1] / 2 + 1):N2[1]], length.out = .N),
        by = hhid
      ]

      tmp[, n := 1:N2[1], by = hhid] #record number in hh
      tmp[, keep := (n <= N2[1] / 2) & (!is.na(value) & !is.na(age)), by = hhid] #top half  & no-na
      # restrict
      tmp <- tmp[
        keep == TRUE,
        .(
          srv = hv000,
          hhid = hhid,
          year = hv007,
          age = age,
          sex = value,
          w = hv005,
          clid = hv021,
          strat = hv022,
          rurb = hv025,
          hhnu = hv012,
          hhnd = hv013,
          hhk5u = hv014
        )
      ]
      tmp <- tmp[order(hhid), ] #sort
      tmp[, iso2 := substr(srv, start = 1, stop = 2)] #ISO2 code
      if (tmp[1, nchar(year)] == 2) {
        tmp[, year := paste0('19', year)]
      } #correct year if necessary
      ALL[[tmp[1, srv]]] <- tmp #add
    }
  }

  save(ALL, file = here('dhs', 'ALLRAW.Rdata')) #tmp file
} else {
  load(here('dhs/ALLRAW.Rdata'))
}

# print(cnt)
print(length(ALL))

for (i in 1:length(ALL)) {
  ALL[[i]][, srv := as.factor(srv)]
  ALL[[i]][, hhid := as.factor(hhid)]
  ALL[[i]][, year := as.integer(year)]
  ALL[[i]][, age := as.integer(age)]
  ALL[[i]][, sex := as.factor(sex)]
  ALL[[i]][, w := as.numeric(w)]
  ALL[[i]][, clid := as.factor(clid)]
  ALL[[i]][, strat := as.factor(strat)]
  ALL[[i]][, rurb := as.factor(rurb)]
  ALL[[i]][, hhnu := as.integer(hhnu)]
  ALL[[i]][, hhnd := as.integer(hhnd)]
  ALL[[i]][, hhk5u := as.integer(hhk5u)]
  ALL[[i]][, iso2 := as.factor(iso2)]
}

## collapse
# duplicated(gsub('\\d', '', unique(ALL$srv)))
ALL <- do.call('rbind', ALL)
ALL <- ALL[srv != 'CD5', ] #drop earlier survey
ALL[, length(unique(iso2))] #76 surveys

# TODO: Check with Pete what's going on here! How was CY2 created?
## use Courtney's spreadsheet to correctly assign country ids and years
load(here('data/CY2.Rdata'))

names(CY2)
names(ALL)
head(ALL)

setdiff(CY2$DHS, ALL$iso2)
setdiff(ALL$iso2, CY2$DHS)

# CY2 <- CY2[iso3!='PAK']
# setkey(CY2,DHS)
# ALL[,dhs:=substr(srv,start=1,stop=2)]
# tmp <- CY2[as.character(ALL[,dhs])]
# ALL[,iso3:=tmp$iso3]
# ALL[,year:=tmp$year]
# ALL[,dhs:=NULL]
# load('data/isodict.Rdata')                   #ISO dictionary
# ALL <- merge(ALL,ISO[,.(iso2,iso3,g_whoregion)],by='iso3')
# ALL[,length(unique(iso3))]              #68
# ALL <- ALL[order(iso3,hhid),]
# setkey(ALL,iso3)
# save(ALL,file='ALLall2.Rdata')
# load('ALLall2.Rdata')

# Code below attempts to include more countries but seems to be failing
# DHSCodes <- fread(here('data/dhs_codes.csv'))
# save(DHSCodes,file=here('data', 'DHSCodes.Rdata'))
load(here('data/DHSCodes.Rdata')) #DHS country codes
load(here('data/isodict.Rdata')) #ISO dictionary
setkey(DHSCodes, DHS)
setkey(ISO, iso2)

setdiff(DHSCodes$DHS, ISO$iso2) #check
setdiff(DHSCodes$DHS, ALL$iso2)

tmp <- DHSCodes[setdiff(DHSCodes$DHS, ISO$iso2)]
tmp <- tmp[DHS != "OS", ] #drop Nigeria (Ondo State) not in ISO
tmp[DHS == "MB", Country := "Republic of Moldova"] #Moldova

# use country code in DHScode if DHS in DHScode does not match iso2 in ISO
tmp2 <- merge(ISO, tmp, by.x = "country", by.y = "Country", all.x = TRUE)
tmp2 <- tmp2[iso2 != DHS & !is.na(DHS), ]
ISO[country %in% tmp2$country, iso2 := tmp2$DHS[match(country, tmp2$country)]]
ISO[country == 'Madagascar', iso2 := 'MD'] #correct Madagascar
save(ISO, file = here('data', 'DHSISO.Rdata'))

ALL <- merge(ALL, ISO[, .(iso2, iso3, g_whoregion)], by = 'iso2')
ALL[, length(unique(iso3))] #76

dhscodes <- ALL[, .(iso3, DHS = iso2, year)]
dhscodes <- dhscodes[, .(year = max(year)), by = .(iso3, DHS)] # keep most recent survey year
save(dhscodes, file = here('data', 'DHS.Rdata'))

ALL <- ALL[order(iso3, hhid), ]
setkey(ALL, iso3)
save(ALL, file = here('dhs/ALL2.Rdata'))
load(here('dhs/ALL2.Rdata'))

## survey analysis accounting for sampling design
names(ALL)

# TODO: check the mismatch between iso2.x and iso2.y
str(ALL)
setdiff(ALL$iso2.x, ALL$iso2.y) #check
setdiff(ALL$iso2.y, ALL$iso2.x) #check
# check <- ALL[as.character(iso2.x) != as.character(iso2.y)]

cnz <- ALL[, as.character(unique(iso3))]
library(survey)
options(survey.lonely.psu = "adjust")

## add age categories
brks <- c(0, 5, 15, 25, 35, 45, 55, 65, Inf)
ALL[, acat := cut(age, breaks = brks, include.lowest = TRUE, right = FALSE)]

summary(ALL$acat)
summary(ALL$age)

if (!("AM.Rdata" %in% list.files(here("data")))) {
  ## add hh counts
  ALL[, n04 := sum(age < 5), by = .(iso3, hhid)]
  ALL[, n514 := sum(age > 4 & age < 15), by = .(iso3, hhid)]
  # ALL[,n1519:=sum(age>=15 & age<19),by=.(iso3,hhid)]
  ALL[, n1524 := sum(age >= 15 & age < 25), by = .(iso3, hhid)]
  ALL[, n2534 := sum(age >= 25 & age < 35), by = .(iso3, hhid)]
  ALL[, n3544 := sum(age >= 35 & age < 45), by = .(iso3, hhid)]
  ALL[, n4554 := sum(age >= 45 & age < 55), by = .(iso3, hhid)]
  ALL[, n5564 := sum(age >= 55 & age < 65), by = .(iso3, hhid)]
  ALL[, n65plus := sum(age >= 65), by = .(iso3, hhid)]

  tmp <- ALL['IDN']
  tmp[hhid == tmp[1, hhid]] #check

  unique(ALL$sex)

  ALL <- ALL[sex != '9', ] #drop unknown sex
  ALL <- ALL[sex %in% c(1, 2), ] # keep males & females only
  ALL$sex <- factor(ALL$sex)
  unique(ALL$sex)

  rm(all)
  rm(CY2)
  rm(ISO)
  rm(tmp)
  rm(LV)
  rm(india)

  # ALL <- ALL[iso3!='IND',]                #drop India
  ## looped analysis for all countries, age groups, sex: WARNING takes a while!
  ## check: iso3 %in% c('ARM','AZE','BEN')
  AM <- ALL[,
    {
      print(as.character(iso3[1]))
      print(as.character(acat[1]))
      print(as.character(sex[1]))
      options(survey.lonely.psu = "adjust")
      strata <- strat
      if (any(is.na(strata))) {
        strata <- rep(1, length(strata))
      }
      DHSdesign <- svydesign(
        id = clid,
        strata = strata,
        weights = w / 1000000,
        data = .SD,
        nest = TRUE
      )
      t1 <- svymean(~n04, DHSdesign)
      t2 <- svymean(~n514, DHSdesign)
      # t3 <- svymean(~n1519,DHSdesign)
      t4 <- svymean(~n1524, DHSdesign)
      t5 <- svymean(~n2534, DHSdesign)
      t6 <- svymean(~n3544, DHSdesign)
      t7 <- svymean(~n4554, DHSdesign)
      t8 <- svymean(~n5564, DHSdesign)
      t9 <- svymean(~n65plus, DHSdesign)
      .SD[, .(
        n04_m = t1[1],
        n04_v = attributes(t1)$var[1],
        n514_m = t2[1],
        n514_v = attributes(t2)$var[1],
        # n1519_m=t3[1],
        # n1519_v=attributes(t3)$var[1],
        n1524_m = t4[1],
        n1524_v = attributes(t4)$var[1],
        n2534_m = t5[1],
        n2534_v = attributes(t5)$var[1],
        n3544_m = t6[1],
        n3544_v = attributes(t6)$var[1],
        n4554_m = t7[1],
        n4554_v = attributes(t7)$var[1],
        n5564_m = t8[1],
        n5564_v = attributes(t8)$var[1],
        n65plus_m = t9[1],
        n65plus_v = attributes(t9)$var[1]
      )]
    },
    by = .(acat, sex, iso3, g_whoregion)
  ]

  save(AM, file = here('data/AM.Rdata')) #save out
} else {
  load(here('data/AM.Rdata'))
}

## quick look
gp <- ggplot(AM, aes(x = acat, y = n04_m, col = iso3, group = iso3)) +
  geom_point() +
  geom_line() +
  geom_errorbar(
    aes(ymin = n04_m - 1.96 * sqrt(n04_v), ymax = n04_m + 1.96 * sqrt(n04_v)),
    width = 0
  ) +
  facet_grid(g_whoregion ~ sex)

gp
ggsave(here('graphs/0AMplot1.pdf'), gp, height = 14, width = 12) #save out
ggsave(here('graphs/0AMplot1.png'), gp, height = 14, width = 12) #save out

gp <- ggplot(AM, aes(x = acat, y = n514_m, col = iso3, group = iso3)) +
  geom_point() +
  geom_line() +
  geom_errorbar(
    aes(
      ymin = n514_m - 1.96 * sqrt(n514_v),
      ymax = n514_m + 1.96 * sqrt(n514_v)
    ),
    width = 0
  ) +
  facet_grid(g_whoregion ~ sex)

ggsave(here('graphs/0AMplot2.pdf'), gp, height = 14, width = 12) #save out
ggsave(here('graphs/0AMplot2.png'), gp, height = 14, width = 12) #save out

# # Or save the rest of the age groups by uncommenting the following code
# age_grps <- names(AM)[grepl('_m', names(AM))]
# age_grps <- gsub('_m', '', age_grps)
#
# for (i in 1:length(age_grps)) {
#   tmp <- AM[, .(acat, sex, iso3, g_whoregion, m = get(paste0(age_grps[i], '_m')),
#                 v = get(paste0(age_grps[i], '_v')))]
#   gp <- ggplot(tmp,aes(x=acat,y=m,col=iso3,group=iso3)) +
#     geom_point() + geom_line() +
#     geom_errorbar(aes(ymin=m-1.96*sqrt(v),ymax=m+1.96*sqrt(v)),width=0) +
#     ylab(paste0(age_grps[i], '_m')) +
#     facet_grid(g_whoregion~sex)
#
#   fn1 <- paste0('graphs/', '0AMplot', i, '.pdf')
#   fn2 <- paste0('graphs/', '0AMplot', i, '.png')
#   ggsave(fn1,gp,height=14,width=12)                    #save out
#   ggsave(fn2,gp,height=14,width=12)                    #save out
# }
