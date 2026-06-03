## =======================================
## LOADING TO GOOGLE SHEETS (authors only)
## =======================================
rm(list = ls())

library(here)
library(data.table)
library(glue)
library(googlesheets4)


## ## are we doing a sensitivity analysis including pulmonary fraction
## (pulmsa <- (scan(here('indata/pulmonary.sensitivity.analysis.txt'))>0))

## setup - only accessible to those with access to this sheet NOTE new
yourl <- "https://docs.google.com/spreadsheets/d/1AOg-uOBm8qFFVsn3hkyc4I9gwdOeIgmuNIE9eEgTuc4/edit?gid=0#gid=0"
shid <- as.character(as_sheets_id(yourl))

## utility function
upload.to.sheets <- function(filename, sheetid, sap) {
  fn <- glue(here("outdata/upload/{filename}"))
  tmp <- fread(file = fn)
  sht <- gsub("\\.csv", "", filename)
  ## if(sap) sht <- paste0(sht,'_SAP')
  write_sheet(tmp, sheetid, sheet = sht)
}


## parameter sheet
upload.to.sheets("../../data/DRHHCMparms.csv", shid, pulmsa)

flz <- dir(path = "outdata/upload", pattern = "*.csv")

## read & upload relevant data
for( i in seq_along(flz) ) {
  if(!i %% 4) Sys.sleep(10) #to avoid annoying google sheets API limits
  upload.to.sheets(flz[i], shid, pulmsa)
}
