## this is intended for pulling together the outputs across ages groups
## first ICERs
library(here)
library(data.table)
library(ggplot2)
library(glue)

gh <- function(x) glue(here(x))

getmidz <- function(x){
  x <- gsub("\\(.+\\)","",x)
  x <- gsub(",","",x)
  x <- gsub("\\s+","",x)
  as.numeric(x)
}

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
tabzHE <- list()
for(ag in agz){
  tmp <- fread(gh("outdata/table_HE_{ag}.csv"))
  tabzHE[[ag]] <- tmp
}
tabzHE <- rbindlist(tabzHE)

## reformat
tabzHE[,c("none","ACF","TPT"):=.(getmidz(`None`),getmidz(`HHCM, no PT_None`),getmidz(`TPT for eligible_Lfx`))]
them <- melt(tabzHE[,.(acat,qty=variable,none,ACF,TPT)],id=c("acat","qty"))

them$acat <- factor(them$acat,levels=agz,ordered = TRUE)
them$variable <- factor(them$variable,levels=c("none","ACF","TPT"),ordered = TRUE)

ggplot(them,aes(acat,value,col=variable,group=paste(qty,variable)))+
  geom_line()+
  facet_grid(qty~.,scales = 'free_y')

## ICERS
ggplot(them[qty=="ICER"],aes(acat,value,col=variable,group=variable))+
  geom_line()

## cumulators
tmp <- them[qty=="Dcost"]
tmp[,cc:=cumsum(value),by=variable]
ggplot(tmp,aes(acat,cc,col=variable,group=variable))+
  geom_line()+ggtitle("Cost")


tmp <- them[qty=="Ddeaths"]
tmp[,cc:=cumsum(value),by=variable]
ggplot(tmp,aes(acat,cc,col=variable,group=variable))+
  geom_line()+ggtitle("Deaths")
