library(here)
library(data.table)
library(ggplot2)

## looking at data by age
agz <- c(
  "0-4",
  "5-9",
  "10-14",
  "15-19",
  "20-24",
  "25-34",
  "35-44",
  "45-54",
  "55-64",
  "65+"
)


RRdata <- data.table(acat = agz)
RRdata[, mu := 0.0]
RRdata[, sdlog := 0.0]


RRmlh <- function(M, L, H) {
  list(mu = log(M), sdlog = log(H / L) / 3.92)
}


## Osman et al. 21 pediatrics https://doi.org/10.1542/peds.2020-032490
den <- RRmlh(2.12, 1.89, 2.39) #15-19: used a reference for paed cats
## 0-4
tmp <- RRmlh(1.33, 1.18, 1.51)
RRdata[
  acat == "0-4",
  c("mu", "sdlog") := .(tmp$mu - den$mu, sqrt(tmp$sdlog^2 + den$sdlog^2))
]
## 5-9
RRdata[
  acat == "5-9",
  c("mu", "sdlog") := .(0 - den$mu, sqrt(den$sdlog^2))
]
## 10-14
tmp <- RRmlh(1.75, 1.53, 2)
RRdata[
  acat == "10-14",
  c("mu", "sdlog") := .(tmp$mu - den$mu, sqrt(tmp$sdlog^2 + den$sdlog^2))
]
## Osman et al. 21 sci rep https://doi.org/10.1038/s41598-021-95331-w
## 25-34
tmp <- RRmlh(1.42, 1.4, 1.45)
RRdata[acat == "25-34", c("mu", "sdlog") := .(tmp$mu, tmp$sdlog)]
## 35-44
tmp <- RRmlh(1.66, 1.63, 1.69)
RRdata[acat == "35-44", c("mu", "sdlog") := .(tmp$mu, tmp$sdlog)]
## 45-54
tmp <- RRmlh(2.11, 2.07, 2.15)
RRdata[acat == "45-54", c("mu", "sdlog") := .(tmp$mu, tmp$sdlog)]
## 55-64
tmp <- RRmlh(3.15, 3.09, 3.22)
RRdata[acat == "55-64", c("mu", "sdlog") := .(tmp$mu, tmp$sdlog)]
## 65+
tmp <- RRmlh(5.22, 5.1, 5.33)
RRdata[acat == "65+", c("mu", "sdlog") := .(tmp$mu, tmp$sdlog)]

## extras
RRdata[, RR := exp(mu)]
RRdata[,
  c("RR.lo", "RR.hi") := .(exp(mu - 1.96 * sdlog), exp(mu + 1.96 * sdlog))
]
RRdata$acat <- factor(RRdata$acat, levels = agz, ordered = TRUE)

## plot
ggplot(RRdata, aes(acat, y = RR, ymin = RR.lo, ymax = RR.hi)) +
  geom_line(aes(group = 1)) +
  geom_pointrange(shape = 1) +
  scale_y_continuous(limit = c(0, NA)) +
  xlab("Age group") +
  ylab("Relative risk of death") +
  theme_classic() +
  ggpubr::grids()


ggsave(here("graphs/CFR_by_age.png"), h = 5, w = 6)


## === ORs for application on logit scale
logit <- function(x) log(x / (1 - x))

## OR on logit scale
ORmlh <- function(cfr1, cfr0) {
  ## convert
  M1 <- cfr1[1]
  L1 <- cfr1[2]
  H1 <- cfr1[3]
  M0 <- cfr0[1]
  L0 <- cfr0[2]
  H0 <- cfr0[3]
  ## SDs etc
  dm0 <- (H0 - L0) / 3.92
  dm1 <- (H1 - L1) / 3.92
  dLOR2 <- dm0^2 / (M0^2 * (1 - M0)^2) + dm1^2 / (M1^2 * (1 - M1)^2)
  ## answer
  list(
    mu = logit(M1) - logit(M0),
    sdlog = sqrt(dLOR2)
  )
}


## container
cfr_or <- data.table(acat = agz[1:3])
cfr_or[, mu := 0.0]
cfr_or[, sdlog := 0.0]


## Osman et al. 21 pediatrics https://doi.org/10.1542/peds.2020-032490
cfr59abs <- 2.06e-2 ## the 5-9 actual CFR
cfr0 <- c(2.12, 1.89, 2.39) * cfr59abs # 15-19: used a reference for paed cats
## 0-4
cfr1 <- c(1.33, 1.18, 1.51) * cfr59abs
tmp <- ORmlh(cfr1, cfr0)
cfr_or[
  acat == "0-4",
  c("mu", "sdlog") := .(tmp$mu, tmp$sdlog)
]
## 5-9
cfr1 <- rep(cfr59abs, 3)
tmp <- ORmlh(cfr1, cfr0)
cfr_or[
  acat == "5-9",
  c("mu", "sdlog") := .(tmp$mu, tmp$sdlog)
]
## 10-14
cfr1 <- c(1.75, 1.53, 2) * cfr59abs
tmp <- ORmlh(cfr1, cfr0)
cfr_or[
  acat == "10-14",
  c("mu", "sdlog") := .(tmp$mu, tmp$sdlog)
]


## save out
exp(cfr_or$mu)
cfr_or

fwrite(cfr_or, file = here("data/cfr_or.csv"))
