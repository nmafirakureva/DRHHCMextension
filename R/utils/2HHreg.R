## this file applies a multivariate bayesian regression (with measurement error)
## to the DHS data on cohabiting children (separately for [0,5) and [5,14))
## using the World Bank covariate data
## predictions of the number of cohabiting children in each age group are made
## for all counties in 2015 by age category and sex of individual
## the bayesian model is fitted using Gibbs sampling, as implemented in the
## package mvregerr, which must be first installed using devtools thus:
## devtools::install_github('petedodd/mvregerr',dependencies=TRUE)
rm(list = ls())
library(data.table)
library(ggplot2)
library(here)
set.seed(1234)
load(here('data/AM.Rdata'))

## variance in log-transformed space:

## σ≈sinh(s/m)/2
## if
## (m−2s,m+2s)=m.(exp(2σ),exp(−2σ))

## mean exp(mu+sig^2/2)
## median exp(mu)
## var exp(2mu+sig^2)(exp(sig^2)-1) = m^2 (exp(sig^2)-1)
## var/m^2+1 = exp(sig^2)

NR <- length(unique(AM$iso3))
AS <- 2 * length(unique(AM$acat))

AM[, y0v := log(1 + n04_v / n04_m^2)] #log
AM[, y0m := log(n04_m)] #log
NP <- 1 #initialize

names(AM)
unique(AM$acat)

AMW <- dcast(
  AM[!acat %in% c('[0,5)', '[5,15)')],
  iso3 ~ acat + sex,
  value.var = c('y0m', 'y0v')
)

names(AMW)
## =================================================
## load up covariate data
load(here('data/XX.Rdata'))
load(here('data/XX2.Rdata'))
load(here('data/XP.Rdata'))
load(here('data/XP2.Rdata'))
load(here('data/DHSISO.Rdata'))


## investigate transformation
summary(XP)
XP$EN.POP.DNST <- log(XP$EN.POP.DNST)
XP$NY.GDP.PCAP.KD <- log(XP$NY.GDP.PCAP.KD)
XP$SP.DYN.IMRT.IN <- log(XP$SP.DYN.IMRT.IN)
XP$SP.DYN.TFRT.IN <- log(XP$SP.DYN.TFRT.IN)
XP$SP.DYN.LE00.IN <- XP$SP.DYN.LE00.IN^2

XPM <- melt(XP, id = 'iso3')
ggplot(XPM, aes(value)) +
  facet_wrap(~variable, scales = 'free') +
  geom_histogram()

## transform:
for (nm in c(
  'EN.POP.DNST',
  'NY.GDP.PCAP.KD',
  'SP.DYN.IMRT.IN',
  'SP.DYN.TFRT.IN'
)) {
  XX2[, nm] <- log(XX2[, nm])
  XP2[, nm] <- log(XP2[, nm])
}
XX2[, 'SP.DYN.LE00.IN'] <- XX2[, 'SP.DYN.LE00.IN']^2
XP2[, 'SP.DYN.LE00.IN'] <- XP2[, 'SP.DYN.LE00.IN']^2


## check covarates aligned with AMW
setdiff(XX[, as.character(iso3)], AMW[, as.character(iso3)])
setdiff(AMW[, as.character(iso3)], XX[, as.character(iso3)])

## order XXs to match AMW
der <- unlist(lapply(AMW[, as.character(iso3)], function(x) {
  which(XX[, as.character(iso3)] == x)
}))

(bad <- which(XX[der, as.character(iso3)] != AMW[, as.character(iso3)]))

XX <- XX[der, ]
XX2 <- XX2[der, ]


## =================================================
## utility functions

getacat <- function(x) {
  x <- as.character(x)
  tmp <- strsplit(x, split = '_')
  unlist(lapply(tmp, function(X) X[2]))
}


getsex <- function(x) {
  x <- as.character(x)
  tmp <- strsplit(x, split = '_')
  unlist(lapply(tmp, function(X) X[3]))
}

## =================================================
## final preparations

ZZ <- as.matrix(AMW[, .SD, .SDcols = names(AMW)[-1]])
EPS <- ZZ[, grepl('v', colnames(ZZ))] #variances
ZZ <- ZZ[, grepl('m', colnames(ZZ))] #means
K <- ncol(ZZ)
P <- ncol(XX2)
N <- nrow(ZZ)


## =================================================
## fitting for [0,5)

library(mvregerr)

BP <- matrix(5, nrow = P, ncol = K) #5 us default

out <- mvregerrGS(
  ZZ,
  EPS,
  XX2,
  nchain = 5 * 4 * 50,
  burnin = 200,
  init = list(Psi = diag(ncol(ZZ)) * 5e-2, nu = 5, B = BP),
  every = 20,
  record = c('Y', 'beta'),
  XP = XX2
)

tmp <- out$Y
tmpp <- out$YP #PREDICTION!!

y0 <- do.call('rbind', tmp)
colnames(y0) <- colnames(ZZ)
y0df <- as.data.frame(y0)
y0df$iso3 <- AMW[, as.character(iso3)]
y0df$rep <- rep(1:length(tmp), each = nrow(tmp[[1]]))
y0df <- as.data.table(y0df)
y0df <- melt(y0df, id = c('iso3', 'rep'))

y0p <- do.call('rbind', tmpp)
colnames(y0p) <- colnames(ZZ)
y0pdf <- as.data.frame(y0p)
y0pdf$iso3 <- AMW[, as.character(iso3)]
y0pdf$rep <- rep(1:length(tmp), each = nrow(tmp[[1]]))
y0pdf <- as.data.table(y0pdf)
y0pdf <- melt(y0pdf, id = c('iso3', 'rep'))


## add in acat & exp of value
y0df[, acat := factor(getacat(variable))]
y0df[, sex := factor(getsex(variable))]
y0df[, n04_m := exp(value)]

y0pdf[, acat := factor(getacat(variable))]
y0pdf[, sex := factor(getsex(variable))]
y0pdf[, n04_m := exp(value)]

## merge in g_whoregion
tmp <- merge(
  y0df,
  ISO[, .(iso3, g_whoregion)],
  by = 'iso3',
  all.x = TRUE,
  all.y = FALSE
)
y0df <- tmp

tmp <- merge(
  y0pdf,
  ISO[, .(iso3, g_whoregion)],
  by = 'iso3',
  all.x = TRUE,
  all.y = FALSE
)
y0pdf <- tmp


## ===== residuals/prediction errors
## ----- predictions
y1p <- y0pdf[, .(n04_m = mean(n04_m)), by = .(iso3, acat, sex, g_whoregion)]
y1p <- merge(
  y1p,
  AM[!acat %in% c('[0,5)', '[5,15)'), .(datp = n04_m, acat, sex, iso3)],
  by = c('iso3', 'acat', 'sex'),
  all.x = TRUE
)
rg <- c(0, 2.5)


gp <- ggplot(y1p, aes(datp, n04_m, col = acat, shape = sex)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, lty = 2) +
  coord_fixed(ratio = 1) +
  xlim(rg) +
  ylim(rg) +
  facet_wrap(~g_whoregion) +
  xlab('Data') +
  ylab('Prediction')

ggsave(here('graphs/2Predictions.pdf'), gp)
ggsave(here('graphs/2Predictions.png'), gp)

## which countries have the prediction outliers
## y1p[abs(1-datp/n04_m)>.5,]
(bad <- y1p[abs(n04_m - datp) > .6, as.character(unique(iso3))])

gp <- ggplot(
  data = y1p[g_whoregion %in% c('AFR', 'EMR', 'EUR')],
  aes(x = acat, y = datp, group = iso3, col = iso3)
) +
  facet_grid(g_whoregion ~ sex) +
  geom_point(data = y1p[iso3 %in% bad], aes(x = acat, y = datp), shape = 2) +
  geom_label(data = y1p[iso3 %in% bad], aes(x = acat, y = datp, label = iso3)) +
  geom_point() +
  geom_line() +
  theme(legend.position = "none", axis.text.x = element_text(angle = 90))

ggsave(here('graphs/2BadPredictionsOutlie.pdf'), gp)
ggsave(here('graphs/2BadPredictionsOutlie.png'), gp)

## ----- residuals
y1 <- y0df[, .(n04_m = mean(n04_m)), by = .(iso3, acat, sex, g_whoregion)]
y1 <- merge(
  y1,
  AM[!acat %in% c('[0,5)', '[5,15)'), .(datp = n04_m, acat, sex, iso3)],
  by = c('iso3', 'acat', 'sex'),
  all.x = TRUE
)
rg <- c(0, 2.5)

gp <- ggplot(y1, aes(datp, n04_m, col = acat, shape = sex)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, lty = 2) +
  coord_fixed(ratio = 1) +
  xlim(rg) +
  ylim(rg) +
  facet_wrap(~g_whoregion) +
  xlab('Data') +
  ylab('Fitted value')

ggsave(here('graphs/2Residuals.pdf'), gp)
ggsave(here('graphs/2Residuals.png'), gp)

## ========================
## prediction for all cns!

out <- mvregerrGS(
  ZZ,
  EPS,
  XX2,
  nchain = 5 * 4 * 50,
  burnin = 200,
  init = list(Psi = diag(ncol(ZZ)) * 5e-2, nu = 5, B = BP),
  every = 5 * 20,
  record = c('Y', 'beta'),
  XP = XP2
)


tmpp <- out$YP #PREDICTION!!

y0 <- do.call('rbind', tmpp)
colnames(y0) <- colnames(ZZ)
y0df <- as.data.table(y0)
# y0df[,iso3:=XP$iso3]
y0df[, iso3 := rep(XP$iso3, times = length(tmpp))] # rows are iteration x country
y0df[, rep := rep <- rep(1:length(tmpp), each = nrow(tmpp[[1]]))]
## y0df[,]

y0df <- melt(y0df, id = c('iso3', 'rep'))

U5 <- y0df
U5[, sex := factor(getsex(variable))]
U5[, acat := factor(getacat(variable))]
U5[, variable := NULL]
U5 <- U5[,
  .(value = mean(value), HHu5logsd = sd(value)),
  by = .(iso3, sex, acat)
] ## mean
save(U5, file = here('data/U5.Rdata'))


## check nothing ridiculous
load(here('data/DHSISO.Rdata'))
U5 <- merge(U5, ISO[, .(iso3, g_whoregion)], by = 'iso3')

ggplot(
  data = U5[g_whoregion == 'EUR'],
  aes(acat, exp(value), group = paste0(iso3, sex), col = iso3)
) +
  geom_point() +
  geom_line()

ggplot(
  data = U5,
  aes(acat, exp(value), group = paste0(iso3, sex), col = iso3)
) +
  geom_point() +
  geom_line() +
  facet_wrap(~g_whoregion) +
  theme(legend.position = 'none')

## TODO copy over o5s

## ============ 5-14s ===============

AM[, y0v := log(1 + n514_v / n514_m^2)] #log
AM[, y0m := log(n514_m)] #log

AMW <- dcast(
  AM[!acat %in% c('[0,5)', '[5,15)')],
  iso3 ~ acat + sex,
  value.var = c('y0m', 'y0v')
)

ZZ <- as.matrix(AMW[, .SD, .SDcols = names(AMW)[-1]])
EPS <- ZZ[, grepl('v', colnames(ZZ))] #variances
ZZ <- ZZ[, grepl('m', colnames(ZZ))] #means
K <- ncol(ZZ)
P <- ncol(XX2)
N <- nrow(ZZ)


out <- mvregerrGS(
  ZZ,
  EPS,
  XX2,
  nchain = 5 * 4 * 50,
  burnin = 200,
  init = list(Psi = diag(ncol(ZZ)) * 5e-2, nu = 5, B = BP),
  every = 20,
  record = c('Y', 'beta'),
  XP = XX2
)

tmp <- out$Y
tmpp <- out$YP #PREDICTION!!

y0 <- do.call('rbind', tmp)
colnames(y0) <- colnames(ZZ)
y0df <- as.data.frame(y0)
y0df$iso3 <- AMW[, as.character(iso3)]
y0df$rep <- rep(1:length(tmp), each = nrow(tmp[[1]]))
y0df <- as.data.table(y0df)
y0df <- melt(y0df, id = c('iso3', 'rep'))

y0p <- do.call('rbind', tmpp)
colnames(y0p) <- colnames(ZZ)
y0pdf <- as.data.frame(y0p)
y0pdf$iso3 <- AMW[, as.character(iso3)]
y0pdf$rep <- rep(1:length(tmp), each = nrow(tmp[[1]]))
y0pdf <- as.data.table(y0pdf)
y0pdf <- melt(y0pdf, id = c('iso3', 'rep'))


## add in acat & exp of value
y0df[, acat := factor(getacat(variable))]
y0df[, sex := factor(getsex(variable))]
y0df[, n514_m := exp(value)]

y0pdf[, acat := factor(getacat(variable))]
y0pdf[, sex := factor(getsex(variable))]
y0pdf[, n514_m := exp(value)]

## merge in g_whoregion
tmp <- merge(
  y0df,
  ISO[, .(iso3, g_whoregion)],
  by = 'iso3',
  all.x = TRUE,
  all.y = FALSE
)
y0df <- tmp

tmp <- merge(
  y0pdf,
  ISO[, .(iso3, g_whoregion)],
  by = 'iso3',
  all.x = TRUE,
  all.y = FALSE
)
y0pdf <- tmp


## ===== residuals/prediction errors
## ----- predictions
y1p <- y0pdf[, .(n514_m = mean(n514_m)), by = .(iso3, acat, sex, g_whoregion)]
y1p <- merge(
  y1p,
  AM[!acat %in% c('[0,5)', '[5,15)'), .(datp = n514_m, acat, sex, iso3)],
  by = c('iso3', 'acat', 'sex'),
  all.x = TRUE
)
rg <- c(0, 5)


gp <- ggplot(y1p, aes(datp, n514_m, col = acat, shape = sex)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, lty = 2) +
  coord_fixed(ratio = 1) +
  xlim(rg) +
  ylim(rg) +
  facet_wrap(~g_whoregion) +
  xlab('Data') +
  ylab('Prediction')

ggsave(here('graphs/2Predictions514.pdf'), gp)
ggsave(here('graphs/2Predictions514.png'), gp)

## which countries have the prediction outliers
## y1p[abs(1-datp/n04_m)>.5,]
(bad <- y1p[abs(n514_m - datp) > .7, as.character(unique(iso3))])

gp <- ggplot(
  data = y1p[g_whoregion %in% c('AFR', 'EMR')],
  aes(x = acat, y = datp, group = iso3, col = iso3)
) +
  facet_grid(g_whoregion ~ sex) +
  geom_point(data = y1p[iso3 %in% bad], aes(x = acat, y = datp), shape = 2) +
  geom_label(data = y1p[iso3 %in% bad], aes(x = acat, y = datp, label = iso3)) +
  geom_point() +
  geom_line() +
  theme(legend.position = "none", axis.text.x = element_text(angle = 90))

ggsave(here('graphs/2BadPredictionsOutlie514.pdf'), gp)
ggsave(here('graphs/2BadPredictionsOutlie514.png'), gp)

## ----- residuals
y1 <- y0df[, .(n514_m = mean(n514_m)), by = .(iso3, acat, sex, g_whoregion)]
y1 <- merge(
  y1,
  AM[!acat %in% c('[0,5)', '[5,15)'), .(datp = n514_m, acat, sex, iso3)],
  by = c('iso3', 'acat', 'sex'),
  all.x = TRUE
)
rg <- c(0, 5)

gp <- ggplot(y1, aes(datp, n514_m, col = acat, shape = sex)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, lty = 2) +
  coord_fixed(ratio = 1) +
  xlim(rg) +
  ylim(rg) +
  facet_wrap(~g_whoregion) +
  xlab('Data') +
  ylab('Fitted value')

ggsave(here('graphs/2Residuals514.pdf'), gp)
ggsave(here('graphs/2Residuals514.png'), gp)

## ========================
## prediction for all cns!

out <- mvregerrGS(
  ZZ,
  EPS,
  XX2,
  nchain = 5 * 4 * 50,
  burnin = 200,
  init = list(Psi = diag(ncol(ZZ)) * 5e-2, nu = 5, B = BP),
  every = 5 * 20,
  record = c('Y', 'beta'),
  XP = XP2
)

tmpp <- out$YP #PREDICTION!!

y0 <- do.call('rbind', tmpp)
colnames(y0) <- colnames(ZZ)
y0df <- as.data.table(y0)
# y0df[,iso3:=XP$iso3]
y0df[, iso3 := rep(XP$iso3, times = length(tmpp))] # rows are iteration x country
y0df[, rep := rep <- rep(1:length(tmpp), each = nrow(tmpp[[1]]))]

y0df <- melt(y0df, id = c('iso3', 'rep'))

O5 <- y0df
O5[, sex := factor(getsex(variable))]
O5[, acat := factor(getacat(variable))]
O5[, variable := NULL]
O5 <- O5[,
  .(value = mean(value), HHo5logsd = sd(value)),
  by = .(iso3, sex, acat)
] ## mean
save(O5, file = here('data/O5.Rdata'))


## check nothing ridiculous
O5 <- merge(O5, ISO[, .(iso3, g_whoregion)], by = 'iso3')

ggplot(
  data = O5,
  aes(acat, exp(value), group = paste0(iso3, sex), col = iso3)
) +
  geom_point() +
  geom_line() +
  facet_wrap(~g_whoregion) +
  theme(legend.position = 'none')

ggplot(
  data = U5,
  aes(acat, exp(value), group = paste0(iso3, sex), col = iso3)
) +
  geom_point() +
  geom_line() +
  facet_wrap(~g_whoregion) +
  theme(legend.position = 'none')

## ============ 15-24s ===============
AM[, y0v := log(1 + n1524_v / n1524_m^2)] #log
AM[, y0m := log(n1524_m)] #log

AMW <- dcast(
  AM[!acat %in% c('[0,5)', '[5,15)')],
  iso3 ~ acat + sex,
  value.var = c('y0m', 'y0v')
)

ZZ <- as.matrix(AMW[, .SD, .SDcols = names(AMW)[-1]])
EPS <- ZZ[, grepl('v', colnames(ZZ))] #variances
ZZ <- ZZ[, grepl('m', colnames(ZZ))] #means
K <- ncol(ZZ)
P <- ncol(XX2)
N <- nrow(ZZ)


out <- mvregerrGS(
  ZZ,
  EPS,
  XX2,
  nchain = 5 * 4 * 50,
  burnin = 200,
  init = list(Psi = diag(ncol(ZZ)) * 5e-2, nu = 5, B = BP),
  every = 20,
  record = c('Y', 'beta'),
  XP = XX2
)

tmp <- out$Y
tmpp <- out$YP #PREDICTION!!

y0 <- do.call('rbind', tmp)
colnames(y0) <- colnames(ZZ)
y0df <- as.data.frame(y0)
y0df$iso3 <- AMW[, as.character(iso3)]
y0df$rep <- rep(1:length(tmp), each = nrow(tmp[[1]]))
y0df <- as.data.table(y0df)
y0df <- melt(y0df, id = c('iso3', 'rep'))

y0p <- do.call('rbind', tmpp)
colnames(y0p) <- colnames(ZZ)
y0pdf <- as.data.frame(y0p)
y0pdf$iso3 <- AMW[, as.character(iso3)]
y0pdf$rep <- rep(1:length(tmp), each = nrow(tmp[[1]]))
y0pdf <- as.data.table(y0pdf)
y0pdf <- melt(y0pdf, id = c('iso3', 'rep'))


## add in acat & exp of value
y0df[, acat := factor(getacat(variable))]
y0df[, sex := factor(getsex(variable))]
y0df[, n1524_m := exp(value)]

y0pdf[, acat := factor(getacat(variable))]
y0pdf[, sex := factor(getsex(variable))]
y0pdf[, n1524_m := exp(value)]

## merge in g_whoregion
tmp <- merge(
  y0df,
  ISO[, .(iso3, g_whoregion)],
  by = 'iso3',
  all.x = TRUE,
  all.y = FALSE
)
y0df <- tmp

tmp <- merge(
  y0pdf,
  ISO[, .(iso3, g_whoregion)],
  by = 'iso3',
  all.x = TRUE,
  all.y = FALSE
)
y0pdf <- tmp


## ===== residuals/prediction errors
## ----- predictions
y1p <- y0pdf[, .(n1524_m = mean(n1524_m)), by = .(iso3, acat, sex, g_whoregion)]
y1p <- merge(
  y1p,
  AM[!acat %in% c('[0,5)', '[5,15)'), .(datp = n1524_m, acat, sex, iso3)],
  by = c('iso3', 'acat', 'sex'),
  all.x = TRUE
)
rg <- c(0, 5)


gp <- ggplot(y1p, aes(datp, n1524_m, col = acat, shape = sex)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, lty = 2) +
  coord_fixed(ratio = 1) +
  xlim(rg) +
  ylim(rg) +
  facet_wrap(~g_whoregion) +
  xlab('Data') +
  ylab('Prediction')

ggsave(here('graphs/2Predictions1524.pdf'), gp)
ggsave(here('graphs/2Predictions1524.png'), gp)

## which countries have the prediction outliers
## y1p[abs(1-datp/n04_m)>.5,]
(bad <- y1p[abs(n1524_m - datp) > .7, as.character(unique(iso3))])

gp <- ggplot(
  data = y1p[g_whoregion %in% c('AFR', 'EMR')],
  aes(x = acat, y = datp, group = iso3, col = iso3)
) +
  facet_grid(g_whoregion ~ sex) +
  geom_point(data = y1p[iso3 %in% bad], aes(x = acat, y = datp), shape = 2) +
  geom_label(data = y1p[iso3 %in% bad], aes(x = acat, y = datp, label = iso3)) +
  geom_point() +
  geom_line() +
  theme(legend.position = "none", axis.text.x = element_text(angle = 90))

ggsave(here('graphs/2BadPredictionsOutlie1524.pdf'), gp)
ggsave(here('graphs/2BadPredictionsOutlie1524.png'), gp)

## ----- residuals
y1 <- y0df[, .(n1524_m = mean(n1524_m)), by = .(iso3, acat, sex, g_whoregion)]
y1 <- merge(
  y1,
  AM[!acat %in% c('[0,5)', '[5,15)'), .(datp = n1524_m, acat, sex, iso3)],
  by = c('iso3', 'acat', 'sex'),
  all.x = TRUE
)
rg <- c(0, 5)

gp <- ggplot(y1, aes(datp, n1524_m, col = acat, shape = sex)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, lty = 2) +
  coord_fixed(ratio = 1) +
  xlim(rg) +
  ylim(rg) +
  facet_wrap(~g_whoregion) +
  xlab('Data') +
  ylab('Fitted value')

ggsave(here('graphs/2Residuals1524.pdf'), gp)
ggsave(here('graphs/2Residuals1524.png'), gp)

## ========================
## prediction for all cns!

out <- mvregerrGS(
  ZZ,
  EPS,
  XX2,
  nchain = 5 * 4 * 50,
  burnin = 200,
  init = list(Psi = diag(ncol(ZZ)) * 5e-2, nu = 5, B = BP),
  every = 5 * 20,
  record = c('Y', 'beta'),
  XP = XP2
)

tmpp <- out$YP #PREDICTION!!

y0 <- do.call('rbind', tmpp)
colnames(y0) <- colnames(ZZ)
y0df <- as.data.table(y0)
# y0df[,iso3:=XP$iso3]
y0df[, iso3 := rep(XP$iso3, times = length(tmpp))] # rows are iteration x country
y0df[, rep := rep <- rep(1:length(tmpp), each = nrow(tmpp[[1]]))]

y0df <- melt(y0df, id = c('iso3', 'rep'))

O15 <- y0df
O15[, sex := factor(getsex(variable))]
O15[, acat := factor(getacat(variable))]
O15[, variable := NULL]
O15 <- O15[,
  .(value = mean(value), HHo15logsd = sd(value)),
  by = .(iso3, sex, acat)
] ## mean
save(O15, file = here('data/O15.Rdata'))


## check nothing ridiculous
O15 <- merge(O15, ISO[, .(iso3, g_whoregion)], by = 'iso3')

ggplot(
  data = O15,
  aes(acat, exp(value), group = paste0(iso3, sex), col = iso3)
) +
  geom_point() +
  geom_line() +
  facet_wrap(~g_whoregion) +
  theme(legend.position = 'none')

ggplot(
  data = U5,
  aes(acat, exp(value), group = paste0(iso3, sex), col = iso3)
) +
  geom_point() +
  geom_line() +
  facet_wrap(~g_whoregion) +
  theme(legend.position = 'none')

## ============ 25-34s ===============
AM[, y0v := log(1 + n2534_v / n2534_m^2)] #log
AM[, y0m := log(n2534_m)] #log

AMW <- dcast(
  AM[!acat %in% c('[0,5)', '[5,15)')],
  iso3 ~ acat + sex,
  value.var = c('y0m', 'y0v')
)

ZZ <- as.matrix(AMW[, .SD, .SDcols = names(AMW)[-1]])
EPS <- ZZ[, grepl('v', colnames(ZZ))] #variances
ZZ <- ZZ[, grepl('m', colnames(ZZ))] #means
K <- ncol(ZZ)
P <- ncol(XX2)
N <- nrow(ZZ)


out <- mvregerrGS(
  ZZ,
  EPS,
  XX2,
  nchain = 5 * 4 * 50,
  burnin = 200,
  init = list(Psi = diag(ncol(ZZ)) * 5e-2, nu = 5, B = BP),
  every = 20,
  record = c('Y', 'beta'),
  XP = XX2
)

tmp <- out$Y
tmpp <- out$YP #PREDICTION!!

y0 <- do.call('rbind', tmp)
colnames(y0) <- colnames(ZZ)
y0df <- as.data.frame(y0)
y0df$iso3 <- AMW[, as.character(iso3)]
y0df$rep <- rep(1:length(tmp), each = nrow(tmp[[1]]))
y0df <- as.data.table(y0df)
y0df <- melt(y0df, id = c('iso3', 'rep'))

y0p <- do.call('rbind', tmpp)
colnames(y0p) <- colnames(ZZ)
y0pdf <- as.data.frame(y0p)
y0pdf$iso3 <- AMW[, as.character(iso3)]
y0pdf$rep <- rep(1:length(tmp), each = nrow(tmp[[1]]))
y0pdf <- as.data.table(y0pdf)
y0pdf <- melt(y0pdf, id = c('iso3', 'rep'))


## add in acat & exp of value
y0df[, acat := factor(getacat(variable))]
y0df[, sex := factor(getsex(variable))]
y0df[, n2534_m := exp(value)]

y0pdf[, acat := factor(getacat(variable))]
y0pdf[, sex := factor(getsex(variable))]
y0pdf[, n2534_m := exp(value)]

## merge in g_whoregion
tmp <- merge(
  y0df,
  ISO[, .(iso3, g_whoregion)],
  by = 'iso3',
  all.x = TRUE,
  all.y = FALSE
)
y0df <- tmp

tmp <- merge(
  y0pdf,
  ISO[, .(iso3, g_whoregion)],
  by = 'iso3',
  all.x = TRUE,
  all.y = FALSE
)
y0pdf <- tmp


## ===== residuals/prediction errors
## ----- predictions
y1p <- y0pdf[, .(n2534_m = mean(n2534_m)), by = .(iso3, acat, sex, g_whoregion)]
y1p <- merge(
  y1p,
  AM[!acat %in% c('[0,5)', '[5,15)'), .(datp = n2534_m, acat, sex, iso3)],
  by = c('iso3', 'acat', 'sex'),
  all.x = TRUE
)
rg <- c(0, 5)


gp <- ggplot(y1p, aes(datp, n2534_m, col = acat, shape = sex)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, lty = 2) +
  coord_fixed(ratio = 1) +
  xlim(rg) +
  ylim(rg) +
  facet_wrap(~g_whoregion) +
  xlab('Data') +
  ylab('Prediction')

ggsave(here('graphs/2Predictions2534.pdf'), gp)
ggsave(here('graphs/2Predictions2534.png'), gp)

## which countries have the prediction outliers
## y1p[abs(1-datp/n04_m)>.5,]
(bad <- y1p[abs(n2534_m - datp) > .7, as.character(unique(iso3))])

gp <- ggplot(
  data = y1p[g_whoregion %in% c('AFR', 'EMR')],
  aes(x = acat, y = datp, group = iso3, col = iso3)
) +
  facet_grid(g_whoregion ~ sex) +
  geom_point(data = y1p[iso3 %in% bad], aes(x = acat, y = datp), shape = 2) +
  geom_label(data = y1p[iso3 %in% bad], aes(x = acat, y = datp, label = iso3)) +
  geom_point() +
  geom_line() +
  theme(legend.position = "none", axis.text.x = element_text(angle = 90))

ggsave(here('graphs/2BadPredictionsOutlie2534.pdf'), gp)
ggsave(here('graphs/2BadPredictionsOutlie2534.png'), gp)

## ----- residuals
y1 <- y0df[, .(n2534_m = mean(n2534_m)), by = .(iso3, acat, sex, g_whoregion)]
y1 <- merge(
  y1,
  AM[!acat %in% c('[0,5)', '[5,15)'), .(datp = n2534_m, acat, sex, iso3)],
  by = c('iso3', 'acat', 'sex'),
  all.x = TRUE
)
rg <- c(0, 5)

gp <- ggplot(y1, aes(datp, n2534_m, col = acat, shape = sex)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, lty = 2) +
  coord_fixed(ratio = 1) +
  xlim(rg) +
  ylim(rg) +
  facet_wrap(~g_whoregion) +
  xlab('Data') +
  ylab('Fitted value')

ggsave(here('graphs/2Residuals514.pdf'), gp)
ggsave(here('graphs/2Residuals514.png'), gp)

## ========================
## prediction for all cns!

out <- mvregerrGS(
  ZZ,
  EPS,
  XX2,
  nchain = 5 * 4 * 50,
  burnin = 200,
  init = list(Psi = diag(ncol(ZZ)) * 5e-2, nu = 5, B = BP),
  every = 5 * 20,
  record = c('Y', 'beta'),
  XP = XP2
)

tmpp <- out$YP #PREDICTION!!

y0 <- do.call('rbind', tmpp)
colnames(y0) <- colnames(ZZ)
y0df <- as.data.table(y0)
# y0df[,iso3:=XP$iso3]
y0df[, iso3 := rep(XP$iso3, times = length(tmpp))] # rows are iteration x country
y0df[, rep := rep <- rep(1:length(tmpp), each = nrow(tmpp[[1]]))]

y0df <- melt(y0df, id = c('iso3', 'rep'))

O25 <- y0df
O25[, sex := factor(getsex(variable))]
O25[, acat := factor(getacat(variable))]
O25[, variable := NULL]
O25 <- O25[,
  .(value = mean(value), HHo25logsd = sd(value)),
  by = .(iso3, sex, acat)
] ## mean
save(O25, file = here('data/O25.Rdata'))


## check nothing ridiculous
O25 <- merge(O25, ISO[, .(iso3, g_whoregion)], by = 'iso3')

ggplot(
  data = O25,
  aes(acat, exp(value), group = paste0(iso3, sex), col = iso3)
) +
  geom_point() +
  geom_line() +
  facet_wrap(~g_whoregion) +
  theme(legend.position = 'none')

ggplot(
  data = U5,
  aes(acat, exp(value), group = paste0(iso3, sex), col = iso3)
) +
  geom_point() +
  geom_line() +
  facet_wrap(~g_whoregion) +
  theme(legend.position = 'none')

## ============ 35-44s ===============
AM[, y0v := log(1 + n3544_v / n3544_m^2)] #log
AM[, y0m := log(n3544_m)] #log

AMW <- dcast(
  AM[!acat %in% c('[0,5)', '[5,15)')],
  iso3 ~ acat + sex,
  value.var = c('y0m', 'y0v')
)

ZZ <- as.matrix(AMW[, .SD, .SDcols = names(AMW)[-1]])
EPS <- ZZ[, grepl('v', colnames(ZZ))] #variances
ZZ <- ZZ[, grepl('m', colnames(ZZ))] #means
K <- ncol(ZZ)
P <- ncol(XX2)
N <- nrow(ZZ)


out <- mvregerrGS(
  ZZ,
  EPS,
  XX2,
  nchain = 5 * 4 * 50,
  burnin = 200,
  init = list(Psi = diag(ncol(ZZ)) * 5e-2, nu = 5, B = BP),
  every = 20,
  record = c('Y', 'beta'),
  XP = XX2
)

tmp <- out$Y
tmpp <- out$YP #PREDICTION!!

y0 <- do.call('rbind', tmp)
colnames(y0) <- colnames(ZZ)
y0df <- as.data.frame(y0)
y0df$iso3 <- AMW[, as.character(iso3)]
y0df$rep <- rep(1:length(tmp), each = nrow(tmp[[1]]))
y0df <- as.data.table(y0df)
y0df <- melt(y0df, id = c('iso3', 'rep'))

y0p <- do.call('rbind', tmpp)
colnames(y0p) <- colnames(ZZ)
y0pdf <- as.data.frame(y0p)
y0pdf$iso3 <- AMW[, as.character(iso3)]
y0pdf$rep <- rep(1:length(tmp), each = nrow(tmp[[1]]))
y0pdf <- as.data.table(y0pdf)
y0pdf <- melt(y0pdf, id = c('iso3', 'rep'))


## add in acat & exp of value
y0df[, acat := factor(getacat(variable))]
y0df[, sex := factor(getsex(variable))]
y0df[, n3544_m := exp(value)]

y0pdf[, acat := factor(getacat(variable))]
y0pdf[, sex := factor(getsex(variable))]
y0pdf[, n3544_m := exp(value)]

## merge in g_whoregion
tmp <- merge(
  y0df,
  ISO[, .(iso3, g_whoregion)],
  by = 'iso3',
  all.x = TRUE,
  all.y = FALSE
)
y0df <- tmp

tmp <- merge(
  y0pdf,
  ISO[, .(iso3, g_whoregion)],
  by = 'iso3',
  all.x = TRUE,
  all.y = FALSE
)
y0pdf <- tmp


## ===== residuals/prediction errors
## ----- predictions
y1p <- y0pdf[, .(n3544_m = mean(n3544_m)), by = .(iso3, acat, sex, g_whoregion)]
y1p <- merge(
  y1p,
  AM[!acat %in% c('[0,5)', '[5,15)'), .(datp = n3544_m, acat, sex, iso3)],
  by = c('iso3', 'acat', 'sex'),
  all.x = TRUE
)
rg <- c(0, 5)


gp <- ggplot(y1p, aes(datp, n3544_m, col = acat, shape = sex)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, lty = 2) +
  coord_fixed(ratio = 1) +
  xlim(rg) +
  ylim(rg) +
  facet_wrap(~g_whoregion) +
  xlab('Data') +
  ylab('Prediction')

ggsave(here('graphs/2Predictions3544.pdf'), gp)
ggsave(here('graphs/2Predictions3544.png'), gp)

## which countries have the prediction outliers
## y1p[abs(1-datp/n04_m)>.5,]
(bad <- y1p[abs(n3544_m - datp) > .7, as.character(unique(iso3))])

gp <- ggplot(
  data = y1p[g_whoregion %in% c('AFR', 'EMR')],
  aes(x = acat, y = datp, group = iso3, col = iso3)
) +
  facet_grid(g_whoregion ~ sex) +
  geom_point(data = y1p[iso3 %in% bad], aes(x = acat, y = datp), shape = 2) +
  geom_label(data = y1p[iso3 %in% bad], aes(x = acat, y = datp, label = iso3)) +
  geom_point() +
  geom_line() +
  theme(legend.position = "none", axis.text.x = element_text(angle = 90))

ggsave(here('graphs/2BadPredictionsOutlie3544.pdf'), gp)
ggsave(here('graphs/2BadPredictionsOutlie3544.png'), gp)

## ----- residuals
y1 <- y0df[, .(n3544_m = mean(n3544_m)), by = .(iso3, acat, sex, g_whoregion)]
y1 <- merge(
  y1,
  AM[!acat %in% c('[0,5)', '[5,15)'), .(datp = n3544_m, acat, sex, iso3)],
  by = c('iso3', 'acat', 'sex'),
  all.x = TRUE
)
rg <- c(0, 5)

gp <- ggplot(y1, aes(datp, n3544_m, col = acat, shape = sex)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, lty = 2) +
  coord_fixed(ratio = 1) +
  xlim(rg) +
  ylim(rg) +
  facet_wrap(~g_whoregion) +
  xlab('Data') +
  ylab('Fitted value')

ggsave(here('graphs/2Residuals3544.pdf'), gp)
ggsave(here('graphs/2Residuals3544.png'), gp)

## ========================
## prediction for all cns!

out <- mvregerrGS(
  ZZ,
  EPS,
  XX2,
  nchain = 5 * 4 * 50,
  burnin = 200,
  init = list(Psi = diag(ncol(ZZ)) * 5e-2, nu = 5, B = BP),
  every = 5 * 20,
  record = c('Y', 'beta'),
  XP = XP2
)

tmpp <- out$YP #PREDICTION!!

y0 <- do.call('rbind', tmpp)
colnames(y0) <- colnames(ZZ)
y0df <- as.data.table(y0)
# y0df[,iso3:=XP$iso3]
y0df[, iso3 := rep(XP$iso3, times = length(tmpp))] # rows are iteration x country
y0df[, rep := rep <- rep(1:length(tmpp), each = nrow(tmpp[[1]]))]

y0df <- melt(y0df, id = c('iso3', 'rep'))

O35 <- y0df
O35[, sex := factor(getsex(variable))]
O35[, acat := factor(getacat(variable))]
O35[, variable := NULL]
O35 <- O35[,
  .(value = mean(value), HHo35logsd = sd(value)),
  by = .(iso3, sex, acat)
] ## mean
save(O35, file = here('data/O35.Rdata'))


## check nothing ridiculous
O35 <- merge(O35, ISO[, .(iso3, g_whoregion)], by = 'iso3')

ggplot(
  data = O35,
  aes(acat, exp(value), group = paste0(iso3, sex), col = iso3)
) +
  geom_point() +
  geom_line() +
  facet_wrap(~g_whoregion) +
  theme(legend.position = 'none')

ggplot(
  data = U5,
  aes(acat, exp(value), group = paste0(iso3, sex), col = iso3)
) +
  geom_point() +
  geom_line() +
  facet_wrap(~g_whoregion) +
  theme(legend.position = 'none')

## ============ 45-54s ===============
AM[, y0v := log(1 + n4554_v / n4554_m^2)] #log
AM[, y0m := log(n4554_m)] #log

AMW <- dcast(
  AM[!acat %in% c('[0,5)', '[5,15)')],
  iso3 ~ acat + sex,
  value.var = c('y0m', 'y0v')
)

ZZ <- as.matrix(AMW[, .SD, .SDcols = names(AMW)[-1]])
EPS <- ZZ[, grepl('v', colnames(ZZ))] #variances
ZZ <- ZZ[, grepl('m', colnames(ZZ))] #means
K <- ncol(ZZ)
P <- ncol(XX2)
N <- nrow(ZZ)


out <- mvregerrGS(
  ZZ,
  EPS,
  XX2,
  nchain = 5 * 4 * 50,
  burnin = 200,
  init = list(Psi = diag(ncol(ZZ)) * 5e-2, nu = 5, B = BP),
  every = 20,
  record = c('Y', 'beta'),
  XP = XX2
)

tmp <- out$Y
tmpp <- out$YP #PREDICTION!!

y0 <- do.call('rbind', tmp)
colnames(y0) <- colnames(ZZ)
y0df <- as.data.frame(y0)
y0df$iso3 <- AMW[, as.character(iso3)]
y0df$rep <- rep(1:length(tmp), each = nrow(tmp[[1]]))
y0df <- as.data.table(y0df)
y0df <- melt(y0df, id = c('iso3', 'rep'))

y0p <- do.call('rbind', tmpp)
colnames(y0p) <- colnames(ZZ)
y0pdf <- as.data.frame(y0p)
y0pdf$iso3 <- AMW[, as.character(iso3)]
y0pdf$rep <- rep(1:length(tmp), each = nrow(tmp[[1]]))
y0pdf <- as.data.table(y0pdf)
y0pdf <- melt(y0pdf, id = c('iso3', 'rep'))


## add in acat & exp of value
y0df[, acat := factor(getacat(variable))]
y0df[, sex := factor(getsex(variable))]
y0df[, n4554_m := exp(value)]

y0pdf[, acat := factor(getacat(variable))]
y0pdf[, sex := factor(getsex(variable))]
y0pdf[, n4554_m := exp(value)]

## merge in g_whoregion
tmp <- merge(
  y0df,
  ISO[, .(iso3, g_whoregion)],
  by = 'iso3',
  all.x = TRUE,
  all.y = FALSE
)
y0df <- tmp

tmp <- merge(
  y0pdf,
  ISO[, .(iso3, g_whoregion)],
  by = 'iso3',
  all.x = TRUE,
  all.y = FALSE
)
y0pdf <- tmp


## ===== residuals/prediction errors
## ----- predictions
y1p <- y0pdf[, .(n4554_m = mean(n4554_m)), by = .(iso3, acat, sex, g_whoregion)]
y1p <- merge(
  y1p,
  AM[!acat %in% c('[0,5)', '[5,15)'), .(datp = n4554_m, acat, sex, iso3)],
  by = c('iso3', 'acat', 'sex'),
  all.x = TRUE
)
rg <- c(0, 5)


gp <- ggplot(y1p, aes(datp, n4554_m, col = acat, shape = sex)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, lty = 2) +
  coord_fixed(ratio = 1) +
  xlim(rg) +
  ylim(rg) +
  facet_wrap(~g_whoregion) +
  xlab('Data') +
  ylab('Prediction')

ggsave(here('graphs/2Predictions4554.pdf'), gp)
ggsave(here('graphs/2Predictions4554.png'), gp)

## which countries have the prediction outliers
## y1p[abs(1-datp/n04_m)>.5,]
(bad <- y1p[abs(n4554_m - datp) > .7, as.character(unique(iso3))])

gp <- ggplot(
  data = y1p[g_whoregion %in% c('AFR', 'EMR')],
  aes(x = acat, y = datp, group = iso3, col = iso3)
) +
  facet_grid(g_whoregion ~ sex) +
  geom_point(data = y1p[iso3 %in% bad], aes(x = acat, y = datp), shape = 2) +
  geom_label(data = y1p[iso3 %in% bad], aes(x = acat, y = datp, label = iso3)) +
  geom_point() +
  geom_line() +
  theme(legend.position = "none", axis.text.x = element_text(angle = 90))

ggsave(here('graphs/2BadPredictionsOutlie4554.pdf'), gp)
ggsave(here('graphs/2BadPredictionsOutlie4554.png'), gp)

## ----- residuals
y1 <- y0df[, .(n4554_m = mean(n4554_m)), by = .(iso3, acat, sex, g_whoregion)]
y1 <- merge(
  y1,
  AM[!acat %in% c('[0,5)', '[5,15)'), .(datp = n4554_m, acat, sex, iso3)],
  by = c('iso3', 'acat', 'sex'),
  all.x = TRUE
)
rg <- c(0, 5)

gp <- ggplot(y1, aes(datp, n4554_m, col = acat, shape = sex)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, lty = 2) +
  coord_fixed(ratio = 1) +
  xlim(rg) +
  ylim(rg) +
  facet_wrap(~g_whoregion) +
  xlab('Data') +
  ylab('Fitted value')

ggsave(here('graphs/2Residuals4554.pdf'), gp)
ggsave(here('graphs/2Residuals4554.png'), gp)

## ========================
## prediction for all cns!

out <- mvregerrGS(
  ZZ,
  EPS,
  XX2,
  nchain = 5 * 4 * 50,
  burnin = 200,
  init = list(Psi = diag(ncol(ZZ)) * 5e-2, nu = 5, B = BP),
  every = 5 * 20,
  record = c('Y', 'beta'),
  XP = XP2
)

tmpp <- out$YP #PREDICTION!!

y0 <- do.call('rbind', tmpp)
colnames(y0) <- colnames(ZZ)
y0df <- as.data.table(y0)
# y0df[,iso3:=XP$iso3]
y0df[, iso3 := rep(XP$iso3, times = length(tmpp))] # rows are iteration x country
y0df[, rep := rep <- rep(1:length(tmpp), each = nrow(tmpp[[1]]))]

y0df <- melt(y0df, id = c('iso3', 'rep'))

O45 <- y0df
O45[, sex := factor(getsex(variable))]
O45[, acat := factor(getacat(variable))]
O45[, variable := NULL]
O45 <- O45[,
  .(value = mean(value), HHo45logsd = sd(value)),
  by = .(iso3, sex, acat)
] ## mean
save(O45, file = here('data/O45.Rdata'))


## check nothing ridiculous
O45 <- merge(O45, ISO[, .(iso3, g_whoregion)], by = 'iso3')

ggplot(
  data = O45,
  aes(acat, exp(value), group = paste0(iso3, sex), col = iso3)
) +
  geom_point() +
  geom_line() +
  facet_wrap(~g_whoregion) +
  theme(legend.position = 'none')

ggplot(
  data = U5,
  aes(acat, exp(value), group = paste0(iso3, sex), col = iso3)
) +
  geom_point() +
  geom_line() +
  facet_wrap(~g_whoregion) +
  theme(legend.position = 'none')

## ============ 55-64s ===============
AM[, y0v := log(1 + n5564_v / n5564_m^2)] #log
AM[, y0m := log(n5564_m)] #log

AMW <- dcast(
  AM[!acat %in% c('[0,5)', '[5,15)')],
  iso3 ~ acat + sex,
  value.var = c('y0m', 'y0v')
)

ZZ <- as.matrix(AMW[, .SD, .SDcols = names(AMW)[-1]])
EPS <- ZZ[, grepl('v', colnames(ZZ))] #variances
ZZ <- ZZ[, grepl('m', colnames(ZZ))] #means
K <- ncol(ZZ)
P <- ncol(XX2)
N <- nrow(ZZ)


out <- mvregerrGS(
  ZZ,
  EPS,
  XX2,
  nchain = 5 * 4 * 50,
  burnin = 200,
  init = list(Psi = diag(ncol(ZZ)) * 5e-2, nu = 5, B = BP),
  every = 20,
  record = c('Y', 'beta'),
  XP = XX2
)

tmp <- out$Y
tmpp <- out$YP #PREDICTION!!

y0 <- do.call('rbind', tmp)
colnames(y0) <- colnames(ZZ)
y0df <- as.data.frame(y0)
y0df$iso3 <- AMW[, as.character(iso3)]
y0df$rep <- rep(1:length(tmp), each = nrow(tmp[[1]]))
y0df <- as.data.table(y0df)
y0df <- melt(y0df, id = c('iso3', 'rep'))

y0p <- do.call('rbind', tmpp)
colnames(y0p) <- colnames(ZZ)
y0pdf <- as.data.frame(y0p)
y0pdf$iso3 <- AMW[, as.character(iso3)]
y0pdf$rep <- rep(1:length(tmp), each = nrow(tmp[[1]]))
y0pdf <- as.data.table(y0pdf)
y0pdf <- melt(y0pdf, id = c('iso3', 'rep'))


## add in acat & exp of value
y0df[, acat := factor(getacat(variable))]
y0df[, sex := factor(getsex(variable))]
y0df[, n5564_m := exp(value)]

y0pdf[, acat := factor(getacat(variable))]
y0pdf[, sex := factor(getsex(variable))]
y0pdf[, n5564_m := exp(value)]

## merge in g_whoregion
tmp <- merge(
  y0df,
  ISO[, .(iso3, g_whoregion)],
  by = 'iso3',
  all.x = TRUE,
  all.y = FALSE
)
y0df <- tmp

tmp <- merge(
  y0pdf,
  ISO[, .(iso3, g_whoregion)],
  by = 'iso3',
  all.x = TRUE,
  all.y = FALSE
)
y0pdf <- tmp


## ===== residuals/prediction errors
## ----- predictions
y1p <- y0pdf[, .(n5564_m = mean(n5564_m)), by = .(iso3, acat, sex, g_whoregion)]
y1p <- merge(
  y1p,
  AM[!acat %in% c('[0,5)', '[5,15)'), .(datp = n5564_m, acat, sex, iso3)],
  by = c('iso3', 'acat', 'sex'),
  all.x = TRUE
)
rg <- c(0, 5)


gp <- ggplot(y1p, aes(datp, n5564_m, col = acat, shape = sex)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, lty = 2) +
  coord_fixed(ratio = 1) +
  xlim(rg) +
  ylim(rg) +
  facet_wrap(~g_whoregion) +
  xlab('Data') +
  ylab('Prediction')

ggsave(here('graphs/2Predictions5564.pdf'), gp)
ggsave(here('graphs/2Predictions5564.png'), gp)

## which countries have the prediction outliers
## y1p[abs(1-datp/n04_m)>.5,]
(bad <- y1p[abs(n5564_m - datp) > .7, as.character(unique(iso3))])

gp <- ggplot(
  data = y1p[g_whoregion %in% c('AFR', 'EMR')],
  aes(x = acat, y = datp, group = iso3, col = iso3)
) +
  facet_grid(g_whoregion ~ sex) +
  geom_point(data = y1p[iso3 %in% bad], aes(x = acat, y = datp), shape = 2) +
  geom_label(data = y1p[iso3 %in% bad], aes(x = acat, y = datp, label = iso3)) +
  geom_point() +
  geom_line() +
  theme(legend.position = "none", axis.text.x = element_text(angle = 90))

ggsave(here('graphs/2BadPredictionsOutlie5564.pdf'), gp)
ggsave(here('graphs/2BadPredictionsOutlie5564.png'), gp)

## ----- residuals
y1 <- y0df[, .(n5564_m = mean(n5564_m)), by = .(iso3, acat, sex, g_whoregion)]
y1 <- merge(
  y1,
  AM[!acat %in% c('[0,5)', '[5,15)'), .(datp = n5564_m, acat, sex, iso3)],
  by = c('iso3', 'acat', 'sex'),
  all.x = TRUE
)
rg <- c(0, 5)

gp <- ggplot(y1, aes(datp, n5564_m, col = acat, shape = sex)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, lty = 2) +
  coord_fixed(ratio = 1) +
  xlim(rg) +
  ylim(rg) +
  facet_wrap(~g_whoregion) +
  xlab('Data') +
  ylab('Fitted value')

ggsave(here('graphs/2Residuals5564.pdf'), gp)
ggsave(here('graphs/2Residuals5564.png'), gp)

## ========================
## prediction for all cns!

out <- mvregerrGS(
  ZZ,
  EPS,
  XX2,
  nchain = 5 * 4 * 50,
  burnin = 200,
  init = list(Psi = diag(ncol(ZZ)) * 5e-2, nu = 5, B = BP),
  every = 5 * 20,
  record = c('Y', 'beta'),
  XP = XP2
)

tmpp <- out$YP #PREDICTION!!

y0 <- do.call('rbind', tmpp)
colnames(y0) <- colnames(ZZ)
y0df <- as.data.table(y0)
# y0df[,iso3:=XP$iso3]
y0df[, iso3 := rep(XP$iso3, times = length(tmpp))] # rows are iteration x country
y0df[, rep := rep <- rep(1:length(tmpp), each = nrow(tmpp[[1]]))]

y0df <- melt(y0df, id = c('iso3', 'rep'))

O55 <- y0df
O55[, sex := factor(getsex(variable))]
O55[, acat := factor(getacat(variable))]
O55[, variable := NULL]
O55 <- O55[,
  .(value = mean(value), HHo55logsd = sd(value)),
  by = .(iso3, sex, acat)
] ## mean
save(O55, file = here('data/O55.Rdata'))


## check nothing ridiculous
O55 <- merge(O55, ISO[, .(iso3, g_whoregion)], by = 'iso3')

ggplot(
  data = O55,
  aes(acat, exp(value), group = paste0(iso3, sex), col = iso3)
) +
  geom_point() +
  geom_line() +
  facet_wrap(~g_whoregion) +
  theme(legend.position = 'none')

ggplot(
  data = U5,
  aes(acat, exp(value), group = paste0(iso3, sex), col = iso3)
) +
  geom_point() +
  geom_line() +
  facet_wrap(~g_whoregion) +
  theme(legend.position = 'none')

## ============ 65plus ===============
AM[, y0v := log(1 + n65plus_v / n65plus_m^2)] #log
AM[, y0m := log(n65plus_m)] #log

AMW <- dcast(
  AM[!acat %in% c('[0,5)', '[5,15)')],
  iso3 ~ acat + sex,
  value.var = c('y0m', 'y0v')
)

ZZ <- as.matrix(AMW[, .SD, .SDcols = names(AMW)[-1]])
EPS <- ZZ[, grepl('v', colnames(ZZ))] #variances
ZZ <- ZZ[, grepl('m', colnames(ZZ))] #means
K <- ncol(ZZ)
P <- ncol(XX2)
N <- nrow(ZZ)


out <- mvregerrGS(
  ZZ,
  EPS,
  XX2,
  nchain = 5 * 4 * 50,
  burnin = 200,
  init = list(Psi = diag(ncol(ZZ)) * 5e-2, nu = 5, B = BP),
  every = 20,
  record = c('Y', 'beta'),
  XP = XX2
)

tmp <- out$Y
tmpp <- out$YP #PREDICTION!!

y0 <- do.call('rbind', tmp)
colnames(y0) <- colnames(ZZ)
y0df <- as.data.frame(y0)
y0df$iso3 <- AMW[, as.character(iso3)]
y0df$rep <- rep(1:length(tmp), each = nrow(tmp[[1]]))
y0df <- as.data.table(y0df)
y0df <- melt(y0df, id = c('iso3', 'rep'))

y0p <- do.call('rbind', tmpp)
colnames(y0p) <- colnames(ZZ)
y0pdf <- as.data.frame(y0p)
y0pdf$iso3 <- AMW[, as.character(iso3)]
y0pdf$rep <- rep(1:length(tmp), each = nrow(tmp[[1]]))
y0pdf <- as.data.table(y0pdf)
y0pdf <- melt(y0pdf, id = c('iso3', 'rep'))


## add in acat & exp of value
y0df[, acat := factor(getacat(variable))]
y0df[, sex := factor(getsex(variable))]
y0df[, n65plus_m := exp(value)]

y0pdf[, acat := factor(getacat(variable))]
y0pdf[, sex := factor(getsex(variable))]
y0pdf[, n65plus_m := exp(value)]

## merge in g_whoregion
tmp <- merge(
  y0df,
  ISO[, .(iso3, g_whoregion)],
  by = 'iso3',
  all.x = TRUE,
  all.y = FALSE
)
y0df <- tmp

tmp <- merge(
  y0pdf,
  ISO[, .(iso3, g_whoregion)],
  by = 'iso3',
  all.x = TRUE,
  all.y = FALSE
)
y0pdf <- tmp


## ===== residuals/prediction errors
## ----- predictions
y1p <- y0pdf[,
  .(n65plus_m = mean(n65plus_m)),
  by = .(iso3, acat, sex, g_whoregion)
]
y1p <- merge(
  y1p,
  AM[!acat %in% c('[0,5)', '[5,15)'), .(datp = n65plus_m, acat, sex, iso3)],
  by = c('iso3', 'acat', 'sex'),
  all.x = TRUE
)
rg <- c(0, 5)


gp <- ggplot(y1p, aes(datp, n65plus_m, col = acat, shape = sex)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, lty = 2) +
  coord_fixed(ratio = 1) +
  xlim(rg) +
  ylim(rg) +
  facet_wrap(~g_whoregion) +
  xlab('Data') +
  ylab('Prediction')

ggsave(here('graphs/2Predictions65plus.pdf'), gp)
ggsave(here('graphs/2Predictions65plus.png'), gp)

## which countries have the prediction outliers
## y1p[abs(1-datp/n04_m)>.5,]
(bad <- y1p[abs(n65plus_m - datp) > .7, as.character(unique(iso3))])

gp <- ggplot(
  data = y1p[g_whoregion %in% c('AFR', 'EMR')],
  aes(x = acat, y = datp, group = iso3, col = iso3)
) +
  facet_grid(g_whoregion ~ sex) +
  geom_point(data = y1p[iso3 %in% bad], aes(x = acat, y = datp), shape = 2) +
  geom_label(data = y1p[iso3 %in% bad], aes(x = acat, y = datp, label = iso3)) +
  geom_point() +
  geom_line() +
  theme(legend.position = "none", axis.text.x = element_text(angle = 90))

ggsave(here('graphs/2BadPredictionsOutlie65plus.pdf'), gp)
ggsave(here('graphs/2BadPredictionsOutlie65plus.png'), gp)

## ----- residuals
y1 <- y0df[,
  .(n65plus_m = mean(n65plus_m)),
  by = .(iso3, acat, sex, g_whoregion)
]
y1 <- merge(
  y1,
  AM[!acat %in% c('[0,5)', '[5,15)'), .(datp = n65plus_m, acat, sex, iso3)],
  by = c('iso3', 'acat', 'sex'),
  all.x = TRUE
)
rg <- c(0, 5)

gp <- ggplot(y1, aes(datp, n65plus_m, col = acat, shape = sex)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, lty = 2) +
  coord_fixed(ratio = 1) +
  xlim(rg) +
  ylim(rg) +
  facet_wrap(~g_whoregion) +
  xlab('Data') +
  ylab('Fitted value')

ggsave(here('graphs/2Residuals65plus.pdf'), gp)
ggsave(here('graphs/2Residuals65plus.png'), gp)

## ========================
## prediction for all cns!

out <- mvregerrGS(
  ZZ,
  EPS,
  XX2,
  nchain = 5 * 4 * 50,
  burnin = 200,
  init = list(Psi = diag(ncol(ZZ)) * 5e-2, nu = 5, B = BP),
  every = 5 * 20,
  record = c('Y', 'beta'),
  XP = XP2
)

tmpp <- out$YP #PREDICTION!!

y0 <- do.call('rbind', tmpp)
colnames(y0) <- colnames(ZZ)
y0df <- as.data.table(y0)
# y0df[,iso3:=XP$iso3]
y0df[, iso3 := rep(XP$iso3, times = length(tmpp))] # rows are iteration x country
y0df[, rep := rep <- rep(1:length(tmpp), each = nrow(tmpp[[1]]))]

y0df <- melt(y0df, id = c('iso3', 'rep'))

O65 <- y0df
O65[, sex := factor(getsex(variable))]
O65[, acat := factor(getacat(variable))]
O65[, variable := NULL]
O65 <- O65[,
  .(value = mean(value), HHo65logsd = sd(value)),
  by = .(iso3, sex, acat)
] ## mean
save(O65, file = here('data/O65.Rdata'))


## check nothing ridiculous
O65 <- merge(O65, ISO[, .(iso3, g_whoregion)], by = 'iso3')

ggplot(
  data = O65,
  aes(acat, exp(value), group = paste0(iso3, sex), col = iso3)
) +
  geom_point() +
  geom_line() +
  facet_wrap(~g_whoregion) +
  theme(legend.position = 'none')

ggplot(
  data = U5,
  aes(acat, exp(value), group = paste0(iso3, sex), col = iso3)
) +
  geom_point() +
  geom_line() +
  facet_wrap(~g_whoregion) +
  theme(legend.position = 'none')
