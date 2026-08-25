## looking at the interpretation of TBI as a function of age
## looking again
library(ggplot2)
library(data.table)
library(viridis)
library(scales)
library(geomtextpath)
library(here)

## proportion recent among HHC (neglecting community recent reinfection)
## P(recent | LHa); L = LTBI, H = HHI, a = age
PR <- function(age, lambda, pH, v = 0.2) {
  EL <- exp(-lambda * age)
  num <- ((1 - EL) * v + EL) * pH
  den <- num + (1 - EL) * (1 - v * pH)
  num / den
}

## test
PR(20, 1e-2, 0.2)

## Intermediate
RoverT <- function(age, lambda, v = 0.2, r = 0.5) {
  rd <- r + v * lambda
  A <- (1 - exp(-rd * age)) / rd
  B <- (exp(-lambda * age) - exp(-rd * age)) / (rd - lambda)
  pp <- r * (A - B) / (1 - exp(-lambda * age))
  1 - pp
}

## silly approx for testing
RoverTapp <- function(age, lambda, v = 0.2, r = 0.5) {
  num <- (1 - exp(-lambda * age)) * v / r + exp(-lambda * age) * 1 / r
  lambda * num / (1 - exp(-lambda * age))
}

## proportion recent among HHC, version 2, with community recent reinfection
PR2 <- function(age, lambda, pH, v = 0.2, r = 0.5) {
  H <- -log(1 - pH)
  T <- 1 - exp(-lambda * age)
  ## avoided infection then HH +
  ## did not avoid infection then HH + did not avoid infection, no HH but recent
  ## NOTE middle term assumes reinfection while recent
  PR.num <- (1 - T) * (1 - exp(-H)) +
    T * (1 - exp(-v * H)) + T * exp(-v * H) * RoverT(age, lambda, v, r)
  ## avoided infection then HH + did not avoid infection
  PR.denom <- (1 - T) * (1 - exp(-H)) + T
  PR.num / PR.denom
}
## test
RoverT(20, 1e-2, 0.2)
RoverTapp(20, 1e-2, 0.2)
PR(20, 1e-2, 0.2)
PR2(20, 1e-2, 0.2)


## create data for plotting
X <- expand.grid(
  age = 1:60,
  ## control variable for community rates
  TBIat30 = seq(from = 1e-2, to = 0.9, len = 100),
  ## household infection dose
  pH = c(0.2, 0.3, 0.4)
)
D <- as.data.table(X)
## convert TBI at 30 years to lambda, then calculate PR
D[, lambda := -log(1 - TBIat30) / 30]
D[, pr := PR2(age, lambda, pH)]


## better labelling:
D[, phz := fcase(
  pH == 0.2, "A",
  pH == 0.3, "B",
  pH == 0.4, "C"
)]
my_labeller <- as_labeller(
  c("A" = "p[H] == 0.2", "B" = "p[H] == 0.3", "C" = "p[H] == 0.4"),
  default = label_parsed
)


## plot
ggplot(D, aes(age, TBIat30, fill = pr, z = pr * 1e2, group = phz)) +
  geom_tile() +
  facet_wrap(~phz, nrow = 1, labeller = my_labeller) +
  scale_fill_viridis() +
  geom_textcontour(
    breaks = (1:9) * 10,
    upright = TRUE,
    straight = FALSE,
    hjust = 0.2,
    aes(label = paste0(after_stat(round(level, 0)), "%"))
  ) +
  scale_y_continuous(label = percent) +
  theme_minimal() +
  ylab("Tuberculosis infection prevalence at age 30 years") +
  xlab("Age (years)") +
  theme(legend.position = "none")

ggsave(here("graphs/PR_by_LTBI_age_cor.png"), h = 5, w = 9)
ggsave(here("outdata/upload/Figure2.pdf"), h = 5, w = 9)

## additional text outputs:
txto1 <- data.table(
  qty= "PR at age 15, TBI at 30 = 10%, pH = 0.3",
  value = PR2(15, -log(1 - 0.1) / 30, 0.3)
)
txto2 <- data.table(
  qty = "PR at age 30, TBI at 30 = 40%, pH = 0.3",
  value = PR2(30, -log(1 - 0.4) / 30, 0.3)
)
txto_pr <- rbind(txto1, txto2)
fwrite(txto_pr, here("outdata/upload/txto_pr.csv"))
