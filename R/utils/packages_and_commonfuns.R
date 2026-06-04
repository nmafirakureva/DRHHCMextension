library(HEdtree)
library(data.table)
library(glue)
library(ggplot2)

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
    "inctb", "rsinctb", "rrinctb",
    "incdeaths", "prevdeaths", "deaths", "lys"
  ),
  varname = c(
    "Household contacts", "PT courses", "RR-ATT", "RS-ATT", "Cost",
    "Adverse Events", "Serious Adverse Events",
    "Incident TB episodes",
    "Incident RS-TB episodes", "Incident RR-TB episodes",
    "Incident TB deaths",
    "Prevalent TB deaths", "Total TB deaths", "DALYs"
  )
)

gh <- function(x) glue(here::here(x))

ssum <- function(x) sqrt(sum(x^2))

## other formatters:
getmid <- function(x) {
  unlist(lapply(x, function(y) strsplit(y, split = " ")[[1]][1]))
}
makenum <- function(x) as.numeric(gsub(",", "", x))

## graph utilities
absspace <- function(x, ...) {
  format(abs(x), ..., big.mark = " ", scientific = FALSE, trim = TRUE)
}

## graph utilities
rot45 <- theme(axis.text.x = element_text(angle = 45, hjust = 1))
pnlth <- theme(
  axis.text.x = element_text(angle = 45, hjust = 1),
  panel.grid.major = element_line(colour = "grey"),
  panel.grid.minor = element_line(colour = "grey"),
  strip.background = element_blank(),
  legend.position = "top",
  panel.border = element_rect(colour = "black", fill = NA)
)


## data utilities
see <- function(x, ns = 3) {
  formatC(signif(x, ns), big.mark = ",", format = "fg")
} # for reading big numbers
lo <- function(x) quantile(x, .025)
hi <- function(x) quantile(x, .975)
tv <- function(x) tableHTML::tableHTML(x) # looking at tables
fmean <- function(x) mean(x[is.finite(x)]) # a mean for finite (no NA or Inf)
gh <- function(x) glue(here(x))
seehere <- function(x) {
  paste0(
    see(mean(x)),
    " (",
    see(lo(x)),
    " - ",
    see(hi(x)),
    ")"
  )
}

getmidz <- function(x) {
  x <- gsub("\\(.+\\)", "", x)
  x <- gsub(",", "", x)
  x <- gsub("\\s+", "", x)
  as.numeric(x)
}

## function to extract numbers from "x (y-z)" format
xyz_to_mlh <- function(x) {
  x <- gsub(" - ", "to", x)
  x <- gsub("\\s+", "", x)
  x <- gsub(",", "", x)
  m <- as.numeric(gsub("\\(.+\\)", "", x))
  y <- gsub(".*\\((.+)\\)", "\\1", x)
  yl <- strsplit(y, split = "to")
  l <- unlist(lapply(yl, function(x) as.numeric(x[1])))
  h <- unlist(lapply(yl, function(x) as.numeric(x[2])))
  return(list(m = m, l = l, h = h))
}

## test
test_item <- rep("1,234 (567 to -890)", 2)
test_item2 <- "-608 (-819 - -437)"
xyz_to_mlh(test_item)
xyz_to_mlh(test_item2)


## NOTE costs: LVX < MXF; DLM < BDQ
## function for doing by regimen and intervention
makehilo <- function(X, cls) {
  Xm <- X[,
    lapply(.SD, mean),
    by = .(`PT regimen`, intervention),
    .SDcols = cls
  ]
  Xh <- X[, lapply(.SD, hi), by = .(`PT regimen`, intervention), .SDcols = cls]
  Xl <- X[, lapply(.SD, lo), by = .(`PT regimen`, intervention), .SDcols = cls]
  clslo <- paste0(cls, ".lo")
  clshi <- paste0(cls, ".hi")
  names(Xl)[names(Xl) %in% cls] <- clslo
  names(Xh)[names(Xh) %in% cls] <- clshi
  Xlmh <- merge(Xm, Xl, by = c("PT regimen", "intervention"))
  Xlmh <- merge(Xlmh, Xh, by = c("PT regimen", "intervention"))
  acls <- c(cls, clslo, clshi)
  Xlmh[, (acls) := lapply(.SD, see), .SDcols = acls]
  for (nm in cls) {
    nnm <- paste0(nm, ".all")
    Xlmh[,
      (nm) := paste0(
        Xlmh[[nm]],
        " (",
        Xlmh[[paste0(nm, ".lo")]],
        " - ",
        Xlmh[[paste0(nm, ".hi")]],
        ")"
      )
    ]
  }
  Xlmh
}


## convert -ve to +ve for prevented
reformatDdeath <- function(x) {
  x <- as.character(x)
  front <- strsplit(x, split = " \\(")
  front <- unlist(lapply(front, function(x) gsub("-", "", x[1])))
  pattern <- "(\\(.*?\\))"
  matches <- gregexpr(pattern, test)
  overlap <- regmatches(test, matches)
  overlapclean <- unlist(overlap)
  overlapclean <- gsub("\\(|\\)", "", overlapclean)
  oversplit <- strsplit(overlapclean, split = " - ")
  oversplit <- lapply(oversplit, rev)
  oversplit <- lapply(oversplit, function(x) gsub("-", "", x))
  oversplit <- lapply(
    oversplit,
    function(x) paste0("(", x[1], " to ", x[2], ")")
  )
  front[front != "0"] <- paste0(front[front != "0"], " ", oversplit)
  front
}

