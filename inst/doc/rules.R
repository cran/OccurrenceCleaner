## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6.5, fig.height = 4.5,
                      dev = if (nzchar(Sys.getenv("IN_PKGDOWN"))) "svglite" else "png", dpi = 96, dev.args = list(pointsize = 14))

## -----------------------------------------------------------------------------
library(OccurrenceCleaner)

set.seed(42)
n <- 3000
lon <- runif(3 * n, -10, 30)
lat <- runif(3 * n, 36, 60)
sea <- flag_occurrences(data.frame(decimalLongitude = lon, decimalLatitude = lat),
                        tests = "sea")$flag_sea
kingdoms <- sample(c("Animalia", "Plantae", "Fungi"), 60, TRUE, c(0.5, 0.4, 0.1))
sp <- sample(60, n, TRUE)
x <- data.frame(decimalLongitude = round(lon[!sea][1:n], 4),
                decimalLatitude = round(lat[!sea][1:n], 4),
                kingdom = kingdoms[sp],
                species = paste("species", sp),
                year = sample(1850:2024, n, TRUE, prob = exp(seq(-3, 0, length.out = 175))))

## -----------------------------------------------------------------------------
old <- x$year < 1970
x$coordinateUncertaintyInMeters <- round(rlnorm(n, ifelse(old, 8, 4), 1))
x$coordinateUncertaintyInMeters[sample(n, 600)] <- NA
x$basisOfRecord <- ifelse(old, "PRESERVED_SPECIMEN", "HUMAN_OBSERVATION")
x$basisOfRecord[sample(n, 15)] <- "FOSSIL_SPECIMEN"
x$issue <- ifelse(runif(n) < ifelse(old, 0.3, 0.03), "COORDINATE_ROUNDED", "")
x$issue[sample(n, 40)] <- "TAXON_MATCH_FUZZY;GEODETIC_DATUM_ASSUMED_WGS84"

## -----------------------------------------------------------------------------
capitals <- data.frame(lon = c(16.37, 2.35, 13.40, -3.70, 12.50),
                       lat = c(48.21, 48.86, 52.52, 40.42, 41.90))
i <- sample(n, 250)
cap <- i[1:150]; orig <- i[151:190]; atl <- i[191:250]
j <- sample(5, 150, TRUE)
x$decimalLongitude[cap] <- round(capitals$lon[j] + runif(150, -0.02, 0.02), 4)
x$decimalLatitude[cap] <- round(capitals$lat[j] + runif(150, -0.02, 0.02), 4)
x[orig, c("decimalLongitude", "decimalLatitude")] <- 0
x$decimalLongitude[atl] <- round(runif(60, -25, -15), 4)
x$decimalLatitude[atl] <- round(runif(60, 40, 55), 4)
x <- rbind(x, x[sample(n, 120), ])

## -----------------------------------------------------------------------------
nrow(x)
head(x[, c("species", "kingdom", "decimalLongitude", "decimalLatitude", "year",
           "coordinateUncertaintyInMeters", "issue")], 3)

## -----------------------------------------------------------------------------
cc_tests <- c("invalid", "zero", "equal", "capital", "centroid", "institution",
              "gbif_headquarters", "sea", "duplicate")
tests <- c(cc_tests, "issue_coordinate", "issue_rounded", "basis_fossil")
f <- flag_occurrences(x, tests = tests)
setdiff(names(f), names(x))

## -----------------------------------------------------------------------------
summary(f)

## ----fig.height = 6-----------------------------------------------------------
plot(f)

## -----------------------------------------------------------------------------
rules <- list(strict = setdiff(tests, "issue_rounded"),
              coordinatecleaner = setdiff(cc_tests, "duplicate"),
              minimal = c("invalid", "zero", "sea"))
s <- summary(f, rules = rules)
s[s$test == "(any)", c("rule", "n", "flagged", "pct")]

## -----------------------------------------------------------------------------
plot(s, rule = "coordinatecleaner")

## -----------------------------------------------------------------------------
s <- summary(f, rules = rules["coordinatecleaner"], by = "kingdom")
s[s$test %in% c("capital", "sea", "(any)"), ]

## ----fig.height = 5.5---------------------------------------------------------
plot(f, rules = rules["coordinatecleaner"], by = "kingdom")

## -----------------------------------------------------------------------------
t <- tally_flags(f, tests = "issue_rounded",
                 bins = list(year = c(1900, 1950, 1970, 2000)))
s <- summary(t)
s[s$test %in% c("issue_rounded", "(any)"),
  c("year_bin", "test", "n", "pct")]

## ----fig.height = 7.5---------------------------------------------------------
plot(t)

## -----------------------------------------------------------------------------
t <- tally_flags(f, tests = "issue_rounded",
                 bins = list(coordinateUncertaintyInMeters = c(100, 1000, 10000)))
s <- summary(t)
s[s$test %in% c("issue_rounded", "(any)"),
  c("coordinateUncertaintyInMeters_bin", "test", "n", "pct")]

## ----fig.height = 5-----------------------------------------------------------
plot(f, type = "map", rules = rules["coordinatecleaner"])

## -----------------------------------------------------------------------------
clean <- keep_unflagged(f, rules$coordinatecleaner)
nrow(clean)

## -----------------------------------------------------------------------------
u <- clean$coordinateUncertaintyInMeters
keep <- !is.na(clean$year) & clean$year >= 1950 & (is.na(u) | u <= 10000)
sum(keep)

