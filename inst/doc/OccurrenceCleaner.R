## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## ----install, eval = FALSE----------------------------------------------------
# # install.packages("pak")
# pak::pak("gcol33/OccurrenceCleaner")

## -----------------------------------------------------------------------------
library(OccurrenceCleaner)

x <- data.frame(
  id = 1:7,
  species = c("Quercus robur", "Quercus robur", "Fagus sylvatica",
              "Fagus sylvatica", "Pinus nigra", "Pinus nigra",
              "Picea abies"),
  decimalLongitude = c(14.05, 0, 16.37, 16.37, 200, -30, 13.06),
  decimalLatitude = c(47.85, 0, 48.21, 48.21, 45, 40, 47.08)
)

## -----------------------------------------------------------------------------
f <- flag_occurrences(x, tests = c("invalid", "zero", "duplicate"))
f

## -----------------------------------------------------------------------------
f$flag_duplicate

## -----------------------------------------------------------------------------
rule <- c("invalid", "zero", "duplicate")
cleaned <- keep_unflagged(f, rule)
cleaned[, c("id", "species", "decimalLongitude", "decimalLatitude")]

## -----------------------------------------------------------------------------
f <- flag_occurrences(x)
f

## -----------------------------------------------------------------------------
summary(f)

## -----------------------------------------------------------------------------
strict <- c("invalid", "zero", "capital", "sea", "duplicate")
mild <- c("invalid", "zero", "duplicate")
t <- tally_flags(f, by = "species",
                 rules = list(strict = strict, mild = mild))
t

## -----------------------------------------------------------------------------
f200 <- flag_occurrences(x, buffers = list(capital = 200))
f200[3:4, ]

## -----------------------------------------------------------------------------
csv <- tempfile(fileext = ".csv")
write.csv(data.frame(taxon = x$species, lon = x$decimalLongitude,
                     lat = x$decimalLatitude),
          csv, row.names = FALSE)
y <- read.csv(csv)

## ----error = TRUE-------------------------------------------------------------
try({
flag_occurrences(y)
})

## -----------------------------------------------------------------------------
cols <- occ_columns(lon = "lon", lat = "lat", species = "taxon")
flag_occurrences(y, columns = cols)

## -----------------------------------------------------------------------------
cols_xy <- occ_columns(lon = "lon", lat = "lat")
print(flag_occurrences(y, columns = cols_xy), n = 3)

## ----error = TRUE-------------------------------------------------------------
try({
flag_occurrences(x, tests = "capitals")
})

## -----------------------------------------------------------------------------
fc <- flag_occurrences(x, tests = "capital")
fc$flag_capital

## ----error = TRUE-------------------------------------------------------------
try({
f3 <- flag_occurrences(x, tests = c("invalid", "zero"))
has_flag(f3, c("zero", "sea"))
})

## -----------------------------------------------------------------------------
f3 <- flag_occurrences(x, tests = c("invalid", "zero", "sea"))
has_flag(f3, c("zero", "sea"))

## -----------------------------------------------------------------------------
basis <- c(rep("HUMAN_OBSERVATION", 6), "FOSSIL_SPECIMEN")
xb <- data.frame(x, basisOfRecord = basis)
fb <- flag_occurrences(xb, tests = "basis_fossil")
fb$flag_basis_fossil

## -----------------------------------------------------------------------------
src <- tempfile("records")
dir.create(src)
vectra::write_vtr(x[1:4, ], file.path(src, "part-1.vtr"))
vectra::write_vtr(x[5:7, ], file.path(src, "part-2.vtr"))

## -----------------------------------------------------------------------------
out <- flag_occurrences(src, out = tempfile("flags"),
                        columns = occ_columns(id = "id"),
                        keep = "species", verbose = FALSE)
out

