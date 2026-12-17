## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6.5, fig.height = 4,
                      dev = if (nzchar(Sys.getenv("IN_PKGDOWN"))) "svglite" else "png", dpi = 96, dev.args = list(pointsize = 14))
has_cc <- requireNamespace("CoordinateCleaner", quietly = TRUE)

## ----data---------------------------------------------------------------------
library(OccurrenceCleaner)

fos <- data.frame(
  occurrence_no = 1:9,
  accepted_name = c("Coryphodon", "Coryphodon", "Hyracotherium", "Hyracotherium",
                    "Hyracotherium", "Mesonyx", "Mesonyx", "Mesonyx", "Uintatherium"),
  lng = c(-108.52, -108.40, -108.71, -107.95, -108.10, 0, NA, NA, -109.03),
  lat = c(44.31, 44.05, 43.92, 44.60, 44.40, 0, NA, NA, 41.62),
  cc = c("US", "US", "US", "US", "US", "US", "DE", "DE", "US"),
  min_ma = c(53.0, 55.8, 56.0, 23.0, NA, 48.6, 47.8, 47.8, 46.2),
  max_ma = c(56.0, 55.8, 52.5, 66.0, 54.0, 50.2, 49.0, 49.0, 48.6))

## ----centroid-----------------------------------------------------------------
cen <- reference_points("centroid")
de <- cen[cen$key == "ne:DEU" & cen$method == "polygon centroid", ]
de[, c("name", "method", "lon", "lat")]
fos[7:8, "lng"] <- de$lon
fos[7:8, "lat"] <- de$lat + c(0, 0.027)

## ----flag---------------------------------------------------------------------
cols <- occ_columns(lon = "lng", lat = "lat", species = "accepted_name",
                    country = "cc", id = "occurrence_no")
tests <- c("invalid", "zero", "equal", "centroid", "institution",
           "gbif_headquarters", "country_mismatch", "age_equal")
f <- flag_occurrences(fos, tests = tests, columns = cols)
f[, c("occurrence_no", "accepted_name", "min_ma", "max_ma", "flags")]

## ----keep---------------------------------------------------------------------
rule <- tests
kept <- keep_unflagged(f, rule)
kept[, c("occurrence_no", "accepted_name", "min_ma", "max_ma")]

## ----buffers------------------------------------------------------------------
f5 <- flag_occurrences(fos, tests = tests, columns = cols,
                       buffers = list(centroid = 5000))
data.frame(occurrence_no = fos$occurrence_no,
           centroid_1km = f$flag_centroid, centroid_5km = f5$flag_centroid)

## ----range--------------------------------------------------------------------
f$age_range <- f$max_ma - f$min_ma
tally_flags(f, bins = list(age_range = c(5, 15)), rules = list(all = rule))

## ----cut----------------------------------------------------------------------
kept15 <- keep_unflagged(f, rule)
kept15 <- kept15[which(kept15$age_range <= 15), ]
kept15$occurrence_no

## ----big----------------------------------------------------------------------
set.seed(5)
n <- 600
big <- data.frame(
  occurrence_no = 100 + seq_len(n),
  accepted_name = sample(c("Coryphodon", "Hyracotherium", "Mesonyx"), n, TRUE),
  lng = round(runif(n, -110, -106), 3), lat = round(runif(n, 42, 46), 3),
  cc = "US", min_ma = round(runif(n, 46, 56), 1), injected_case = "background")
big$max_ma <- big$min_ma + round(runif(n, 1, 4), 1)
i <- sample(n, 25)
big[i[1:20], c("min_ma", "max_ma", "injected_case")] <- list(23, 66, "broad_range")
big[i[21:25], c("min_ma", "max_ma", "injected_case")] <- list(99, 101, "far_age")
table(big$injected_case)

## ----outliers-----------------------------------------------------------------
otests <- c("age_range_outlier", "age_outlier", "spatiotemporal_outlier")
g <- flag_occurrences(big, tests = c(tests, otests), columns = cols)
aggregate(as.data.frame(g)[paste0("flag_", otests)],
          by = list(injected_case = g$injected_case), FUN = sum)

## ----outlier-settings---------------------------------------------------------
g2 <- flag_occurrences(big, tests = otests, columns = cols,
                       settings = list(age_range_outlier = list(mltpl = 2),
                                       age_outlier = list(seed = 7)))
colSums(as.data.frame(g2)[paste0("flag_", otests)])

## ----final--------------------------------------------------------------------
g$age_range <- g$max_ma - g$min_ma
final <- keep_unflagged(g)
final <- final[which(final$age_range <= 15), ]
nrow(final)

## ----pyrate-------------------------------------------------------------------
paths <- export_pyrate(final, file.path(tempdir(), "wyoming"), status = "extinct",
                       columns = cols, replicates = 3, seed = 1)
basename(paths)

## ----cc, eval = has_cc--------------------------------------------------------
theirs <- !CoordinateCleaner::cf_equal(fos, value = "flagged", verbose = FALSE)
data.frame(occurrence_no = fos$occurrence_no,
           OccurrenceCleaner = f$flag_age_equal, CoordinateCleaner = theirs)

## ----gbif---------------------------------------------------------------------
gb <- data.frame(
  gbifID = 1:3,
  basisOfRecord = c("HUMAN_OBSERVATION", "FOSSIL_SPECIMEN", "PRESERVED_SPECIMEN"),
  decimalLongitude = c(16.37, 11.2, 14.5), decimalLatitude = c(48.21, 50.1, 47.1))
fg <- flag_occurrences(gb, tests = c("invalid", "basis_fossil"))

## ----gbif-select--------------------------------------------------------------
keep_unflagged(fg, "basis_fossil")[, c("gbifID", "basisOfRecord")]
fg[has_flag(fg, "basis_fossil"), c("gbifID", "basisOfRecord")]

