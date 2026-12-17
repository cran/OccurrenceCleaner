## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")
has_cc <- requireNamespace("CoordinateCleaner", quietly = TRUE) &&
  requireNamespace("geosphere", quietly = TRUE)

## ----both-data, eval = has_cc-------------------------------------------------
library(OccurrenceCleaner)

set.seed(3)
caps <- cbind(lon = c(16.37, 2.35, -3.70, 13.40, 69.17), lat = c(48.21, 48.86, 40.42, 52.52, 34.53))
k <- sample(5, 4000, TRUE)
p <- geosphere::destPoint(caps[k, ], b = runif(4000, 0, 360), d = 30000 * sqrt(runif(4000)))
x <- data.frame(species = sample(c("a", "b"), 4000, TRUE),
                decimalLongitude = round(p[, 1], 4), decimalLatitude = round(p[, 2], 4))
x[1:20, 2:3] <- 0
x[21:40, 3] <- x[21:40, 2]
x[41:50, 2:3] <- round(runif(20, -0.3, 0.3), 4)

## ----both-run, eval = has_cc, message = FALSE, warning = FALSE----------------
cc <- CoordinateCleaner::clean_coordinates(
  x, lon = "decimalLongitude", lat = "decimalLatitude", species = "species",
  tests = c("capitals", "centroids", "equal", "gbif", "institutions", "zeros", "duplicates"),
  value = "spatialvalid", verbose = FALSE)
oc <- flag_occurrences(x, tests = c("invalid", "zero", "equal", "capital", "centroid",
                                    "institution", "gbif_headquarters", "duplicate"),
                       reference = "CoordinateCleaner")

## ----both-agree, eval = has_cc------------------------------------------------
pairs <- c(.zer = "zero", .equ = "equal", .cap = "capital", .cen = "centroid",
           .inst = "institution", .gbf = "gbif_headquarters", .dpl = "duplicate")
agree <- vapply(names(pairs), function(cn)
  mean((!cc[[cn]]) == oc[[paste0("flag_", pairs[[cn]])]], na.rm = TRUE), numeric(1))
knitr::kable(data.frame(CoordinateCleaner = names(pairs), OccurrenceCleaner = pairs,
                        flagged_cc = vapply(names(pairs), function(cn) sum(!cc[[cn]], na.rm = TRUE), 1),
                        flagged_oc = vapply(pairs, function(t) sum(oc[[paste0("flag_", t)]]), 1),
                        agreement = round(agree, 5)), row.names = FALSE)

## ----cc-pipe, eval = FALSE----------------------------------------------------
# library(CoordinateCleaner)
# clean <- x |>
#   cc_val() |>
#   cc_equ() |>
#   cc_zero() |>
#   cc_cap() |>
#   cc_cen() |>
#   cc_inst() |>
#   cc_gbif() |>
#   cc_sea()

## ----oc-pipe, eval = FALSE----------------------------------------------------
# clean <- x |>
#   clean_invalid() |>
#   clean_equal() |>
#   clean_zero() |>
#   clean_capital() |>
#   clean_centroid() |>
#   clean_institution() |>
#   clean_gbif_headquarters() |>
#   clean_sea()

## ----oc-flag, eval = FALSE----------------------------------------------------
# f <- flag_occurrences(x, tests = c("invalid", "equal", "zero", "capital", "centroid",
#                                    "institution", "gbif_headquarters", "sea"))
# clean <- keep_unflagged(f)

## ----oc-keep, eval = FALSE----------------------------------------------------
# near_capital <- keep_unflagged(f, tests = c("invalid", "equal", "zero", "centroid",
#                                             "institution", "gbif_headquarters", "sea"))

## ----mapping-tests, echo = FALSE----------------------------------------------
code <- function(x) paste0("`", x, "`")
knitr::kable(data.frame(
  `Test function` = c(code(c("cc_val()", "cc_zero()", "cc_equ()", "cc_cap()", "cc_cen()",
                                          "cc_inst()", "cc_gbif()", "cc_sea()", "cc_urb()", "cc_coun()",
                                          "cc_dupl()", "cc_outl()", "cc_iucn()", "cc_aohi()", "cf_equal()",
                                          "cf_age()", "cf_outl()")),
                                   '`cf_range(method = "quantile")` or `"mad"`',
                                   code(c("cd_ddmm()", "cd_round()"))),
  `tests in clean_coordinates() and others` = c("always runs; `validity` in `clean_fossils()`",
                          code(c("zeros", "equal", "capitals", "centroids", "institutions", "gbif",
                                 "seas", "urban", "countries", "duplicates", "outliers", "range",
                                 "aohi", "agesequal")),
                          "not in `clean_fossils()`",
                          code(c("spatiotemp", "temprange")),
                          "`ddmm` in `clean_dataset()`", "`periodicity` in `clean_dataset()`"),
  `tests in flag_occurrences()` = code(c("invalid", "zero", "equal", "capital", "centroid", "institution",
                       "gbif_headquarters", "sea", "urban", "country_mismatch", "duplicate", "outlier",
                       "range", "aohi", "age_equal", "age_outlier", "spatiotemporal_outlier",
                       "age_range_outlier", "dataset_ddmm", "dataset_rounded")),
  check.names = FALSE))

## ----mapping-args, echo = FALSE-----------------------------------------------
knitr::kable(data.frame(
  Setting = c("Running several tests",
              "Buffer around the reference points",
              "Options of the outlier and dataset tests",
              "Record counts for the sampling correction of the outlier test",
              "Your own reference points",
              "Scale of the land polygons in the sea test",
              "Columns that define a duplicate",
              "Limit on the width of a fossil's age range",
              "Removing the flagged records",
              "Keeping every record with its flags"),
  CoordinateCleaner = c("`clean_coordinates()`, `clean_fossils()`, `clean_dataset()`",
                        "`capitals_rad`, `centroids_rad`, `inst_rad`, ...",
                        "`method`, `mltpl`, `size_thresh`, `replicates`, ...",
                        "`cc_outl(sampling_thresh = ...)`, counts queried from GBIF",
                        "`ref` of each test function; `capitals_ref`, `seas_ref`, ... in `clean_coordinates()`",
                        "`seas_scale` (default 50)",
                        "`cc_dupl(additions = ...)`",
                        '`cf_range(method = "time", max_range = ...)`',
                        '`value = "clean"`',
                        '`value = "flagged"` or `"spatialvalid"`'),
  OccurrenceCleaner = c("`flag_occurrences(x, tests = ...)`",
                        "`buffers = list(capital = ..., centroid = ..., institution = ...)`",
                        "`settings = list(outlier = list(method = ...), ...)`",
                        "the same option in `settings`, with the counts given as a table in `gazetteers = list(sampling = ...)`",
                        "`gazetteers = list(capital = ..., sea = ...)`",
                        "`land_scale` (default 10; 110 with `reference = \"CoordinateCleaner\"`, as `cc_sea()`)",
                        "`duplicate_by`",
                        "no test; `tally_flags(bins = ...)` on the range width",
                        "`clean_capital()` and the other cleaning functions, or `keep_unflagged(f, tests = rule)` after flagging",
                        "the flag columns; `as_spatialvalid(f)` for the `spatialvalid` layout")),
  row.names = FALSE)

## ----not-ported, echo = FALSE-------------------------------------------------
knitr::kable(data.frame(
  CoordinateCleaner = c("cc_outl(sampling_thresh = ...)", "write_pyrate()", "plot(<spatialvalid>)",
                        "summary(<spatialvalid>)", "is.spatialvalid()"),
  `what it does` = c("keeps outliers only in well-sampled countries, with record counts queried online",
                     "writes fossil occurrences as PyRate input files",
                     "maps flagged records",
                     "counts flagged records per test",
                     "checks the class of a clean_coordinates() result"),
  OccurrenceCleaner = c("the same rule, with the record counts given as a table (gazetteers = list(sampling = ...))",
                        "export_pyrate(), the same file layout",
                        "plot(f, type = \"map\")",
                        "summary(f)",
                        "the occ_flags class"),
  check.names = FALSE), row.names = FALSE)

## ----spatialvalid, eval = has_cc----------------------------------------------
sv <- as_spatialvalid(oc)
head(sv[, c(".zer", ".equ", ".cap", ".dpl", ".summary")])
summary(sv)

## ----band, eval = has_cc, message = FALSE, warning = FALSE--------------------
e <- new.env()
utils::data("countryref", package = "CoordinateCleaner", envir = e)

kabul <- unlist(
  e$countryref[
    e$countryref$iso3 == "AFG",
    c("capital.lon", "capital.lat")
  ][1, ]
)

p <- geosphere::destPoint(kabul, b = c(0, 2.5), d = 9995)

y <- data.frame(
  species = "a",
  decimalLongitude = p[, 1],
  decimalLatitude = p[, 2]
)

data.frame(
  bearing = c(0, 2.5),
  distance_m = 9995,
  cc_flagged = !CoordinateCleaner::cc_cap(
    y, value = "flagged", verbose = FALSE
  ),
  oc_flagged = flag_occurrences(
    y,
    tests = "capital",
    reference = "CoordinateCleaner"
  )$flag_capital
)

## ----zero-diff, eval = has_cc, message = FALSE, warning = FALSE---------------
z <- data.frame(species = "a", decimalLongitude = c(0, 0.3, 0.001), decimalLatitude = c(12, 0.3, 0.001))
data.frame(z[, 2:3],
           cc_flagged = !CoordinateCleaner::cc_zero(z, value = "flagged", verbose = FALSE),
           oc_flagged = flag_occurrences(z, tests = "zero")$flag_zero,
           oc_zero_buffer_0 = flag_occurrences(z, tests = "zero", buffers = list(zero = 0))$flag_zero)

## ----raster, eval = has_cc, message = FALSE, warning = FALSE------------------
set.seed(1)
n <- 12000
r <- data.frame(species = "a", decimalLongitude = c(runif(n - 20, 10, 20), runif(20, 120, 130)),
                decimalLatitude = c(runif(n - 20, 40, 50), runif(20, -30, -20)))
c(cc_flagged = sum(!CoordinateCleaner::cc_outl(r, value = "flagged", verbose = FALSE)),
  oc_flagged = sum(flag_occurrences(r, tests = "outlier")$flag_outlier))

