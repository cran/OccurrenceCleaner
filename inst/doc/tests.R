## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6.5, fig.height = 4,
                      dev = if (nzchar(Sys.getenv("IN_PKGDOWN"))) "svglite" else "png", dpi = 96, dev.args = list(pointsize = 14))
has_geosphere <- requireNamespace("geosphere", quietly = TRUE)
has_ggplot <- requireNamespace("ggplot2", quietly = TRUE)

## ----invalid------------------------------------------------------------------
library(OccurrenceCleaner)

x <- data.frame(species = "a",
                decimalLongitude = c("16.37", "abc", NA, "200", "-180"),
                decimalLatitude = c("48.21", "10", "10", "10", "-90"))
f <- flag_occurrences(x, tests = c("invalid", "zero", "sea"))
f[, c("decimalLongitude", "decimalLatitude", "flag_invalid", "flag_zero", "flag_sea")]

## ----zero-equal---------------------------------------------------------------
x <- data.frame(species = "a",
                decimalLongitude = c(0, 25.3, 0.3, 0.4, 10, -10, 10.0001),
                decimalLatitude = c(42.1, 0, 0.3, 0.4, 10, 10, 10))
f <- flag_occurrences(x, tests = c("zero", "equal"))
cbind(x[, 2:3], dist_deg = round(sqrt(x[, 2]^2 + x[, 3]^2), 3), f[, c("flag_zero", "flag_equal")])

## ----zero-buffer--------------------------------------------------------------
flag_occurrences(x[3:4, ], tests = "zero", buffers = list(zero = 1))$flag_zero
flag_occurrences(x[3:4, ], tests = "zero", buffers = list(zero = 0))$flag_zero

## ----gbif-edge, eval = has_geosphere------------------------------------------
d <- c(990, 999, 999.9, 1000.1, 1001, 1010)
p <- geosphere::destPoint(c(12.58, 55.67), b = 0, d = d)
x <- data.frame(species = "a", decimalLongitude = p[, 1], decimalLatitude = p[, 2])
data.frame(distance_m = d, flag = flag_occurrences(x, tests = "gbif_headquarters")$flag_gbif_headquarters)

## ----buffers, eval = has_geosphere--------------------------------------------
flag_occurrences(x, tests = "gbif_headquarters",
                 buffers = list(gbif_headquarters = 995))$flag_gbif_headquarters

## ----capital-sweep, eval = has_geosphere && has_ggplot, fig.height = 3.5------
set.seed(1)
m <- 3000
p <- geosphere::destPoint(c(16.37, 48.21), b = runif(m, 0, 360), d = 40000 * sqrt(runif(m)))
x <- data.frame(species = "a", decimalLongitude = p[, 1], decimalLatitude = p[, 2])
radii <- c(1, 2, 5, 10, 15, 20, 30) * 1000
share <- vapply(radii, function(r)
  mean(flag_occurrences(x, tests = "capital", buffers = list(capital = r))$flag_capital), numeric(1))
library(ggplot2)
ggplot(data.frame(km = radii / 1000, share = share), aes(km, share)) +
  geom_line(linewidth = 1) + geom_point(size = 2.5) +
  scale_y_continuous(labels = function(v) paste0(100 * v, " %")) +
  labs(x = "capital buffer (km)", y = "records flagged") +
  theme_minimal(base_size = 17) +
  theme(panel.background = element_rect(fill = "transparent", colour = NA),
        plot.background = element_rect(fill = "transparent", colour = NA))

## ----sea-scale----------------------------------------------------------------
x <- data.frame(species = "a", decimalLongitude = c(12.58, 16.37, -30),
                decimalLatitude = c(55.67, 48.21, 40))
data.frame(x[, 2:3],
           sea_110 = flag_occurrences(x, tests = "sea")$flag_sea,
           sea_50 = flag_occurrences(x, tests = "sea", land_scale = 50)$flag_sea)

## ----habitat------------------------------------------------------------------
x <- data.frame(kingdom = c("Plantae", "Animalia", "Animalia", "Animalia"),
                genus = c("Quercus", "Asterias", "Asterias", "Larus"),
                decimalLongitude = c(-30, 16.37, -30, -30), decimalLatitude = c(40, 48.21, 40, 40))
f <- flag_occurrences(x, tests = c("sea", "sea_nonmarine", "land_marine"))
f[, c("genus", "flag_sea", "flag_sea_nonmarine", "flag_land_marine")]

## ----urban--------------------------------------------------------------------
x <- data.frame(species = "a", decimalLongitude = c(16.37, 16.51, 15.3),
                decimalLatitude = c(48.21, 48.25, 47.5))
flag_occurrences(x, tests = c("urban", "capital"))[, c("decimalLongitude", "decimalLatitude",
                                                     "flag_urban", "flag_capital")]

## ----country------------------------------------------------------------------
x <- data.frame(species = "a", decimalLongitude = c(16.37, 16.37, 16.37, 16.37, 16.37, -30),
                decimalLatitude = c(48.21, 48.21, 48.21, 48.21, 48.21, 40),
                countryCode = c("AT", "AUT", " at ", "DE", NA, "PT"))
f <- flag_occurrences(x, tests = "country_mismatch")
f[, c("countryCode", "flag_country_mismatch")]

## ----dupl---------------------------------------------------------------------
x <- data.frame(species = c("a", "a", "a", "b", "a"),
                decimalLongitude = c(16.37, 16.37, 16.37, 16.37, 16.3701),
                decimalLatitude = 48.21,
                eventDate = c("2020-05-01", "2020-05-01", "2021-06-03", "2020-05-01", "2020-05-01"))
f <- flag_occurrences(x, tests = "duplicate")
f$flag_duplicate

## ----dupl-args----------------------------------------------------------------
flag_occurrences(x, tests = "duplicate", duplicate_by = "eventDate")$flag_duplicate
flag_occurrences(x, tests = "duplicate", duplicate_cell = 0.01)$flag_duplicate

## ----issues-------------------------------------------------------------------
x <- data.frame(issue = c("COORDINATE_ROUNDED;GEODETIC_DATUM_ASSUMED_WGS84",
                          "TAXON_MATCH_FUZZY", "recorded_date_unlikely", "", NA,
                          "PRESUMED_SWAPPED_COORDINATE;COUNTRY_COORDINATE_MISMATCH"))
iss <- c("issue_coordinate", "issue_taxon", "issue_date", "issue_rounded")
f <- flag_occurrences(x, tests = iss)
cbind(issue = x$issue, f[paste0("flag_", iss)])

## ----issue-groups, echo = FALSE, results = "asis"-----------------------------
groups <- OccurrenceCleaner:::.issue_groups
for (g in names(groups)) {
  cat("**`", g, "`**\n\n", paste0("- `", groups[[g]], "`", collapse = "\n"), "\n\n", sep = "")
}

## ----basis--------------------------------------------------------------------
x <- data.frame(basisOfRecord = c("HUMAN_OBSERVATION", "LIVING_SPECIMEN", "FOSSIL_SPECIMEN", "PRESERVED_SPECIMEN"),
                establishmentMeans = c(NA, "MANAGED", "NATIVE", "Naturalised"))
f <- flag_occurrences(x, tests = c("basis_fossil", "basis_living", "establishment_introduced",
                                   "establishment_managed"))
f[, -(1:3)]

## ----columns------------------------------------------------------------------
x <- data.frame(taxon = "a", X = 16.37, Y = 48.21)

flag_occurrences(
  x,
  tests = c("capital", "duplicate"),
  columns = occ_columns(lon = "X", lat = "Y", species = "taxon")
)$flags

## ----layout-------------------------------------------------------------------
catalogue <- flag_tests()[, c("bit", "test", "definition", "needs", "equivalent")]

## ----layout-table, echo = FALSE-----------------------------------------------
knitr::kable(catalogue, row.names = FALSE)

## ----mask---------------------------------------------------------------------
flag_mask(c("zero", "capital"))
has_flag(c(0L, 2L, 8L, 10L, 16L), c("zero", "capital"))

## ----defaults-----------------------------------------------------------------
x <- data.frame(species = "a", decimalLongitude = 16.37, decimalLatitude = 48.21)
p <- test_plan(x)
p$test[p$run]

