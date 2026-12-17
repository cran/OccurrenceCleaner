## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6.5, fig.height = 4,
                      dev = if (nzchar(Sys.getenv("IN_PKGDOWN"))) "svglite" else "png", dpi = 96, dev.args = list(pointsize = 14))
has_sf <- requireNamespace("sf", quietly = TRUE)
has_cc <- requireNamespace("CoordinateCleaner", quietly = TRUE)

## ----points-------------------------------------------------------------------
library(OccurrenceCleaner)

inst <- reference_points("institution")
head(inst[, c("name", "type", "source", "lon", "lat")], 3)
head(sort(table(inst$type), decreasing = TRUE))

## ----herbaria-----------------------------------------------------------------
used <- inst[inst$status != "unconfirmed", ]
herbaria <- used[used$type %in% "Herbarium", ]
nrow(herbaria)
near <- rbind(herbaria[1:3, ], used[used$type %in% "Museum", ][1:3, ])
x <- data.frame(species = "Quercus robur", decimalLongitude = near$lon + 0.005,
                decimalLatitude = near$lat)
f_all <- flag_occurrences(x, tests = "institution", buffers = list(institution = 1000))
f_herb <- flag_occurrences(x, tests = "institution", buffers = list(institution = 1000),
                           gazetteers = list(institution = herbaria))
data.frame(near = near$name, type = near$type, all = f_all$flag_institution,
           herbaria_only = f_herb$flag_institution)

## ----union, eval = has_cc-----------------------------------------------------
caps <- reference_points("capital")
both <- rbind(caps[, c("lon", "lat")], reference_points("capital", reference = "CoordinateCleaner"))
nrow(both)
y <- data.frame(city = c("Cape Town", "Naypyidaw", "Vienna"), decimalLongitude = c(18.42, 96.13, 16.37),
                decimalLatitude = c(-33.92, 19.75, 48.21))
data.frame(city = y$city,
           CoordinateCleaner = flag_occurrences(y, tests = "capital", reference = "CoordinateCleaner")$flag_capital,
           union = flag_occurrences(y, tests = "capital", gazetteers = list(capital = both))$flag_capital)

## ----inst-status--------------------------------------------------------------
table(inst$status)

## ----aohi---------------------------------------------------------------------
ah <- reference_points("aohi")
table(ah$taxon, ah$determination)
artificial <- ah[!ah$determination, ]
v <- data.frame(decimalLongitude = ah$lon[1:4] + 0.02, decimalLatitude = ah$lat[1:4])
data.frame(point = ah$notes[1:4], site = ah$determination[1:4],
           all = flag_occurrences(v, tests = "aohi")$flag_aohi,
           aggregates = flag_occurrences(v, tests = "aohi", gazetteers = list(aohi = artificial))$flag_aohi)

## ----study-area, eval = has_sf------------------------------------------------
area <- sf::st_sfc(sf::st_polygon(list(rbind(c(9.5, 46.4), c(17.2, 46.4), c(17.2, 49.0),
                                             c(9.5, 49.0), c(9.5, 46.4)))), crs = 4326)
z <- data.frame(decimalLongitude = c(16.37, 11.40, 8.54, 19.04), decimalLatitude = c(48.21, 47.26, 47.37, 47.50))
flag_occurrences(z, tests = "sea", gazetteers = list(sea = area))$flag_sea

## ----countries, eval = has_sf-------------------------------------------------
terr <- sf::st_sf(
  code = c("XA", "XB"),
  geometry = sf::st_sfc(sf::st_polygon(list(rbind(c(0, 0), c(10, 0), c(10, 10), c(0, 10), c(0, 0)))),
                        sf::st_polygon(list(rbind(c(10, 0), c(20, 0), c(20, 10), c(10, 10), c(10, 0)))),
                        crs = 4326))
w <- data.frame(decimalLongitude = c(5, 15, 15, 25), decimalLatitude = 5, countryCode = c("XA", "XB", "XA", "XA"))
flag_occurrences(w, tests = "country_mismatch", gazetteers = list(country_mismatch = terr))$flag_country_mismatch

## ----range, eval = has_sf-----------------------------------------------------
ranges <- sf::st_sf(
  species = c("Bufo bufo", "Bufo bufo", "Lacerta viridis"),
  geometry = sf::st_sfc(sf::st_polygon(list(rbind(c(-10, 36), c(30, 36), c(30, 60), c(-10, 60), c(-10, 36)))),
                        sf::st_polygon(list(rbind(c(30, 40), c(60, 40), c(60, 60), c(30, 60), c(30, 40)))),
                        sf::st_polygon(list(rbind(c(5, 40), c(30, 40), c(30, 52), c(5, 52), c(5, 40)))),
                        crs = 4326))
r <- data.frame(species = c("Bufo bufo", "Bufo bufo", "Bufo bufo", "Lacerta viridis", "Lacerta viridis",
                            "Lacerta viridis", "Rana arvalis"),
                decimalLongitude = c(10, 45, -20, 15, 15, 15, 100),
                decimalLatitude = c(50, 50, 50, 45, 52.5, 55, 10))
data.frame(r, outside = flag_occurrences(r, tests = "range", gazetteers = list(range = ranges))$flag_range,
           outside_100km = flag_occurrences(r, tests = "range", gazetteers = list(range = ranges),
                                            buffers = list(range = 100000))$flag_range)

## ----habitat------------------------------------------------------------------
h <- reference_habitat()
h[h$genus %in% c("Larus", "Zostera"), ]
mine <- rbind(h, data.frame(kingdom = "Plantae", genus = "Zostera", marine = TRUE))
x <- data.frame(kingdom = "Plantae", genus = "Zostera", decimalLongitude = 16.37, decimalLatitude = 48.21)
flag_occurrences(x, tests = "land_marine")$flag_land_marine
flag_occurrences(x, tests = "land_marine", gazetteers = list(habitat = mine))$flag_land_marine

## ----label--------------------------------------------------------------------
f <- flag_occurrences(x, tests = "institution", gazetteers = list(institution = herbaria))
attr(f, "occ_reference")

## ----cc-map, echo = FALSE-----------------------------------------------------
knitr::kable(data.frame(
  CoordinateCleaner = c("cc_cap(ref = ...)", "cc_cen(ref = ...)", "cc_inst(ref = ...)",
                        "cc_sea(ref = ...)", "cc_urb(ref = ...)", "cc_coun(ref = ..., ref_col = ...)",
                        "cc_iucn(range = ...)", "cc_aohi(taxa = ...)", "(none)"),
  OccurrenceCleaner = c("gazetteers = list(capital = points)", "gazetteers = list(centroid = points)",
                        "gazetteers = list(institution = points)", "gazetteers = list(sea = polygons)",
                        "gazetteers = list(urban = polygons)", "gazetteers = list(country_mismatch = polygons)",
                        "gazetteers = list(range = polygons)",
                        "gazetteers = list(aohi = subset of reference_points(\"aohi\"))",
                        "gazetteers = list(habitat = genera)"),
  check.names = FALSE))

