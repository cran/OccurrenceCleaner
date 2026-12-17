## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6.5, fig.height = 4.5,
                      dev = if (nzchar(Sys.getenv("IN_PKGDOWN"))) "svglite" else "png", dpi = 96, dev.args = list(pointsize = 14))
has_ggplot <- requireNamespace("ggplot2", quietly = TRUE)
has_cc <- requireNamespace("CoordinateCleaner", quietly = TRUE)

## ----layers-------------------------------------------------------------------
library(OccurrenceCleaner)

ri <- reference_info()

## ----layers-table, echo = FALSE-----------------------------------------------
wiki <- ri$layer == "institutions_wikipedia"
shown <- ri[, c("layer", "source", "version", "retrieved")]
fb <- ri$layer == "factbook"
shown$version[fb] <- substr(shown$version[fb], 1, nchar("factbook.json ") + 7)
shown$version[wiki] <- "7 page revisions (below)"
shown$source[ri$layer == "habitat"] <- "IRMNG (Rees 2026)"
shown$source[ri$layer == "aohi"] <- "AHOI (Park et al. 2023)"
shown$retrieved <- sprintf('<span style="white-space: nowrap">%s</span>',
                           shown$retrieved)
knitr::kable(shown, col.names = c("Layer", "Source", "Version / snapshot",
                                  "Retrieved"))

## ----layer-use, echo = FALSE--------------------------------------------------
knitr::kable(data.frame(
  test = c("capital", "centroid", "institution", "gbif_headquarters", "aohi", "sea", "urban", "country_mismatch",
           "sea_nonmarine, land_marine"),
  `reference data` = c("CIA World Factbook capital coordinates, Natural Earth populated places: admin-0 capitals, alternative capitals and capitals of dependent territories",
                       "CIA World Factbook, thematicmapping.org World Borders and GEOLocate country points, Natural Earth admin-0 polygon centroids and label points, admin-1 label points",
                       "CoordinateCleaner's institutions, 573 moved (565 to their Google Maps place), and the confirmed points of GBIF GRSciColl, Wikidata, Wikipedia's lists of natural history museums, BGCI, Index Herbariorum, the GBIF registry and OpenStreetMap",
                       "one fixed point, 12.58 E, 55.67 N",
                       "Artificial Hotspot Occurrence Inventory (Park et al. 2023), 308 points",
                       "Natural Earth land at 1:10 million (default), 1:50 million or 1:110 million",
                       "Natural Earth urban areas 1:50 million",
                       "Natural Earth admin-0 countries 1:50 million",
                       "the land of sea, and genus habitats from the Interim Register of Marine and Nonmarine Genera"),
  check.names = FALSE))

## ----inst-status--------------------------------------------------------------
inst <- reference_points("institution")
table(inst$source, inst$status)

## ----compare, echo = FALSE----------------------------------------------------
knitr::kable(data.frame(
  gazetteer = c("capitals", "country centroids", "province centroids", "institutions"),
  CoordinateCleaner = c("225 (one per ISO3 code)", "660 rows from the CIA World Factbook, thematicmapping.org and GEOLocate",
                        "4,645 (older Natural Earth admin-1 label points)",
                        "9,773 with coordinates (GRBio, Index Herbariorum, GBIF, BGCI, Wikipedia, GeoNames)"),
  OccurrenceCleaner = c("254: 232 Factbook capitals and 22 Natural Earth capitals, alternative capitals and dependent-territory capitals more than 20 km from a Factbook capital, marked as extension",
                        "1,585: 1,069 from the same three sources (275 Factbook, 246 World Borders, 548 GEOLocate) and 516 Natural Earth polygon centroids and label points marked as extension",
                        "4,594 (Natural Earth 5.1.1 admin-1 label points)",
                        "24,365 used by the test: CoordinateCleaner's 9,773 (573 moved, 565 of them to their Google Maps place) and 14,592 confirmed points of other sources; 10,210 unconfirmed points left out")))

## ----capitals, eval = has_cc, message = FALSE---------------------------------
x <- data.frame(city = c("Pretoria", "Cape Town", "La Paz", "Sucre", "Yangon", "Naypyidaw"),
                species = "a",
                decimalLongitude = c(28.19, 18.42, -68.15, -65.26, 96.16, 96.13),
                decimalLatitude = c(-25.75, -33.92, -16.50, -19.04, 16.80, 19.75))
data.frame(city = x$city,
           OccurrenceCleaner = flag_occurrences(x, tests = "capital")$flag_capital,
           CoordinateCleaner = flag_occurrences(x, tests = "capital", reference = "CoordinateCleaner")$flag_capital)

## ----extension, eval = has_cc-------------------------------------------------
g <- reference_points("capital")
data.frame(city = x$city,
           all = flag_occurrences(x, tests = "capital")$flag_capital,
           cc_sources = flag_occurrences(x, tests = "capital",
                                         gazetteers = list(capital = g[!g$extension, ]))$flag_capital)

## ----land-grid----------------------------------------------------------------
g <- expand.grid(decimalLongitude = seq(7.5, 15.5, by = 0.05),
                 decimalLatitude = seq(54, 58, by = 0.05))
g$species <- "a"
s110 <- flag_occurrences(g, tests = "sea", land_scale = 110)$flag_sea
s50 <- flag_occurrences(g, tests = "sea", land_scale = 50)$flag_sea
g$verdict <- ifelse(s110 & s50, "sea at both", ifelse(!s110 & !s50, "land at both",
                    ifelse(s110, "sea at 1:110 million only", "sea at 1:50 million only")))
table(g$verdict)

## ----land-map, eval = has_ggplot, fig.height = 5------------------------------
library(ggplot2)
ggplot(g, aes(decimalLongitude, decimalLatitude, fill = verdict)) +
  geom_tile() +
  scale_fill_manual(values = c(`land at both` = "#C8B88A", `sea at both` = "#A9C7E0",
                               `sea at 1:110 million only` = "#C0392B", `sea at 1:50 million only` = "#2C3E50")) +
  coord_quickmap(expand = FALSE) +
  labs(x = "longitude", y = "latitude", fill = NULL) +
  theme_minimal(base_size = 17) +
  theme(legend.position = "bottom", legend.direction = "vertical") +
  theme(panel.background = element_rect(fill = "transparent", colour = NA),
        plot.background = element_rect(fill = "transparent", colour = NA))

## ----land-share, include = FALSE----------------------------------------------
dis <- mean(s110 != s50)

## ----land-10, eval = FALSE----------------------------------------------------
# f <- flag_occurrences(x, tests = "sea", land_scale = 10)

## ----buffers------------------------------------------------------------------
x <- data.frame(species = "a", decimalLongitude = c(16.37, 16.45), decimalLatitude = c(48.21, 48.21))
flag_occurrences(x, tests = "capital")$flag_capital
flag_occurrences(x, tests = "capital", buffers = list(capital = 2000))$flag_capital

## ----stamp--------------------------------------------------------------------
f <- flag_occurrences(x, tests = c("capital", "sea"), land_scale = 50)
f
attr(f, "occ_layout_version")

## ----stamp-label--------------------------------------------------------------
flag_reference(f)

