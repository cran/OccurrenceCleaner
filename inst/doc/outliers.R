## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6.5, fig.height = 4.5,
                      dev = if (nzchar(Sys.getenv("IN_PKGDOWN"))) "svglite" else "png", dpi = 96, dev.args = list(pointsize = 14))
has_ggplot <- requireNamespace("ggplot2", quietly = TRUE)
options(knitr.kable.NA = "")

## ----data---------------------------------------------------------------------
library(OccurrenceCleaner)

set.seed(11)
sp <- data.frame(species = c("Erica carnea", "Gentiana verna", "Pinus mugo", "Salix retusa"),
                 lon = c(12, 10, 14, 11), lat = c(47, 46.5, 47.5, 46.8), sd = c(1.5, 2, 1, 1.2),
                 n = c(400, 250, 300, 6))
x <- do.call(rbind, lapply(seq_len(nrow(sp)), function(i)
  data.frame(species = sp$species[i], decimalLongitude = round(rnorm(sp$n[i], sp$lon[i], sp$sd[i]), 5),
             decimalLatitude = round(rnorm(sp$n[i], sp$lat[i], sp$sd[i] / 2), 5))))
x$datasetKey <- sample(c("survey-a", "survey-b", "herbarium"), nrow(x), TRUE)
x$truth <- "clean"

## ----errors-------------------------------------------------------------------
far <- data.frame(species = c("Erica carnea", "Erica carnea", "Gentiana verna", "Pinus mugo", "Pinus mugo"),
                  decimalLongitude = c(-74.0, 151.2, 2.35, 12.1, 37.6), decimalLatitude = c(40.7, -33.9, 48.86, 47.3, 55.8),
                  datasetKey = "herbarium", truth = c("far", "far", "far", "clean", "far"))
ddmm <- data.frame(species = sample(sp$species[1:3], 300, TRUE),
                   decimalLongitude = floor(runif(300, 8, 16)) + sample(0:59, 300, TRUE) / 100,
                   decimalLatitude = floor(runif(300, 45, 48)) + sample(0:59, 300, TRUE) / 100,
                   datasetKey = "atlas-ddmm", truth = "ddmm")
grid <- data.frame(species = sample(sp$species[1:3], 300, TRUE),
                   decimalLongitude = round(runif(300, 8, 16) * 4) / 4 + 0.125,
                   decimalLatitude = round(runif(300, 45, 48) * 4) / 4 + 0.125,
                   datasetKey = "atlas-grid", truth = "grid")
x <- rbind(x, far, ddmm, grid)

## ----data-preview-------------------------------------------------------------
head(x, 3)
table(x$datasetKey, x$truth)

## ----outlier------------------------------------------------------------------
f <- flag_occurrences(x, tests = c("invalid", "outlier"))
table(truth = f$truth, outlier = f$flag_outlier)

## ----methods------------------------------------------------------------------
m <- sapply(c("quantile", "mad", "distance"), function(meth)
  tapply(flag_occurrences(x, tests = "outlier", settings = list(outlier = list(method = meth)))$flag_outlier,
         x$truth, sum))
knitr::kable(m)

## ----map, fig.height = 5------------------------------------------------------
plot(f, type = "map", rules = list(outlier = "outlier"))

## ----sampling-----------------------------------------------------------------
counts <- data.frame(country = c("US", "AU", "FR", "RU", "AT", "DE", "IT", "CH", "SI"),
                     records = c(4e8, 1.2e8, 1e8, 6e6, 2.5e7, 1.8e8, 5e7, 4e7, 6e6))
fs <- flag_occurrences(x, tests = c("invalid", "outlier"), gazetteers = list(sampling = counts),
                       settings = list(outlier = list(sampling_thresh = 0.25)))
x[fs$flag_outlier != f$flag_outlier, c("species", "decimalLongitude", "decimalLatitude")]

## ----large--------------------------------------------------------------------
big <- data.frame(species = "Rhododendron ferrugineum",
                  decimalLongitude = c(rnorm(15000, 11, 1.5), -3.7),
                  decimalLatitude = c(rnorm(15000, 46.8, 0.6), 40.4))
system.time(fb <- flag_occurrences(big, tests = "outlier"))
which(fb$flag_outlier)

## ----datasets-----------------------------------------------------------------
d <- flag_occurrences(x, tests = c("invalid", "dataset_ddmm", "dataset_rounded"))
knitr::kable(aggregate(as.data.frame(d)[c("flag_dataset_ddmm", "flag_dataset_rounded")],
                       by = list(dataset = d$datasetKey), FUN = all))

## ----decimals, eval = has_ggplot, fig.height = 4------------------------------
library(ggplot2)
dec <- data.frame(dataset = x$datasetKey,
                  lon = x$decimalLongitude %% 1, lat = x$decimalLatitude %% 1)
dec <- dec[dec$dataset %in% c("survey-a", "atlas-ddmm", "atlas-grid"), ]
ggplot(dec, aes(lon, lat)) +
  geom_point(size = 0.8, colour = "#2E6F9E") +
  facet_wrap(~dataset) +
  coord_equal() +
  scale_x_continuous(breaks = c(0, 0.5, 1)) +
  scale_y_continuous(breaks = c(0, 0.5, 1)) +
  labs(x = "decimal part of longitude", y = "decimal part of latitude") +
  theme_minimal(base_size = 17) +
  theme(panel.spacing = unit(2, "lines"),
        panel.background = element_rect(fill = "transparent", colour = NA),
        plot.background = element_rect(fill = "transparent", colour = NA))

## ----aohi---------------------------------------------------------------------
ah <- reference_points("aohi")
h <- data.frame(species = "Erica carnea", decimalLongitude = ah$lon[ah$taxon == "Plantae"][1:3] + 0.03,
                decimalLatitude = ah$lat[ah$taxon == "Plantae"][1:3])
data.frame(hotspot = ah$notes[ah$taxon == "Plantae"][1:3],
           flagged = flag_occurrences(h, tests = "aohi")$flag_aohi)

## ----rule---------------------------------------------------------------------
all_f <- flag_occurrences(x, tests = c("invalid", "outlier", "dataset_ddmm", "dataset_rounded", "aohi"))
t <- tally_flags(all_f, by = "datasetKey",
                 rules = list(grouped = c("outlier", "dataset_ddmm", "dataset_rounded", "aohi")))
knitr::kable(t[, c("datasetKey", "n", "flagged_outlier", "flagged_dataset_ddmm",
                   "flagged_dataset_rounded", "flagged_aohi", "removed_grouped", "kept_grouped")])

## ----stream-------------------------------------------------------------------
src <- file.path(tempdir(), "parts"); dir.create(src, showWarnings = FALSE)
for (i in 1:3) vectra::write_vtr(x[seq(i, nrow(x), 3), ], file.path(src, sprintf("part-%d.vtr", i)))
out <- file.path(tempdir(), "flags-grouped")
s <- flag_occurrences(src, tests = c("invalid", "outlier", "dataset_ddmm", "dataset_rounded"),
                      out = out, keep = c("species", "datasetKey"), verbose = FALSE)
st <- tally_flags(s, by = "datasetKey", rules = list(grouped = c("outlier", "dataset_ddmm", "dataset_rounded")))
identical(st$removed_grouped, tally_flags(flag_occurrences(x, tests = c("invalid", "outlier", "dataset_ddmm",
                                                                       "dataset_rounded")),
                                          by = "datasetKey",
                                          rules = list(grouped = c("outlier", "dataset_ddmm", "dataset_rounded")))$removed_grouped)

