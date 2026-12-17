## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## ----input--------------------------------------------------------------------
library(OccurrenceCleaner)

set.seed(7)
make_part <- function(n, offset) {
  data.frame(
    gbifid = as.character(offset + seq_len(n)),
    kingdom = sample(c("Animalia", "Plantae", "Fungi"), n, TRUE),
    species = sample(sprintf("sp%02d", 1:30), n, TRUE),
    year = sample(1880:2024, n, TRUE),
    decimallongitude = round(runif(n, -10, 30), 3),
    decimallatitude = round(runif(n, 36, 60), 3))
}
p1 <- make_part(3000, 0)
p2 <- make_part(3000, 3000)
p3 <- make_part(3000, 6000)
p3[3000, -1] <- p1[1, -1]
src <- file.path(tempdir(), "snapshot")
dir.create(src, showWarnings = FALSE)
parts <- list(p1, p2, p3)
for (i in 1:3) {
  path <- file.path(src, sprintf("occurrence-%d.vtr", i))
  vectra::write_vtr(parts[[i]], path)
}

## ----input-files--------------------------------------------------------------
list.files(src)
head(p1, 3)

## ----flag---------------------------------------------------------------------
out <- file.path(tempdir(), "flags")
f <- flag_occurrences(src, out = out, keep = c("kingdom", "year"),
                      columns = occ_columns(id = "gbifid"))

## ----flag-print---------------------------------------------------------------
f

## ----flag-plan----------------------------------------------------------------
p <- test_plan(f)
p[!p$run, c("test", "reason")]

## ----tally--------------------------------------------------------------------
coordinatecleaner <- c("invalid", "zero", "equal", "capital", "centroid",
                       "institution", "gbif_headquarters", "sea")
t <- tally_flags(out, by = "kingdom", bins = list(year = c(1950, 2000)),
                 rules = list(coordinatecleaner = coordinatecleaner))
sel <- t[, c("kingdom", "year_bin", "n", "flagged_sea", "flagged_capital",
             "removed_coordinatecleaner")]

## ----tally-table, echo = FALSE------------------------------------------------
knitr::kable(sel)

## ----tally-share, include = FALSE---------------------------------------------
sea_share <- round(100 * sum(t$flagged_sea) / sum(t$n))
removed <- sum(t$removed_coordinatecleaner)

## ----tally-missing, error = TRUE----------------------------------------------
try({
tally_flags(out, by = "species")
})

## ----read---------------------------------------------------------------------
fungi <- vectra::filter(flagged_table(out), kingdom == "Fungi", flags != 0L)
flagged <- vectra::collect(fungi)
nrow(flagged)

## ----read-rule----------------------------------------------------------------
table(removed = has_flag(flagged$flags, coordinatecleaner))

## ----join---------------------------------------------------------------------
files <- list.files(src, full.names = TRUE)
records <- do.call(vectra::bind_rows, lapply(files, vectra::tbl))
fungi <- vectra::filter(flagged_table(out), kingdom == "Fungi", flags != 0L)
fungi <- vectra::select(fungi, gbifid, flags)
merged <- vectra::collect(vectra::inner_join(fungi, records, by = "gbifid"))
head(merged[, c("gbifid", "species", "decimallongitude", "flags")])

## ----dupl---------------------------------------------------------------------
d <- vectra::collect(flagged_table(out))
pair <- d[d$gbifid %in% c(p1$gbifid[1], p3$gbifid[3000]), ]
data.frame(gbifid = pair$gbifid, duplicate = has_flag(pair$flags, "duplicate"))

## ----node---------------------------------------------------------------------
plants <- vectra::filter(vectra::tbl(file.path(src, "occurrence-1.vtr")),
                         kingdom == "Plantae")
h <- flag_occurrences(plants, out = file.path(tempdir(), "flags-plants"),
                      keep = "kingdom", columns = occ_columns(id = "gbifid"),
                      verbose = FALSE)
h$n
p <- test_plan(h)
p[p$test %in% c("duplicate", "outlier"), c("test", "run", "reason")]

## ----resume-------------------------------------------------------------------
f <- flag_occurrences(src, out = out, keep = c("kingdom", "year"),
                      columns = occ_columns(id = "gbifid"))

## ----resume-one---------------------------------------------------------------
file.remove(file.path(out, "occurrence-2.done"))
f <- flag_occurrences(src, out = out, keep = c("kingdom", "year"),
                      columns = occ_columns(id = "gbifid"))

## ----mismatch, error = TRUE---------------------------------------------------
try({
flag_occurrences(src, out = out, keep = "kingdom",
                 columns = occ_columns(id = "gbifid"))
})

## ----layout-------------------------------------------------------------------
list.files(out)
m <- read_flagged(out)
str(m[c("tests", "layout_version", "keep", "n", "units")])

## ----progress-----------------------------------------------------------------
readLines(file.path(out, "progress.txt"))

## ----snapshot, eval = FALSE---------------------------------------------------
# snapshot <- "gbif_snapshot/occurrence.parquet"
# p <- test_plan(snapshot)
# p[!p$run, c("test", "reason")]
# 
# f <- flag_occurrences(
#   snapshot,
#   out = "flags",
#   keep = c("kingdom", "phylum", "class", "year",
#            "coordinateuncertaintyinmeters"),
#   land_scale = 50,
#   n_threads = 0)
# 
# bins <- list(year = c(1900, 1950, 1970, 1990, 2010),
#              coordinateuncertaintyinmeters = c(10, 100, 1000, 10000))
# rules <- list(coordinatecleaner = coordinatecleaner,
#               with_country = c(coordinatecleaner, "country_mismatch"))
# tally_flags(f, by = c("kingdom", "class"), bins = bins, rules = rules)

