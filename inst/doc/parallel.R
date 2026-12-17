## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6.5, fig.height = 4.5,
                      dev = if (nzchar(Sys.getenv("IN_PKGDOWN"))) "svglite" else "png", dpi = 96, dev.args = list(pointsize = 14))
has_ggplot <- requireNamespace("ggplot2", quietly = TRUE)
timings <- read.csv(system.file("extdata", "thread_timings.csv",
                                package = "OccurrenceCleaner"))
one <- timings[timings$threads == 1, ]
top <- timings[timings$threads == max(timings$threads), ]
speedup <- setNames(round(one$seconds / top$seconds, 1), one$workload)

## ----data---------------------------------------------------------------------
library(OccurrenceCleaner)
set.seed(7)
n <- 20000
x <- data.frame(species = sample(sprintf("sp%02d", 1:40), n, TRUE),
                decimalLongitude = runif(n, 6, 16),
                decimalLatitude = runif(n, 45.5, 48))
tests <- c("capital", "centroid", "sea", "outlier")
f1 <- flag_occurrences(x, tests = tests, n_threads = 1, verbose = FALSE)
f4 <- flag_occurrences(x, tests = tests, n_threads = 4, verbose = FALSE)

## ----identical----------------------------------------------------------------
identical(f4$flags, f1$flags)

## ----timings-table, echo = FALSE----------------------------------------------
wide <- reshape(timings[, c("workload", "n", "threads", "seconds")],
                idvar = c("workload", "n"), timevar = "threads",
                direction = "wide")
names(wide) <- sub("seconds.", "", names(wide))
wide$n <- format(wide$n, big.mark = ",", scientific = FALSE, trim = TRUE)
knitr::kable(wide, row.names = FALSE, col.names = c("Tests", "Records",
             paste(sort(unique(timings$threads)), "thread(s), s")),
             align = paste0("lr", strrep("r", length(unique(timings$threads)))))

## ----best, include = FALSE----------------------------------------------------
best <- do.call(rbind, lapply(split(timings, timings$workload), function(d) d[which.min(d$seconds), ]))
at <- function(w, k) timings$seconds[timings$workload == w & timings$threads == k]

## ----timings-plot, eval = has_ggplot, echo = FALSE, fig.height = 4, fig.alt = "Speedup against one thread for two sets of tests, plotted against the number of threads, with the line of ideal speedup."----
library(ggplot2)
timings$speedup <- ave(timings$seconds, timings$workload,
                       FUN = function(s) s[1] / s)
ggplot(timings, aes(threads, speedup, colour = workload)) +
  geom_abline(slope = 1, intercept = 0, linetype = 2, colour = "#5C6166") +
  annotate("text", x = 9.4, y = 8.8, label = "speedup = threads", hjust = 0,
           size = 4.2, colour = "#5C6166") +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5) +
  scale_x_continuous(breaks = sort(unique(timings$threads))) +
  coord_cartesian(xlim = c(1, max(timings$threads)), ylim = c(1, 9)) +
  scale_colour_manual(values = c("#2E6F9E", "#B5342B"), name = NULL) +
  labs(x = "threads", y = "speedup") +
  theme_minimal(base_size = 17) +
  theme(legend.position = "bottom",
        panel.background = element_rect(fill = "transparent", colour = NA),
        plot.background = element_rect(fill = "transparent", colour = NA))

