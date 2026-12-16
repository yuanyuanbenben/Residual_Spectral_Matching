#!/usr/bin/env Rscript
# Redraw Supplementary Figure S1 from the size-family simulation results
# produced by run_homo.sh size (output_homo_size/): 100 repetitions per cell,
# series new_fac, base_fac, new_nuc, base_nuc (Estimator 1, Baseline 1,
# Estimator 2, Baseline 2).
#
# Panels: Frobenius / spectral / maximum relative error vs matrix size,
#         columns r = 5, 10, 20 -> nine files
#         l2_loss_{5,10,20}.png, spectral_loss_{5,10,20}.png,
#         maximum_loss_{5,10,20}.png.
# The plotted cell means are the same numbers as Table 2 and Tables S1-S2
# (E_F, E_sp, E_inf).
#
# Usage (from simulation/):
#   Rscript plot_figS1.R
# Environment variables:
#   MC_OUTPUT  directory with the size-family CSVs (default: output_homo_size)
#   FIG_OUT    output directory for the nine PNGs (default: ../figures/figS1)

suppressPackageStartupMessages({
  library(ggplot2)
  library(reshape2)
})

outdir_csv <- Sys.getenv("MC_OUTPUT", "output_homo_size")
figdir <- Sys.getenv("FIG_OUT", "../figures/figS1")
rho <- 0.2
ms <- (2:10) * 100
dir.create(figdir, showWarnings = FALSE, recursive = TRUE)

axis_cfg <- list(
  l2  = list(title = "Frobenius norm",
             lim = list(`5` = c(0.04, 0.16), `10` = c(0.04, 0.24),
                        `20` = c(0.04, 0.32)),
             brk = list(`5` = 0.02, `10` = 0.04, `20` = 0.04)),
  sp  = list(title = "Spectral norm",
             lim = list(`5` = c(0.02, 0.11), `10` = c(0.02, 0.20),
                        `20` = c(0.02, 0.26)),
             brk = list(`5` = 0.01, `10` = 0.02, `20` = 0.02)),
  max = list(title = "Maximum norm",
             lim = list(`5` = c(0.02, 0.18), `10` = c(0.02, 0.32),
                        `20` = c(0.02, 0.42)),
             brk = list(`5` = 0.02, `10` = 0.03, `20` = 0.04))
)
name_lab <- list(l2 = "Frobenius", sp = "Spectral", max = "Maximum")
file_lab <- list(l2 = "l2_loss", sp = "spectral_loss", max = "maximum_loss")

# Returns a 9 x 12 matrix: rows m = 200..1000, columns
# [1:4] E_F, [5:8] E_sp, [9:12] E_inf, each ordered
# new_fac, base_fac, new_nuc, base_nuc.
read_errors <- function(r) {
  acc <- vector("list", length(ms))
  for (i in seq_along(ms)) {
    m <- ms[i]; n <- m / 2
    fs <- list.files(outdir_csv, pattern = sprintf(
      "^homo_size_%d_%d_%s_%d_%d_1_rep[0-9]+\\.csv$", m, n, rho, r, r),
      full.names = TRUE)
    if (length(fs) != 100L) {
      stop(sprintf("expected 100 reps for m=%d r=%d, found %d",
                   m, r, length(fs)))
    }
    x <- do.call(rbind, lapply(fs, read.csv))
    acc[[i]] <- c(mean(x$new_fac), mean(x$base_fac),
                  mean(x$new_nuc), mean(x$base_nuc),
                  mean(x$new_fac_sp), mean(x$base_fac_sp),
                  mean(x$new_nuc_sp), mean(x$base_nuc_sp),
                  mean(x$new_fac_inf), mean(x$base_fac_inf),
                  mean(x$new_nuc_inf), mean(x$base_nuc_inf))
  }
  do.call(rbind, acc)
}

make_panel <- function(r, err, dat) {
  cfg <- axis_cfg[[err]]
  key <- as.character(r)
  lo <- cfg$lim[[key]][1]; hi <- cfg$lim[[key]][2]
  br <- seq(lo, hi, cfg$brk[[key]])
  df <- data.frame(m = ms, dat[, 1:4])
  my <- melt(df, id = "m")
  colnames(my)[2] <- "Estimator"
  ggplot(my, aes(x = m, y = value, group = Estimator,
                 color = Estimator, shape = Estimator)) +
    geom_line(size = 1.2) +
    geom_point(size = 3) +
    theme_bw() +
    scale_shape_discrete(labels = c("Estimator 1", "Baseline 1",
                                    "Estimator 2", "Baseline 2")) +
    scale_colour_discrete(labels = c("Estimator 1", "Baseline 1",
                                     "Estimator 2", "Baseline 2")) +
    scale_x_continuous(name = "Matrix size m", limits = c(200, 1000),
                       breaks = seq(200, 1000, 100)) +
    scale_y_continuous(name = cfg$title, limits = c(lo, hi), breaks = br) +
    labs(title = sprintf("%s norm error with increasing m for r = %d",
                         name_lab[[err]], r)) +
    theme(panel.grid.minor = element_blank(),
          legend.position = c(.85, .83),
          legend.box.background = element_rect(color = "black"),
          axis.title.x = element_text(size = 28),
          axis.title.y = element_text(size = 28),
          axis.text.x = element_text(size = 24),
          axis.text.y = element_text(size = 24),
          legend.title = element_text(size = 28),
          legend.text = element_text(size = 28),
          plot.title = element_text(size = 28, hjust = 0.5))
}

for (r in c(5L, 10L, 20L)) {
  all_err <- read_errors(r)
  for (err in c("l2", "sp", "max")) {
    j <- match(err, c("l2", "sp", "max"))
    dat <- all_err[, ((j - 1L) * 4L + 1L):(j * 4L)]
    p <- make_panel(r, err, dat)
    f <- file.path(figdir, sprintf("%s_%d.png", file_lab[[err]], r))
    ggsave(f, plot = p, width = 12, height = 8)
    cat(sprintf("wrote %s\n", f))
  }
}

cat(sprintf("\n%d panels written to %s\n", 9L, normalizePath(figdir)))
