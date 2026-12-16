#!/usr/bin/env Rscript
# Matrix-denoising sweep (paper Table 1, Section 2.2).
#
# Fixes with respect to the original script:
#   1. base::svd replaces svd::propack.svd.  propack raised errors inside
#      foreach and the failed cells were silently dropped, so the published
#      table rows were no longer aligned with their sigma labels.
#   2. The rank-r spectrum of M_0 is lambda_plus * (1 + ((r-1):0)/100);
#      the original r = 20 branch had 1.0 where 1.10 was intended.
#   3. The RMT shrinker sets the bulk branch to zero (the original kept the
#      observed singular values there).
#   4. All error measures use base svd (the definitions of the original
#      error_measure_func are unchanged).
#
# For each r in {5, 10, 20} and each noise level multi = 1..100
# (sigma = multi * 0.5 / 100) the script writes
#   output_denoise/denoising_loss_{fac,nul,rmt,level}_500_250_{r}_{r}_.csv
# with 100 rows (Monte Carlo means over 100 repetitions, seed = multi) and
# columns
#   X1 = ||M_hat - M_0||_F / sqrt(m n)
#   X2 = ||M_hat - M_0||_2 / sqrt(m)
#   X3 = max_ij |M_hat - M_0|_ij
#   X4 = subspace loss.
# Table 1 reports the relative Frobenius error in units of 10^-1,
#   10 * ||M_hat - M_0||_F / ||M_0||_F
# = 10 * sqrt(m n) * X1 / ||M_0||_F,
# where ||M_0||_F = lambda_plus * sqrt(sum((1 + ((r-1):0)/100)^2)).
#
# Usage (from simulation/):
#   Rscript matrix_denoising.R
# Environment variables:
#   DENOISE_CORES  workers, default min(8, detectCores())
#   DENOISE_OUT    output directory, default "output_denoise"
#   DENOISE_R      comma-separated ranks, default "5,10,20"

suppressPackageStartupMessages({
  library(foreach)
  library(doParallel)
})

m <- 500L
n <- 250L
p <- n / m
sigma0 <- 1
lambda_plus <- sqrt(m) * sigma0 * (1 + sqrt(p))

# Base svd with retry: dgesdd occasionally fails to converge on a single
# matrix; retry, then fall back to the eigendecomposition of crossprod(x).
svd_safe <- function(x, nu = min(dim(x)), nv = min(dim(x))) {
  res <- tryCatch(base::svd(x, nu = nu, nv = nv), error = function(e) e)
  if (!inherits(res, "error")) return(res)
  res <- tryCatch(base::svd(x, nu = nu, nv = nv), error = function(e) e)
  if (!inherits(res, "error")) return(res)
  ev <- eigen(crossprod(x), symmetric = TRUE)
  d <- sqrt(pmax(ev$values, 0))
  V <- ev$vectors
  keep <- d > max(d) * 1e-8
  u <- if (nu == 0) matrix(0, nrow(x), 0L) else {
    U <- matrix(0, nrow(x), length(d))
    U[, keep] <- x %*% V[, keep, drop = FALSE] %*%
      diag(1 / d[keep], sum(keep), sum(keep))
    U[, seq_len(min(nu, ncol(U))), drop = FALSE]
  }
  v <- if (nv == 0) matrix(0, ncol(x), 0L) else
    V[, seq_len(min(nv, ncol(V))), drop = FALSE]
  list(d = d, u = u, v = v)
}

# Same four errors as the original error_measure_func, with base svd.
error_measure <- function(M1, M2, m, n, r) {
  diff <- M1 - M2
  f_norm <- sqrt(sum(diff^2) / m / n)
  spectral_norm <- svd_safe(diff, nu = 0, nv = 0)$d[1] / sqrt(m)
  maximal_norm <- max(abs(diff))
  s1 <- svd_safe(M1, nu = r, nv = r)
  s2 <- svd_safe(M2, nu = r, nv = r)
  u1 <- s1$u[1:m, 1:r, drop = FALSE]
  v1 <- s1$v[1:n, 1:r, drop = FALSE]
  u2 <- s2$u[1:m, 1:r, drop = FALSE]
  v2 <- s2$v[1:n, 1:r, drop = FALSE]
  subspace_loss <-
    sqrt(sum((u1 - u1 %*% t(u1) %*% u2)^2) / r) +
    sqrt(sum((v1 - v1 %*% t(v1) %*% v2)^2) / r)
  c(f_norm, spectral_norm, maximal_norm, subspace_loss)
}

# One noise level: mean over reps of the 12 errors, plus the level itself.
sweep_cell <- function(r, multi, reps) {
  sigma <- multi * 0.5 / 100
  lamda <- sigma * lambda_plus * 0.7
  spec <- 1 + ((r - 1):0) / 100
  out <- matrix(NA_real_, reps, 12)

  set.seed(multi)
  for (i in seq_len(reps)) {
    H <- matrix(rnorm(m * n), m, n) * sqrt(0.5) +
         (matrix(rbinom(m * n, 1, 0.5), m, n) * 2 - 1) * sqrt(0.5)
    H <- H / 100
    S <- matrix(rnorm(m * n), m, n)
    sv_S <- svd_safe(S)
    u <- sv_S$u[, 1:r, drop = FALSE]
    v <- sv_S$v[, 1:r, drop = FALSE]
    M0 <- u %*% diag(lambda_plus * spec) %*% t(v)

    M <- H * (multi * 0.5) + M0
    sv_M <- svd_safe(M)

    M_fac <- sv_M$u[, 1:r, drop = FALSE] %*% diag(sv_M$d[1:r]) %*%
             t(sv_M$v[, 1:r, drop = FALSE])
    M_nuc <- sv_M$u %*% diag(pmax(sv_M$d - lamda, 0)) %*% t(sv_M$v)

    sig_hat <- local({
      R1 <- round(n / 3)
      R2 <- n - round(n / 3)
      sum(sv_M$d[R1:R2]) / sum(svd_safe(matrix(rnorm(m * n), m, n))$d[R1:R2])
    })
    upper <- sqrt(m) * sig_hat * (1 + sqrt(p))
    d_rmt <- rep(0, r)
    idx <- sv_M$d[1:r] > upper
    if (any(idx)) {
      b <- sv_M$d[1:r][idx]^2 - sig_hat^2 * (1 + p) * m
      disc <- b^2 - 4 * sig_hat^4 * p * m^2
      val <- (b + sqrt(pmax(disc, 0))) / 2
      d_rmt[idx] <- ifelse(val > 0, sqrt(val), 0)
    }
    M_rmt <- sv_M$u[, 1:r, drop = FALSE] %*% diag(d_rmt) %*%
             t(sv_M$v[, 1:r, drop = FALSE])

    out[i, 1:4] <- error_measure(M0, M_fac, m, n, r)
    out[i, 5:8] <- error_measure(M0, M_nuc, m, n, r)
    out[i, 9:12] <- error_measure(M0, M_rmt, m, n, r)
  }
  c(colMeans(out), sigma)
}

cores <- as.integer(Sys.getenv("DENOISE_CORES", "0"))
if (is.na(cores) || cores < 1L) {
  cores <- max(1L, min(8L, parallel::detectCores()))
}
outdir <- Sys.getenv("DENOISE_OUT", "output_denoise")
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)

cl <- makeCluster(cores)
registerDoParallel(cl)

write_old_format <- function(mat, path) {
  df <- as.data.frame(mat)
  colnames(df) <- c("X1", "X2", "X3", "X4")
  rownames(df) <- paste0("result.", seq_len(nrow(df)))
  write.csv(df, path)
}

r_list <- as.integer(strsplit(Sys.getenv("DENOISE_R", "5,10,20"), ",")[[1]])
for (r in r_list) {
  cat(sprintf("r = %d\n", r))
  res <- foreach(multi = 1:100, .combine = rbind,
                 .export = c("sweep_cell", "error_measure", "svd_safe",
                             "m", "n", "p", "sigma0", "lambda_plus")) %dopar% {
    sweep_cell(r, multi, 100L)
  }
  stem <- sprintf("500_250_%d_%d_", r, r)
  write_old_format(res[, 1:4],   file.path(outdir,
    paste0("denoising_loss_fac_", stem, ".csv")))
  write_old_format(res[, 5:8],   file.path(outdir,
    paste0("denoising_loss_nul_", stem, ".csv")))
  write_old_format(res[, 9:12],  file.path(outdir,
    paste0("denoising_loss_rmt_", stem, ".csv")))
  lev <- data.frame(`loss_total...13.` = res[, 13], check.names = FALSE)
  rownames(lev) <- paste0("result.", seq_len(nrow(lev)))
  write.csv(lev, file.path(outdir,
    paste0("denoising_loss_level_", stem, ".csv")))
}

stopCluster(cl)
cat(sprintf("\nResults written to %s\n", normalizePath(outdir)))
