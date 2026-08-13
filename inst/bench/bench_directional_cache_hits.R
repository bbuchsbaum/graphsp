# Diagnostic for directional SGWT Chebyshev cache reuse.

suppressPackageStartupMessages({
  library(graphsp)
})

cache_counts <- function() length(ls(envir = get(".cheby_cache", envir = asNamespace("graphsp"))))

run_cache_bench <- function(nx = 20, ny = 20, D1 = 3, D2 = 8, n_scales = 2) {
  g <- graph_grid2d(nx, ny, normalized = FALSE)
  g <- graph_set_coords(g, kind = g$coords)
  x <- matrix(rnorm(g$n * 3), nrow = g$n)  # 3 signals
  lmax <- lambda_max(g)
  scales <- lmax / (2 ^ seq.int(0, n_scales - 1L))

  cheby_cache_clear()
  cat("cache before:", cache_counts(), "\n")
  dsgwt_steer(g, x, n_directions = D1, scales = scales,
              wavelet = "mexican_hat", include_lowpass = TRUE, K = 12,
              alpha_isotropic = 0.2, p = 2)
  c1 <- cache_counts()
  cat("cache after D1:", c1, "\n")

  dsgwt_steer(g, x, n_directions = D2, scales = scales,
              wavelet = "mexican_hat", include_lowpass = TRUE, K = 12,
              alpha_isotropic = 0.2, p = 2)
  c2 <- cache_counts()
  cat("cache after D2:", c2, " (should match D1)\n")

  if (!identical(c2, c1)) {
    stop("direction count unexpectedly changed the Chebyshev cache size")
  }

  data.frame(
    directions_first = D1,
    directions_second = D2,
    keys_after_first = c1,
    keys_after_second = c2
  )
}

if (!interactive()) {
  result <- local({
    old_options <- options(graphsp.threads = 1L)
    on.exit(options(old_options), add = TRUE)
    set.seed(42)
    run_cache_bench()
  })
  print(result, row.names = FALSE)
}
