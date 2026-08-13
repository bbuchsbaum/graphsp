# Directional SGWT smoke benchmark (small, non-CRAN)
#
# Purpose: quick sanity on runtime and output-size scaling with #directions.
# Keep sizes modest; adjust locally for larger graphs.

suppressPackageStartupMessages({
  library(graphsp)
})

bench_one <- function(nx = 24, ny = 24, D = 4, n_scales = 2,
                      n_signals = 5, K = 20,
                      wavelet = "mexican_hat", memory_saving = FALSE) {
  g <- graph_grid2d(nx, ny, normalized = FALSE)
  g <- graph_set_coords(g, kind = g$coords)
  x <- matrix(rnorm(g$n * n_signals), nrow = g$n)
  lmax <- lambda_max(g)
  scales <- lmax / (2 ^ seq.int(0, n_scales - 1L))

  run_transform <- function() {
    dsgwt_steer(
      g,
      x,
      n_directions = D,
      scales = scales,
      wavelet = wavelet,
      include_lowpass = TRUE,
      K = K,
      alpha_isotropic = 0.3,
      p = 2,
      memory_saving = memory_saving
    )
  }

  # Warm shared filter-design caches before measuring the transform itself.
  invisible(run_transform())
  result <- NULL
  t_dir <- system.time(result <- run_transform())

  data.frame(
    nodes = g$n,
    directions = D,
    bands = dim(result$coeffs)[2],
    signals = n_signals,
    K = K,
    memory_saving = memory_saving,
    elapsed_seconds = unname(t_dir["elapsed"]),
    coefficient_MiB = prod(dim(result$coeffs)) * 8 / 1024^2
  )
}

run_directional_smoke <- function() {
  rbind(
    bench_one(D = 3, memory_saving = FALSE),
    bench_one(D = 6, memory_saving = FALSE),
    bench_one(D = 6, memory_saving = TRUE)
  )
}

if (!interactive()) {
  results <- local({
    old_options <- options(graphsp.threads = 1L)
    on.exit(options(old_options), add = TRUE)
    set.seed(42)
    run_directional_smoke()
  })
  print(results, row.names = FALSE)
}
