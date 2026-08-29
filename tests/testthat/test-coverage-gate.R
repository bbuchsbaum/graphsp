# Focused coverage for the portfolio coverage-badge gate (>= 90%).
# Exercises real API branches that existing suites leave cold.

skip_if_no_ggplot2 <- function() {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    testthat::skip("ggplot2 not installed")
  }
}

test_that("plot_filter_response covers label/sum/eigenvalue branches", {
  skip_if_no_ggplot2()
  kernels <- list(a = kernel_heat(1), b = kernel_heat(3))
  eigs <- c(0, 1, 2)

  p_labels <- plot_filter_response(
    kernels, lmax = 4, labels = TRUE, show_sum = FALSE
  )
  p_sum <- plot_filter_response(
    kernels, lmax = 4, labels = FALSE, show_sum = TRUE
  )
  p_eigs <- plot_filter_response(
    kernels, lmax = 4, labels = TRUE, show_sum = TRUE, eigenvalues = eigs
  )
  expect_s3_class(p_labels, "ggplot")
  expect_s3_class(p_sum, "ggplot")
  expect_s3_class(p_eigs, "ggplot")
})

test_that("plot_wavelet_coeffs renders single- and multi-signal transforms", {
  skip_if_no_ggplot2()
  g <- graph_ring(10)
  W1 <- sgwt(g, rnorm(10), scales = c(1, 2), K = 15)
  W2 <- sgwt(g, matrix(rnorm(20), 10, 2), scales = c(1, 2), K = 15)
  expect_s3_class(plot_wavelet_coeffs(W1), "ggplot")
  expect_s3_class(plot_wavelet_coeffs(W2, signal_idx = 2), "ggplot")
})

test_that("plot_graph accepts palette/title/colorbar options", {
  skip_if_no_ggplot2()
  g <- graph_set_coords(graph_ring(12), kind = "circle")
  sig <- sin(seq(0, 2 * pi, length.out = 12))
  p <- plot_graph(
    g,
    signal = sig,
    palette = "Spectral",
    colorbar = FALSE,
    title = "ring"
  )
  expect_s3_class(p, "ggplot")
})

test_that("filter banks accept gsp_graph for lmax resolution", {
  g <- graph_path(12)
  abs_k <- abspline_filter_bank(g, Nf = 4)
  st_k <- simpletight_filter_bank(g, Nf = 4)
  it_k <- itersine_filter_bank(g, Nf = 4)
  tf_k <- tight_frame_regular(g, J = 3)
  expect_equal(length(abs_k), 4)
  expect_equal(length(st_k), 4)
  expect_equal(length(it_k), 4)
  expect_gte(length(tf_k), 1)
  lam <- seq(0, lambda_max(g), length.out = 16)
  expect_equal(length(abs_k[[1]](lam)), 16)
})

test_that("filter_signal_exact works on generic complete graphs", {
  g <- graph_complete(8)
  x <- rnorm(8)
  y <- filter_signal_exact(g, x, kernel_heat(0.5))
  expect_equal(length(y), 8)
  expect_true(all(is.finite(y)))
})

test_that("chebyshev filtering covers multi-column signals", {
  g <- graph_ring(16)
  X5 <- matrix(rnorm(16 * 5), 16, 5)
  X7 <- matrix(rnorm(16 * 7), 16, 7)
  y5 <- filter_signal(g, X5, kernel_heat(0.4), K = 20, strategy = "cheby")
  y7 <- filter_signal(g, X7, kernel_heat(0.4), K = 20, strategy = "cheby")
  expect_equal(dim(y5), dim(X5))
  expect_equal(dim(y7), dim(X7))
})

test_that("dsgwt_steer memory_saving and check_lmax paths", {
  g <- graph_grid2d(4, 4)
  X <- matrix(rnorm(g$n * 2), nrow = g$n)
  res <- dsgwt_steer(
    g, X,
    n_directions = 2, scales = c(1, 2), K = 12,
    check_lmax = TRUE, memory_saving = TRUE, wavelet = "heat"
  )
  expect_s3_class(res, "dsgwt_steer")
  expect_equal(dim(res$coeffs)[1], g$n)
  expect_equal(dim(res$coeffs)[4], 2)
})

test_that("graph_steerable_family supports 3D and fibonacci directions", {
  g <- graph_grid3d(3, 3, 3)
  fam_axes <- graph_steerable_family(g, n_directions = 2)
  fam_fib <- graph_steerable_family(g, n_directions = 4)
  expect_equal(length(fam_axes), 2)
  expect_equal(length(fam_fib), 4)
  expect_equal(ncol(fam_fib[[1]]$coords), 3)
})

test_that("multi-signal wavelet contribution and tidy summaries", {
  g <- graph_ring(10)
  X <- matrix(rnorm(10 * 3), nrow = 10)
  W_multi <- sgwt(g, X, scales = c(1, 2), include_lowpass = TRUE, K = 20)
  C <- sgwt_node_contribution(W_multi, type = "energy")
  expect_equal(dim(C), c(10, 3))

  W <- sgwt(g, rnorm(10), scales = c(1, 2), include_lowpass = FALSE, K = 20)
  df <- sgwt_coeffs_tidy(W, long = TRUE)
  be <- band_energy_df(W)
  expect_false(any(df$band == "lowpass"))
  expect_equal(nrow(be), 2)
  expect_lt(abs(sum(be$pct) - 100), 1e-6)
})

test_that("wavelet_stat_map normalizes coefficients", {
  g <- graph_ring(12)
  X <- matrix(rnorm(12 * 4), nrow = 12)
  res <- wavelet_stat_map(g, X, stat = mean, normalize = TRUE, K = 20)
  expect_equal(length(res$map), 12)
  expect_lte(max(abs(res$map)), 1 + 1e-8)
})

test_that("tree_multiresolution collapses a tiny tree", {
  g <- graph_path(2)
  res <- tree_multiresolution(g, levels = 1, root = 1, reduction_method = "sum")
  expect_equal(res$graphs[[2]]$n, 1L)
})

test_that("graph_sbm builds dense and empty block graphs", {
  P1 <- matrix(1, 2, 2)
  g1 <- graph_sbm(c(3, 3), P1, seed = 1)
  expect_equal(g1$n, 6)
  expect_gt(sum(g1$adjacency != 0), 0)

  P0 <- matrix(0, 2, 2)
  g0 <- graph_sbm(c(3, 3), P0, seed = 1)
  expect_equal(sum(g0$adjacency != 0), 0)
})

test_that("list-shaped cache invalidation and degree recompute", {
  g <- graph_ring(8)
  invisible(lambda_max(g))
  g$cache <- as.list(g$cache)
  g2 <- graph_cache_invalidate_spectra(g)
  g3 <- graph_cache_invalidate_struct(g2)
  expect_null(g3$degree)
  expect_null(g3$laplacian)

  g4 <- graph_ring(6)
  g4$degree <- NULL
  if (!is.null(g4$cache)) g4$cache$degree <- NULL
  d <- graph_degree(g4)
  expect_equal(as.numeric(d), rep(2, 6))
})

test_that("graph_sparsify_spectral tiny-n and default probe paths", {
  # n < 2 early-return (create via new_graph to avoid path ctor edge cases)
  A1 <- Matrix::sparseMatrix(i = integer(), j = integer(), x = numeric(), dims = c(1, 1))
  g1 <- new_graph(A1)
  expect_identical(graph_sparsify_spectral(g1, epsilon = 0.5), g1)

  g <- graph_sensor(80, k = 8, seed = 2)
  gs <- graph_sparsify_spectral(g, epsilon = 0.45, seed = 2)
  expect_true(!is.null(gs$sparsify$n_probes))
  expect_lte(gs$sparsify$edges_out, gs$sparsify$edges_in)
})

test_that("classification_tikhonov_simplex accepts factor labels", {
  g <- graph_ring(20)
  y <- factor(rep(c("a", "b", NA, NA), length.out = 20))
  X <- classification_tikhonov_simplex(g, y, tau = 0.2, maxit = 50, tol = 1e-4)
  expect_equal(ncol(X), 2)
  expect_equal(rowSums(X), rep(1, g$n), tolerance = 1e-5)
})

test_that("tv_denoise_fista_cpp smooths a noisy path signal", {
  g <- graph_path(20)
  L <- graph_laplacian(g)
  set.seed(1)
  truth <- sin(seq(0, 2 * pi, length.out = 20))
  y <- truth + rnorm(20, sd = 0.4)
  x <- graphsp:::tv_denoise_fista_cpp(L, y, lambda = 0.5, maxit = 100L, tol = 1e-8)
  expect_equal(length(x), 20)
  expect_lt(mean((x - truth)^2), mean((y - truth)^2))
})
