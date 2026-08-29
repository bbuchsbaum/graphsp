# NetworkX / graph-tool I/O tests (optional; skip if Python deps missing)

test_that("graph-tool export helper is byte-compilable", {
  expect_error(compiler::cmpfun(graph_to_graphtool), NA)
})

test_that("Python graph exports validate graph inputs before backend setup", {
  not_a_graph <- Matrix::Diagonal(3)

  expect_error(graph_to_networkx(not_a_graph), "must be a gsp_graph", fixed = TRUE)
  expect_error(graph_to_graphtool(not_a_graph), "must be a gsp_graph", fixed = TRUE)
})

test_that("graph file I/O validates format and backend choices", {
  g <- graph_path(3)
  path <- tempfile()

  expect_error(graph_save(g, path, fmt = "invalid"), "should be one of")
  expect_error(
    graph_save(g, path, fmt = "graphml", backend = "invalid"),
    "should be one of"
  )
  expect_error(graph_load(path, fmt = "invalid"), "should be one of")
  expect_error(
    graph_load(path, fmt = "graphml", backend = "invalid"),
    "should be one of"
  )
})

skip_if_no_networkx <- function() {
  testthat::skip_on_cran()
  if (!requireNamespace("reticulate", quietly = TRUE)) {
    testthat::skip("reticulate not installed")
  }
  if (!reticulate::py_available(initialize = FALSE)) {
    testthat::skip("Python not available for reticulate tests")
  }
  if (!reticulate::py_module_available("networkx")) {
    testthat::skip("networkx not available")
  }
  if (!reticulate::py_module_available("scipy.sparse")) {
    testthat::skip("scipy not available")
  }
}

test_that("NetworkX round-trip preserves adjacency", {
  skip_if_no_networkx()

  g <- graph_ring(20)
  g$coords <- cbind(seq_len(g$n), rep(0, g$n))

  g_nx <- graph_to_networkx(g, include_coords = TRUE)
  g2 <- graph_from_networkx(g_nx, normalized = g$normalized, include_coords = TRUE)

  expect_s3_class(g2, "gsp_graph")
  expect_equal(Matrix::drop0(g2$adjacency), Matrix::drop0(g$adjacency))
  expect_equal(as.matrix(g2$coords), as.matrix(g$coords))
})

test_that("NetworkX graph_save/graph_load round-trips common formats", {
  skip_if_no_networkx()

  g <- graph_path(8)
  for (fmt in c("graphml", "gexf", "gml")) {
    path <- tempfile(fileext = paste0(".", fmt))
    on.exit(unlink(path), add = TRUE)
    graph_save(g, path, fmt = fmt, backend = "networkx")
    expect_true(file.exists(path))
    g2 <- graph_load(path, fmt = fmt, backend = "networkx")
    expect_s3_class(g2, "gsp_graph")
    expect_equal(g2$n, g$n)
    expect_equal(
      Matrix::nnzero(Matrix::drop0(g2$adjacency)),
      Matrix::nnzero(Matrix::drop0(g$adjacency))
    )
  }
})

test_that("NetworkX export without coords still round-trips", {
  skip_if_no_networkx()

  g <- graph_complete(6)
  g_nx <- graph_to_networkx(g, include_coords = FALSE)
  g2 <- graph_from_networkx(g_nx, include_coords = FALSE)
  expect_equal(Matrix::drop0(g2$adjacency), Matrix::drop0(g$adjacency))
})
