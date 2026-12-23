test_that("is_combined correctly identifies combined nodes", {
  data(klass_131_graph)
  graph <- klass_131_graph

  ## Not using `compare_node`

  # Two parent nodes: 0103 Fredrikstad and 0113 Borge

  expect_true(is_combined(
    graph = graph,
    node = klass_node(graph, "0106", "1994-01-01")
  ))

  # One parent node through two edges: 0113

  expect_false(is_combined(
    graph = graph,
    klass_node(graph, "0113", "1838-01-01")
  ))

  ## Using `compare_node`

  # 0106 Fredrikstad

  expect_true(is_combined(
    graph = graph,
    node = klass_node(graph, "0106", "1994-01-01"),
    compare_node = klass_node(graph, "0103", "1964-01-01")
  ))

  expect_false(is_combined(
    graph = graph,
    node = klass_node(graph, "3004", "2020-01-01"),
    compare_node = klass_node(graph, "0106", "1994-01-01")
  ))

  # 1036 Fjotland

  expect_true(is_combined(
    graph = graph,
    node = klass_node(graph, "4227", "2020-01-01"),
    compare_node = klass_node(graph, "1036", "1840-01-01")
  ))

  # Reversed future edges in a dated graph do not count as combinations
  data("klass_131_2020_graph")

  expect_false(is_combined(
    graph = klass_131_2020_graph,
    node = klass_node(klass_131_2020_graph, "3004", "2020-01-01"),
    compare_node = klass_node(klass_131_2020_graph, "0106", "2018-01-01")
  ))

  # Character vertex names resolve by name rather than integer coercion
  g_named <- igraph::make_graph(
    edges = c("10", "20", "30", "20"),
    directed = TRUE
  )
  igraph::V(g_named)$validFrom <- as.Date(
    c("2018-01-01", "2020-01-01", "2018-01-01")
  )
  expect_true(is_combined(g_named, node = "20", compare_node = "10"))
  expect_false(is_combined(g_named, node = "10"))
})
