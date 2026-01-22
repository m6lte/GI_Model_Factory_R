# 2. Unit Test Suite
# Uses testthat.
# Save as test_scoring_engine.R.

library(testthat)

source("scoring_engine.R")

test_that("example dataset loads correctly", {
  nodes <- example_nodes
  expect_equal(nrow(nodes), 6)
  expect_true("node_id" %in% names(nodes))
})

test_that("graph validation finds no errors", {
  issues <- validate_graph(example_nodes, verbose = FALSE)
  expect_true(is.null(issues$missing_parents) || length(issues$missing_parents) == 0)
  expect_true(is.null(issues$cycles) || length(issues$cycles) == 0)
  expect_true(length(issues$roots) == 1)
})

test_that("topological sort works", {
  topo <- topological_sort(example_nodes)
  expect_equal(length(topo), 6)
})

test_that("model evaluates correctly", {
  result <- evaluate_model(example_nodes, example_values)
  expect_true(is.numeric(result$root_value))
  expect_false(is.na(result$root_value))
})

#############
# Run with: #
#############

# testthat::test_dir(".")
  