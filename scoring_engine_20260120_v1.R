###############################################################
# README — Scoring Engine Framework (All‑in‑One R File)
#
# This file implements a fully data‑driven scoring engine.
# The engine evaluates hierarchical scoring formulas defined
# entirely in a node table (JSON, CSV, or Excel).
#
# The system supports:
#   • Arbitrary nesting of groups and subgroups
#   • Weighted additive, multiplicative, and normalized operations
#   • Cycle detection with full cycle path reporting
#   • Validation of missing parents, orphan nodes, and multiple roots
#   • Topological sorting for deterministic evaluation order
#   • A recursive or topological evaluation engine
#
# The node table must contain:
#   node_id          — unique identifier for each node
#   parent_node_id   — parent node (NA for roots)
#   node_name        — variable name (for leaf nodes)
#   operation_type   — add, sum, multiply, product, multiply_normalized, etc.
#   weight           — numeric weight (used by some operations)
#
# Leaf nodes must have values supplied in a named list.
#
# Example:
#   values <- list(quality=0.9, speed=0.8, cost=0.7, risk_factor=1.2)
#
# The engine evaluates the graph and returns the final score.
#
###############################################################


###############################################################
# MODULE 1 — Package Imports
###############################################################

library(jsonlite)
library(readxl)
library(dplyr)
library(purrr)



###############################################################
# MODULE 2 — Load Node Table (JSON / CSV / Excel)
###############################################################

load_node_table <- function(path) {
  ext <- tools::file_ext(path)
  
  if (ext == "json") {
    data <- jsonlite::fromJSON(path)
    data <- as.data.frame(data)
  } else if (ext %in% c("csv", "txt")) {
    data <- read.csv(path, stringsAsFactors = FALSE)
  } else if (ext %in% c("xls", "xlsx")) {
    data <- readxl::read_excel(path)
  } else {
    stop("Unsupported file type: ", ext)
  }
  
  required <- c("node_id", "parent_node_id", "node_name", 
                "operation_type", "weight")
  missing <- setdiff(required, names(data))
  if (length(missing) > 0) {
    stop("Missing required columns: ", paste(missing, collapse = ", "))
  }
  
  data$node_id <- as.character(data$node_id)
  data$parent_node_id <- as.character(data$parent_node_id)
  data$parent_node_id[data$parent_node_id %in% c("NA", "")] <- NA
  
  data
}



###############################################################
# MODULE 3 — Operation Application
###############################################################

apply_operation <- function(operation, weight, values) {
  if (length(values) == 0) return(NA_real_)
  
  if (operation == "add") {
    return(sum(values * weight))
  }
  
  if (operation == "sum") {
    return(sum(values))
  }
  
  if (operation == "multiply") {
    return(prod(values * weight))
  }
  
  if (operation == "product") {
    return(prod(values))
  }
  
  if (operation == "multiply_normalized") {
    return(prod(1 + weight * (values - 1)))
  }
  
  stop("Unknown operation type: ", operation)
}



###############################################################
# MODULE 4 — Node Lookup Structure
###############################################################

build_node_lookup <- function(node_table) {
  split(node_table, node_table$node_id)
}



###############################################################
# MODULE 5 — Cycle Detection (with full cycle paths)
###############################################################

detect_cycles_with_paths <- function(node_table) {
  adjacency <- split(node_table$node_id, node_table$parent_node_id)
  adjacency[["NA"]] <- NULL
  
  visited <- character()
  stack <- character()
  cycles <- list()
  
  dfs <- function(node) {
    if (node %in% stack) {
      idx <- match(node, stack)
      cycle_path <- c(stack[idx:length(stack)], node)
      cycles[[length(cycles) + 1]] <<- cycle_path
      return()
    }
    
    if (node %in% visited) return()
    
    visited <<- union(visited, node)
    stack <<- c(stack, node)
    
    children <- adjacency[[node]]
    if (!is.null(children)) {
      for (child in children) dfs(child)
    }
    
    stack <<- stack[-length(stack)]
  }
  
  all_nodes <- unique(node_table$node_id)
  for (n in all_nodes) dfs(n)
  
  cycles
}



###############################################################
# MODULE 6 — Missing Parents, Roots, Orphans
###############################################################

validate_missing_parents <- function(node_table) {
  parents <- unique(node_table$parent_node_id)
  parents <- parents[!is.na(parents)]
  setdiff(parents, node_table$node_id)
}

find_roots <- function(node_table) {
  node_table$node_id[is.na(node_table$parent_node_id)]
}

find_orphan_nodes <- function(node_table) {
  roots <- find_roots(node_table)
  
  adjacency <- split(node_table$node_id, node_table$parent_node_id)
  adjacency[["NA"]] <- NULL
  
  reachable <- character()
  
  dfs <- function(node) {
    if (node %in% reachable) return()
    reachable <<- union(reachable, node)
    children <- adjacency[[node]]
    if (!is.null(children)) {
      for (child in children) dfs(child)
    }
  }
  
  for (r in roots) dfs(r)
  
  setdiff(node_table$node_id, reachable)
}



###############################################################
# MODULE 7 — Topological Sort (Kahn’s Algorithm)
###############################################################

topological_sort <- function(node_table) {
  nodes <- unique(node_table$node_id)
  
  adjacency <- split(node_table$node_id, node_table$parent_node_id)
  adjacency[["NA"]] <- NULL
  
  indegree <- setNames(rep(0L, length(nodes)), nodes)
  for (p in names(adjacency)) {
    for (c in adjacency[[p]]) {
      indegree[c] <- indegree[c] + 1L
    }
  }
  
  queue <- nodes[indegree == 0L]
  order <- character()
  
  while (length(queue) > 0) {
    n <- queue[1]
    queue <- queue[-1]
    order <- c(order, n)
    
    children <- adjacency[[n]]
    if (!is.null(children)) {
      for (c in children) {
        indegree[c] <- indegree[c] - 1L
        if (indegree[c] == 0L) queue <- c(queue, c)
      }
    }
  }
  
  if (length(order) != length(nodes)) {
    stop("Graph is not acyclic; topological sort failed.")
  }
  
  order
}



###############################################################
# MODULE 8 — Full Validation Pipeline
###############################################################

validate_graph <- function(node_table, verbose = TRUE) {
  issues <- list()
  
  missing_parents <- validate_missing_parents(node_table)
  if (length(missing_parents) > 0) {
    issues$missing_parents <- missing_parents
    if (verbose) message("Missing parents: ", paste(missing_parents, collapse = ", "))
  }
  
  cycles <- detect_cycles_with_paths(node_table)
  if (length(cycles) > 0) {
    issues$cycles <- cycles
    if (verbose) {
      message("Cycles detected:")
      for (i in seq_along(cycles)) {
        message("  Cycle ", i, ": ", paste(cycles[[i]], collapse = " -> "))
      }
    }
  }
  
  roots <- find_roots(node_table)
  issues$roots <- roots
  if (verbose) {
    if (length(roots) == 0) {
      message("No roots found.")
    } else if (length(roots) > 1) {
      message("Multiple roots detected: ", paste(roots, collapse = ", "))
    } else {
      message("Single root: ", roots)
    }
  }
  
  orphans <- find_orphan_nodes(node_table)
  if (length(orphans) > 0) {
    issues$orphans <- orphans
    if (verbose) message("Orphan nodes: ", paste(orphans, collapse = ", "))
  }
  
  if (length(cycles) == 0 && length(missing_parents) == 0) {
    topo <- topological_sort(node_table)
    issues$topological_order <- topo
    if (verbose) message("Topological order: ", paste(topo, collapse = " -> "))
  } else {
    if (verbose) message("Topological sort skipped due to structural issues.")
  }
  
  issues
}



###############################################################
# MODULE 9 — Evaluation Engine (Topological)
###############################################################

evaluate_model <- function(node_table, values_env, root_node_id = NULL) {
  lookup <- build_node_lookup(node_table)
  issues <- validate_graph(node_table, verbose = FALSE)
  
  if (!is.null(issues$missing_parents) && length(issues$missing_parents) > 0)
    stop("Cannot evaluate: missing parents.")
  
  if (!is.null(issues$cycles) && length(issues$cycles) > 0)
    stop("Cannot evaluate: cycles detected.")
  
  topo <- issues$topological_order
  if (is.null(topo)) topo <- topological_sort(node_table)
  
  results <- list()
  
  for (nid in topo) {
    node <- lookup[[nid]]
    children <- node_table$node_id[node_table$parent_node_id == nid]
    
    if (length(children) == 0) {
      name <- node$node_name
      if (!(name %in% names(values_env)))
        stop("Missing value for leaf variable: ", name)
      results[[nid]] <- values_env[[name]]
    } else {
      child_vals <- sapply(children, function(cid) results[[cid]])
      results[[nid]] <- apply_operation(
        operation = node$operation_type,
        weight = node$weight,
        values = child_vals
      )
    }
  }
  
  if (is.null(root_node_id)) {
    roots <- find_roots(node_table)
    if (length(roots) != 1)
      stop("Root node ambiguous; specify root_node_id.")
    root_node_id <- roots[1]
  }
  
  list(
    root_node_id = root_node_id,
    root_value = results[[root_node_id]],
    all_values = results
  )
}
