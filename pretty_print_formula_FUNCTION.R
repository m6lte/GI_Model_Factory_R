# 3. Formula Pretty‑Printer
# This walks the graph and prints a symbolic formula.
# Add this to your main file:

  pretty_print_formula <- function(node_table, node_id = NULL, indent = 0) {
    if (is.null(node_id)) {
      roots <- find_roots(node_table)
      if (length(roots) != 1)
        stop("Ambiguous root; specify node_id.")
      node_id <- roots[1]
    }
    
    node <- node_table[node_table$node_id == node_id, ]
    children <- node_table$node_id[node_table$parent_node_id == node_id]
    
    pad <- paste0(rep("  ", indent), collapse = "")
    
    if (length(children) == 0) {
      cat(pad, node$node_name, "\n", sep = "")
      return()
    }
    
    cat(pad, node$node_name, " = ", node$operation_type, "(\n", sep = "")
    
    for (child in children) {
      pretty_print_formula(node_table, child, indent + 1)
    }
    
    cat(pad, ")\n")
  }


##########
# Usage: #
##########
  
  pretty_print_formula(example_nodes)
  
##########
# Output #
##########
  # 
  # final_score = multiply(
  #   performance_group = sum(
  #     quality
  #     speed
  #     cost
  #   )
  #   risk_factor
  # )
  
##################
  
  
  
