# 4. Visual Graph Diagram Generator
# Uses DiagrammeR to draw the DAG.
# Add this to your main file


library(DiagrammeR)

plot_graph <- function(node_table) {
  edges <- node_table %>%
    filter(!is.na(parent_node_id)) %>%
    transmute(from = parent_node_id, to = node_id)
  
  nodes <- node_table %>%
    transmute(id = node_id, label = paste0(node_name, "\n(", operation_type, ")"))
  
  gr <- create_graph() %>%
    add_nodes_from_table(nodes, label_col = label) %>%
    add_edges_from_table(edges, from_col = from, to_col = to)
  
  render_graph(gr)
}

##########
# Usage: #
##########
plot_graph(example_nodes)


# This produces a clean DAG diagram showing:
# 
# final_score
# /      \
# performance_group   risk_factor
# /    |     \
# quality speed cost  
  