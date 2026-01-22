# 1. Minimal Example Dataset
# This is a tiny, realistic dataset that includes:
#   - A subgroup (performance_group)
# - A multiplicative correction factor (risk_factor)
# - A final score node (final_score)
# Save as example_nodes.csv or embed directly in R.


example_nodes <- data.frame(
  node_id = c("1","2","3","4","5","6"),
  parent_node_id = c("4","4","4","6","6", NA),
  node_name = c("quality","speed","cost","performance_group","risk_factor","final_score"),
  operation_type = c("add","add","add","sum","multiply_normalized","multiply"),
  weight = c(0.4,0.3,0.3,1.0,0.25,1.0),
  stringsAsFactors = FALSE
)

write.csv(example_nodes, "example_nodes.csv", row.names = FALSE)

#######################
# Example leaf values #
#######################

example_values <- list(
  quality = 0.9,
  speed = 0.8,
  cost = 0.7,
  risk_factor = 1.2
)

#

