#' Build a simple path-shaped RC tree
#'
#' @param nodes vector of node names
#' @param R_per_edge numeric scalar or vector
#' @param node_caps capacities for nodes
#' @param source root node
#' @export
build_path_tree <- function(nodes, R_per_edge, node_caps, source = nodes[1]){
  edges <- data.frame(from = head(nodes, -1), to = tail(nodes, -1), R = R_per_edge, stringsAsFactors = FALSE)
  caps <- setNames(node_caps, nodes)
  list(nodes = nodes, edges = edges, caps = caps, source = source, sinks = tail(nodes,1))
}
