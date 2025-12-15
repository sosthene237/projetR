#' Plot tree with buffer placements, improved visuals
#' @param tree tree object
#' @param placements named vector node->buffer (NA for no buffer). If NULL, nodes are shown plain.
#' @param scale_node_size multiply node sizes by this factor
#' @param show_edge_labels logical - show R values on edges
#' @param file optional filename to save the plot (png/pdf). If NULL, plot to current device.
#' @export
plot_tree_optimized <- function(tree, placements = NULL, scale_node_size = 1.5, show_edge_labels = TRUE, file = NULL){
 # if(!requireNamespace(\"igraph", quietly = TRUE)){
  #  stop(\"igraph is required for plotting. install.packages('igraph')"\)
  #}
  edges <- tree$edges
  g <- igraph::graph_from_data_frame(d = edges[, c('from','to')], directed = TRUE)
  V(g)$label <- igraph::V(g)$name
  downstream <- compute_downstream_C(tree)
  dvals <- as.numeric(downstream[ V(g)$name ])
  dmin <- min(dvals); dmax <- max(dvals)
  if(dmax - dmin < 1e-12) dnorm <- rep(1, length(dvals)) else dnorm <- (dvals - dmin) / (dmax - dmin) + 0.2
  V(g)$size <- 20 * (sqrt(dnorm) * scale_node_size) + 5
  hasbuf <- FALSE
  if(!is.null(placements)){
    bufvec <- placements[ V(g)$name ]
    hasbuf <- any(!is.na(bufvec))
    V(g)$color <- ifelse(!is.na(bufvec), 'skyblue', 'white')
    V(g)$label <- paste0(V(g)$name, ifelse(!is.na(bufvec), paste0('\\n[', bufvec, ']'), ''))
  } else {
    V(g)$color <- 'white'
  }
  edge_labels <- if(show_edge_labels) round(edges$R, 3) else NA
  if(!is.null(file)){
    ext <- tools::file_ext(file)
    if(ext == 'png') png(file, width = 1200, height = 800)
    else if(ext %in% c('pdf')) pdf(file, width = 10, height = 7)
    else png(file, width = 1200, height = 800)
  }
  layout <- tryCatch({
    igraph::layout_as_tree(g, root = as.character(tree$source))
  }, error = function(e) {
    igraph::layout_with_fr(g)
  })
  plot(g, layout = layout, vertex.label = V(g)$label, vertex.color = V(g)$color, vertex.size = V(g)$size, edge.label = edge_labels, main = 'Optimized RC tree (buffers shown in brackets)')
  if(!is.null(file)) dev.off()
  invisible(TRUE)
}
