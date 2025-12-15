#' Compute downstream capacitances for every node in a rooted tree
#'
#' @param tree list with fields: edges (data.frame from,to,R),
#'   caps (named numeric), source (node id)
#' @return named numeric vector of downstream capacitances
#' @export
compute_downstream_C <- function(tree){
  edges <- tree$edges
  caps <- tree$caps
  nodes <- unique(c(as.character(edges$from), as.character(edges$to), names(caps)))
  children <- setNames(lapply(nodes, function(x) character(0)), nodes)
  for(i in seq_len(nrow(edges))){
    f <- as.character(edges$from[i]); t <- as.character(edges$to[i])
    children[[f]] <- c(children[[f]], t)
  }
  downstream <- setNames(rep(0, length(nodes)), nodes)
  visited <- setNames(rep(FALSE, length(nodes)), nodes)
  rec <- function(u){
    if(visited[[u]]) return(downstream[[u]])
    s <- if(!is.null(caps[[u]])) caps[[u]] else 0
    for(v in children[[u]]) s <- s + rec(v)
    downstream[[u]] <<- s
    visited[[u]] <<- TRUE
    s
  }
  rec(as.character(tree$source))
  downstream
}
