#' Compute Elmore delays to every node in the tree
#'
#' @param tree tree object: list(edges, caps, source)
#' @return named numeric vector of delays
#' @export
compute_elmore_delays <- function(tree){
  edges <- tree$edges
  downstream <- compute_downstream_C(tree)
  nodes <- unique(c(as.character(edges$from), as.character(edges$to), names(tree$caps)))
  parent <- setNames(rep(NA, length(nodes)), nodes)
  for(i in seq_len(nrow(edges))) parent[ as.character(edges$to[i]) ] <- as.character(edges$from[i])
  q <- as.character(tree$source)
  order <- character(0)
  while(length(q)>0){
    u <- q[1]; q <- q[-1]
    order <- c(order, u)
    kids <- as.character(edges$to[ edges$from == u ])
    if(length(kids)>0) q <- c(q, kids)
  }
  R_to <- setNames(rep(0, length(order)), order)
  for(i in seq_along(order)){
    u <- order[i]
    if(u == as.character(tree$source)) next
    p <- parent[[u]]
    idx <- which(as.character(edges$from)==p & as.character(edges$to)==u)
    R_to[[u]] <- R_to[[p]] + edges$R[idx]
  }
  delays <- setNames(rep(0, length(order)), order)
  delays[[as.character(tree$source)]] <- 0
  for(i in seq_along(order)){
    u <- order[i]
    if(u == as.character(tree$source)) next
    p <- parent[[u]]
    delays[[u]] <- delays[[p]] + R_to[[p]] * downstream[[u]]
  }
  delays
}
