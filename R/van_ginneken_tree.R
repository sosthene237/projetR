
#' Van Ginneken DP with reconstruction of placements for trees
#'
#' Returns best delay at source and a placement map node->buffer (NA if no buffer)
#' @param tree tree list with edges (from,to,R), caps (named numeric), source (id)
#' @param buf_lib data.frame with columns name, R_out, C_in
#' @param max_frontier maximum frontier size (pruning)
#' @return list(best_delay, best_C, placements (named vector))
#' @export
van_ginneken_tree <- function(tree, buf_lib, max_frontier = 200){
  edges <- tree$edges
  nodes <- unique(c(as.character(edges$from), as.character(edges$to), names(tree$caps)))
  children <- setNames(lapply(nodes, function(x) character(0)), nodes)
  parent <- setNames(rep(NA, length(nodes)), nodes)
  for(i in seq_len(nrow(edges))){
    f <- as.character(edges$from[i]); t <- as.character(edges$to[i])
    children[[f]] <- c(children[[f]], t)
    parent[[t]] <- f
  }
  downstream <- compute_downstream_C(tree)
  # Each frontier entry: list(C=..., delay=..., trace=list(buf=..., child_choices=list(...)))
  make_leaf_frontier <- function(node){
    opts <- list()
    # no buffer: capacitance seen = downstream[node], no added delay internal to leaf
    opts[[1]] <- list(C = downstream[[node]], delay = 0, trace = list(buf = NA, child_choices = list()))
    # buffer options: buffer placed at this node; when buffer placed, the driving capacitance is C_in and delay includes R_out * downstream(node)
    if(!is.null(buf_lib) && nrow(buf_lib)>0){
      for(i in seq_len(nrow(buf_lib))){
        opts[[ length(opts)+1 ]] <- list(C = buf_lib$C_in[i], delay = buf_lib$R_out[i] * downstream[[node]], trace = list(buf = as.character(buf_lib$name[i]), child_choices = list()))
      }
    }
    opts
  }
  prune_frontier <- function(combos, max_size){
    df <- data.frame(C = sapply(combos, function(x) x$C),
                     delay = sapply(combos, function(x) x$delay),
                     idx = seq_along(combos))
    df <- df[order(df$C, df$delay), , drop = FALSE]
    keep <- logical(nrow(df))
    best_delay <- Inf
    for(i in seq_len(nrow(df))){
      if(df$delay[i] < best_delay - 1e-15){ # numerical tolerance
        keep[i] <- TRUE
        best_delay <- df$delay[i]
      }
    }
    kept_idx <- df$idx[keep]
    kept_idx <- head(kept_idx, max_size)
    combos[kept_idx]
  }
  # Post-order traversal of nodes (children before parent)
  postorder <- function(root){
    out <- character(0)
    stack <- list(root)
    visited <- setNames(rep(FALSE, length(nodes)), nodes)
    while(length(stack)>0){
      v <- stack[[length(stack)]]; stack <- stack[-length(stack)]
      if(visited[[v]]) next
      visited[[v]] <- TRUE
      kids <- children[[v]]
      if(length(kids)>0){
        for(k in kids) stack <- c(stack, k)
      }
      out <- c(out, v)
    }
    rev(out)
  }
  order <- postorder(as.character(tree$source))
  frontiers <- list()
  # compute frontier bottom-up
  for(u in order){
    kids <- children[[u]]
    if(length(kids)==0){
      frontiers[[u]] <- make_leaf_frontier(u)
      next
    }
    # collect children frontiers and edge resistances
    child_fronts <- list()
    R_edges <- numeric(length(kids))
    for(i in seq_along(kids)){
      child_fronts[[i]] <- frontiers[[ kids[i] ]]
      R_edges[i] <- edges$R[ which(as.character(edges$from)==u & as.character(edges$to)==kids[i]) ]
    }
    # start with single empty combo
    combos <- list(list(C = 0, delay = 0, child_choices = vector("list", length(kids))))
    for(ci in seq_along(child_fronts)){
      new_combos <- list()
      for(existing in combos){
        for(opt in child_fronts[[ci]]){
          C_new <- existing$C + opt$C
          delay_new <- existing$delay + opt$delay + R_edges[ci] * opt$C
          child_choices_new <- existing$child_choices
          child_choices_new[[ci]] <- opt$trace # store the child's trace entry to reconstruct later
          new_combos[[ length(new_combos)+1 ]] <- list(C = C_new, delay = delay_new, child_choices = child_choices_new)
        }
      }
      combos <- prune_frontier(new_combos, max_frontier)
    }
    # now consider placing buffer at u or not, and build node frontier entries with trace information
    node_opts <- list()
    for(cand in combos){
      # no buffer at u: parent sees cand$C + local cap(u)
      node_opts[[ length(node_opts)+1 ]] <- list(C = cand$C + tree$caps[[u]], delay = cand$delay, trace = list(buf = NA, child_choices = cand$child_choices))
      # buffers at u
      if(!is.null(buf_lib) && nrow(buf_lib)>0){
        for(i in seq_len(nrow(buf_lib))){
          R_out <- buf_lib$R_out[i]; C_in <- buf_lib$C_in[i]
          delay_buf <- cand$delay + R_out * (cand$C + tree$caps[[u]])
          node_opts[[ length(node_opts)+1 ]] <- list(C = C_in, delay = delay_buf, trace = list(buf = as.character(buf_lib$name[i]), child_choices = cand$child_choices))
        }
      }
    }
    frontiers[[u]] <- prune_frontier(node_opts, max_frontier)
  }
  # choose best at source (min delay)
  source_front <- frontiers[[ as.character(tree$source) ]]
  delays <- sapply(source_front, function(x) x$delay)
  best_idx <- which.min(delays)
  best_entry <- source_front[[best_idx]]
  # reconstruct placements by traversing traces top-down
  placements <- setNames(rep(NA, length(nodes)), nodes)
  reconstruct <- function(node, trace_entry){
    placements[[node]] <<- trace_entry$buf
    kids <- children[[node]]
    if(length(kids)==0) return()
    for(i in seq_along(kids)){
      child_trace <- trace_entry$child_choices[[i]]
      if(is.null(child_trace)) next
      reconstruct(kids[[i]], child_trace)
    }
  }
  reconstruct(as.character(tree$source), best_entry$trace)
  list(best_delay = best_entry$delay, best_C = best_entry$C, placements = placements)
}
