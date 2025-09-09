# Dijkstra's algorithm (adjacency list) with non-negative weights
# Returns distances and parents from a source

dijkstra <- function(graph, source) {
  # graph: named list of adjacency lists; each adjacency list is a data.frame(node, weight)
  nodes <- names(graph)
  dist <- setNames(rep(Inf, length(nodes)), nodes)
  prev <- setNames(rep(NA_character_, length(nodes)), nodes)
  visited <- setNames(rep(FALSE, length(nodes)), nodes)
  dist[source] <- 0

  while(TRUE) {
    # pick unvisited node with smallest dist
    u <- names(which.min(ifelse(visited, Inf, dist)))
    if (length(u) == 0 || is.infinite(dist[u])) break
    visited[u] <- TRUE
    # relax
    nbrs <- graph[[u]]
    if (!is.null(nbrs) && nrow(nbrs) > 0) {
      for (i in seq_len(nrow(nbrs))) {
        v <- nbrs$node[i]; w <- nbrs$weight[i]
        alt <- dist[u] + w
        if (alt < dist[v]) { dist[v] <- alt; prev[v] <- u }
      }
    }
    if (all(visited)) break
  }
  list(distance = dist, parent = prev)
}

reconstruct_path <- function(prev, target) {
  path <- character(0); u <- target
  while(!is.na(u)) { path <- c(u, path); u <- prev[[u]] }
  path
}

example_dijkstra <- function() {
  graph <- list(
    A = data.frame(node=c("B","C"), weight=c(1,4)),
    B = data.frame(node=c("C","D"), weight=c(2,6)),
    C = data.frame(node=c("D"),      weight=c(3)),
    D = data.frame(node=character(0),weight=numeric(0))
  )
  res <- dijkstra(graph, "A")
  print(res$distance)
  cat("Path A->D:", paste(reconstruct_path(res$parent, "D"), collapse=" -> "), "\n")
}

if (sys.nframe() == 0) example_dijkstra()
