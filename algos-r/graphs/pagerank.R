# PageRank via power iteration (damping factor)
pagerank <- function(adj, d=0.85, tol=1e-8, maxit=100) {
  # adj: adjacency matrix (0/1 or weights), columns are out-links (column-stochastic after normalization)
  n <- nrow(adj)
  outdeg <- colSums(adj)
  M <- adj
  for (j in seq_len(ncol(M))) {
    if (outdeg[j] == 0) M[,j] <- 1/n else M[,j] <- M[,j] / outdeg[j]
  }
  v <- rep(1/n, n)
  teleport <- rep((1-d)/n, n)
  for (it in 1:maxit) {
    v_new <- teleport + d * (M %*% v)
    if (sum(abs(v_new - v)) < tol) { v <- as.numeric(v_new); break }
    v <- as.numeric(v_new)
  }
  v / sum(v)
}

example_pagerank <- function() {
  # simple 4-node graph
  adj <- matrix(c(
    0,1,1,0,
    0,0,1,0,
    1,0,0,1,
    0,0,1,0
  ), nrow=4, byrow=TRUE)
  pr <- pagerank(t(adj)) # columns are out-links, so pass transpose
  names(pr) <- c("A","B","C","D")
  print(round(pr,4))
}

if (sys.nframe() == 0) example_pagerank()
