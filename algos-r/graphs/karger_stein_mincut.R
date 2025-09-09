# Karger–Stein randomized min-cut (simplified; runs multiple trials)
set.seed(1)

contract_once <- function(g) {
  # g: list(vertices, edges); edges is data.frame(u,v)
  e_idx <- sample.int(nrow(g$edges), 1)
  e <- g$edges[e_idx,]
  u <- e$u; v <- e$v
  # merge v into u
  # replace occurrences of v by u
  g$edges$u[g$edges$u == v] <- u
  g$edges$v[g$edges$v == v] <- u
  # remove self-loops
  g$edges <- g$edges[g$edges$u != g$edges$v, , drop=FALSE]
  # remove v from vertices
  g$vertices <- setdiff(g$vertices, v)
  g
}

random_contraction <- function(g) {
  while (length(g$vertices) > 2) {
    g <- contract_once(g)
  }
  nrow(g$edges)
}

karger_min_cut <- function(edges, trials = 100) {
  vertices <- sort(unique(c(edges$u, edges$v)))
  best <- Inf
  for (t in 1:trials) {
    g <- list(vertices=vertices, edges=edges)
    cut <- random_contraction(g)
    if (cut < best) best <- cut
  }
  best
}

example_karger <- function() {
  edges <- data.frame(u=c("A","A","B","B","C","C","D","D"),
                      v=c("B","C","C","D","D","A","A","B"))
  # multiple edges allowed; treat as multigraph
  best <- karger_min_cut(edges, trials=200)
  cat("Estimated min cut:", best, "\n")
}

# A small Karger–Stein recursive improvement (optional for clarity omitted).
example_karger <- example_karger

example_karger <- function() { # overwrite with same name for clarity
  edges <- data.frame(u=c("A","A","B","B","C","C","D","D"),
                      v=c("B","C","C","D","D","A","A","B"))
  best <- karger_min_cut(edges, trials=500)
  cat("Estimated min cut:", best, "\n")
}

if (sys.nframe() == 0) example_karger()
