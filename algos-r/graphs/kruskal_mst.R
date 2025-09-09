# Kruskal's MST with Union-Find
kruskal_mst <- function(edges, n_nodes) {
  # edges: data.frame(u, v, w) with nodes labeled 1..n or as character (we'll remap)
  # map nodes to integers if needed
  nodes <- sort(unique(c(edges$u, edges$v)))
  id_map <- setNames(seq_along(nodes), nodes)
  e <- data.frame(u=id_map[as.character(edges$u)],
                  v=id_map[as.character(edges$v)],
                  w=edges$w)
  parent <- 1:length(nodes); rank <- integer(length(nodes))
  find <- function(x) { while (x != parent[x]) x <- parent[x]; x }
  unite <- function(a,b) {
    ra <- find(a); rb <- find(b); if (ra==rb) return(FALSE)
    if (rank[ra] < rank[rb]) parent[ra] <<- rb
    else if (rank[ra] > rank[rb]) parent[rb] <<- ra
    else { parent[rb] <<- ra; rank[ra] <<- rank[ra] + 1 }
    TRUE
  }
  e <- e[order(e$w),]
  mst <- e[0,]
  total <- 0
  for (i in seq_len(nrow(e))) {
    if (unite(e$u[i], e$v[i])) { mst <- rbind(mst, e[i,]); total <- total + e$w[i] }
  }
  list(total_weight = total, edges = transform(mst, 
       u = nodes[u], v = nodes[v]))
}

example_kruskal <- function() {
  edges <- data.frame(
    u=c("A","A","B","B","C","C","D"),
    v=c("B","C","C","D","D","E","E"),
    w=c(1,4,2,6,3,5,7)
  )
  res <- kruskal_mst(edges, n_nodes=5)
  print(res$total_weight); print(res$edges)
}

if (sys.nframe() == 0) example_kruskal()
