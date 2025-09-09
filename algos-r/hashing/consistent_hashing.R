# Consistent Hashing (Hash Ring with virtual nodes)
# Requires: digest
if (!requireNamespace("digest", quietly = TRUE)) {
  stop("Please install.packages('digest')")
}

hash32 <- function(x) {
  # crc32 -> 32-bit unsigned hex; convert to integer
  hx <- digest::digest(x, algo="crc32", serialize=FALSE)
  as.double(strtoi(hx, base=16L))
}

build_ring <- function(nodes, vnodes_per_node = 100) {
  ring <- data.frame(hash=numeric(0), node=character(0))
  for (n in nodes) {
    for (i in seq_len(vnodes_per_node)) {
      h <- hash32(paste0(n, "#", i))
      ring <- rbind(ring, data.frame(hash=h, node=n, stringsAsFactors=FALSE))
    }
  }
  ring[order(ring$hash),]
}

ring_lookup <- function(ring, key) {
  if (nrow(ring) == 0) stop("ring empty")
  h <- hash32(key)
  idx <- findInterval(h, ring$hash) + 1
  if (idx > nrow(ring)) idx <- 1
  ring$node[idx]
}

rebalance_stats <- function(ring, keys) {
  bins <- setNames(integer(0), unique(ring$node))
  for (k in keys) {
    n <- ring_lookup(ring, k)
    bins[n] <- bins[n] + 1L
  }
  bins
}

example_consistent_hashing <- function() {
  nodes <- c("nodeA","nodeB","nodeC")
  ring <- build_ring(nodes, vnodes_per_node=50)
  keys <- paste0("key", 1:10000)
  before <- rebalance_stats(ring, keys)
  ring2 <- build_ring(c(nodes, "nodeD"), vnodes_per_node=50)
  after <- rebalance_stats(ring2, keys)
  print(before / sum(before))
  print(after / sum(after))
}

if (sys.nframe() == 0) example_consistent_hashing()
