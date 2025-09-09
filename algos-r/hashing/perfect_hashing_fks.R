# Two-level Perfect Hashing (FKS scheme) for static key sets
# This is a didactic implementation for moderate key sets.
# API:
#   ph <- fks_build(keys)
#   idx <- fks_lookup(ph, key)  # returns bucket index (unique per key) or NA

if (!requireNamespace("digest", quietly = TRUE)) {
  stop("Please install.packages('digest')")
}

u32 <- function(hx) as.double(strtoi(hx, base=16L))
h1 <- function(x, seed) u32(digest::digest(paste0(seed, ":", x), algo="crc32", serialize=FALSE))

fks_build <- function(keys) {
  keys <- unique(as.character(keys))
  n <- length(keys)
  if (n == 0) stop("no keys")
  m <- n
  buckets <- vector("list", m)
  # First level: place keys into buckets using random seed s1
  repeat {
    s1 <- sample.int(.Machine$integer.max, 1)
    b_id <- (h1(keys, s1) %% m) + 1
    buckets <- split(keys, b_id)
    # For each bucket with b keys, we will allocate b^2 slots second-level
    ok <- TRUE
    sec <- vector("list", m)
    for (i in seq_len(m)) {
      bi <- buckets[[as.character(i)]]
      if (is.null(bi)) next
      b <- length(bi)
      if (b <= 1) { 
        sec[[i]] <- list(size=1, a=0, s2=0, table=if (b==1) bi else character(1))
        next
      }
      size <- b*b
      # find a seed s2 so that bi hashes injectively into size
      found <- FALSE; tries <- 0
      while (!found && tries < 10000) {
        tries <- tries + 1
        s2 <- sample.int(.Machine$integer.max, 1)
        slots <- rep(NA_character_, size)
        coll <- FALSE
        for (k in bi) {
          pos <- (h1(k, s2) %% size) + 1
          if (!is.na(slots[pos])) { coll <- TRUE; break }
          slots[pos] <- k
        }
        if (!coll) { found <- TRUE; sec[[i]] <- list(size=size, s2=s2, table=slots) }
      }
      if (!found) { ok <- FALSE; break }
    }
    if (ok) break
  }
  list(n=m, s1=s1, secondary=sec)
}

fks_lookup <- function(ph, key) {
  b <- (h1(key, ph$s1) %% ph$n) + 1
  sb <- ph$secondary[[b]]
  if (is.null(sb)) return(NA_integer_)
  if (sb$size == 1) {
    if (identical(sb$table[[1]], key)) return(b) else return(NA_integer_)
  }
  pos <- (h1(key, sb$s2) %% sb$size) + 1
  if (!is.null(sb$table[[pos]]) && identical(sb$table[[pos]], key)) {
    # unique index can be encoded as (bucket, pos)
    return((b-1) * max(sb$size,1) + pos)
  } else {
    return(NA_integer_)
  }
}

example_fks <- function() {
  keys <- paste0("url_", sample(1:500, 100))
  ph <- fks_build(keys)
  hit <- sapply(keys[1:5], function(k) !is.na(fks_lookup(ph, k)))
  cat("Lookups ok? ", all(hit), "\n")
}

if (sys.nframe() == 0) example_fks()
