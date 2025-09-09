# Practical Uses of Famous Algorithms — R Repo

This repo contains **pure R** implementations and runnable demos for classic algorithms:

- **graphs/**: Dijkstra, Kruskal (MST), PageRank (power iteration), Karger–Stein randomized min-cut
- **hashing/**: Consistent hashing (hash ring with virtual nodes), two-level **FKS** (static minimal perfect hashing demo)
- **online/**: Weighted Majority, Hedge (Follow-the-Expert), **FTRL-Proximal** for online logistic regression
- **strings/**: **KMP** and **Rabin–Karp** pattern matching
- **crypto/**: Commit–reveal **coin flipping** (Rabin/Blum-style using hash commitments)

## How to run

You only need base R plus **digest** and **ggplot2** for hashing and plots.

```r
install.packages(c("digest", "ggplot2"), repos="https://cloud.r-project.org")
```

Then run the master demo which executes bite-sized examples for each algorithm:

```r
source("demo.R")
```

Or run individual files, e.g.:

```r
source("graphs/dijkstra.R")
```

Each file ends with a small **example block** guarded by `if (sys.nframe() == 0)` so it runs only when you `source()` the file directly.

## Layout

```
graphs/
  dijkstra.R
  kruskal_mst.R
  pagerank.R
  karger_stein_mincut.R
hashing/
  consistent_hashing.R
  perfect_hashing_fks.R
online/
  wma_hedge_ftrl.R
strings/
  kmp.R
  rabin_karp.R
crypto/
  commit_reveal_coinflip.R
demo.R
```

## Notes

- Implementations favor clarity over micro-optimizations.
- The FKS perfect hashing demo is designed for static key sets (do **not** insert after build). For big key sets, we would wrap a C++ MPHF like BBHash.
- Karger–Stein uses random contraction; results are probabilistic—run multiple trials.
