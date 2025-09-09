# Master demo runner for the repo

message("== Graphs: Dijkstra =="); source("graphs/dijkstra.R"); example_dijkstra()
message("== Graphs: Kruskal MST =="); source("graphs/kruskal_mst.R"); example_kruskal()
message("== Graphs: PageRank =="); source("graphs/pagerank.R"); example_pagerank()
message("== Graphs: Karger–Stein MinCut =="); source("graphs/karger_stein_mincut.R"); example_karger()

message("== Hashing: Consistent Hashing =="); source("hashing/consistent_hashing.R"); example_consistent_hashing()
message("== Hashing: FKS Perfect Hashing =="); source("hashing/perfect_hashing_fks.R"); example_fks()

message("== Online Learning: WMA/Hedge/FTRL =="); source("online/wma_hedge_ftrl.R"); example_online_learning()

message("== Strings: KMP =="); source("strings/kmp.R"); example_kmp()
message("== Strings: Rabin–Karp =="); source("strings/rabin_karp.R"); example_rk()

message("== Crypto: Commit–Reveal Coinflip =="); source("crypto/commit_reveal_coinflip.R"); example_coinflip()
