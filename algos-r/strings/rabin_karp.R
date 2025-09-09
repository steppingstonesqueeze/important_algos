# Rabin–Karp string search (rolling hash base & mod)
rk_search <- function(text, pat, base=256L, mod=1000003L) {
  n <- nchar(text); m <- nchar(pat)
  if (m==0 || m>n) return(integer(0))
  ti <- utf8ToInt(text); pi <- utf8ToInt(pat)
  h <- function(v) {
    x <- 0L
    for (ch in v) x <- (as.integer(base)*x + ch) %% mod
    x
  }
  high <- 1L
  for (i in 1:(m-1)) high <- (as.integer(base)*high) %% mod

  ph <- h(pi[1:m]); th <- h(ti[1:m])
  res <- integer(0)
  for (i in 0:(n-m)) {
    if (ph == th) {
      if (identical(intToUtf8(ti[(i+1):(i+m)]), pat)) res <- c(res, i+1)
    }
    if (i < n-m) {
      th <- (as.integer(base)*(th - (ti[i+1]*high) %% mod) + ti[i+m+1]) %% mod
      if (th < 0) th <- th + mod
    }
  }
  res
}

example_rk <- function() {
  text <- "abracadabra"
  pat <- "abra"
  print(rk_search(text, pat)) # should return 1 and 8
}

if (sys.nframe() == 0) example_rk()
