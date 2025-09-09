# Knuth–Morris–Pratt (KMP) string search
kmp_lps <- function(pat) {
  m <- nchar(pat); lps <- integer(m); len <- 0; i <- 2
  while (i <= m) {
    if (substr(pat, i, i) == substr(pat, len+1, len+1)) {
      len <- len + 1; lps[i] <- len; i <- i + 1
    } else {
      if (len != 0) len <- lps[len] else { lps[i] <- 0; i <- i + 1 }
    }
  }
  lps
}

kmp_search <- function(text, pat) {
  n <- nchar(text); m <- nchar(pat)
  if (m == 0) return(integer(0))
  lps <- kmp_lps(pat)
  res <- integer(0); i <- 1; j <- 1
  while (i <= n) {
    if (substr(text,i,i) == substr(pat,j,j)) { i <- i+1; j <- j+1 }
    if (j > m) { res <- c(res, i - m); j <- lps[m] + 1 }
    else if (i <= n && substr(text,i,i) != substr(pat,j,j)) {
      if (j != 1) j <- lps[j-1] + 1 else i <- i + 1
    }
  }
  res
}

example_kmp <- function() {
  text <- "abxabcabcaby"
  pat <- "abcaby"
  print(kmp_search(text, pat)) # should show start index 7 (1-based)
}

if (sys.nframe() == 0) example_kmp()
