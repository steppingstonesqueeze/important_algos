# Commit–reveal coin flipping using hash commitments (Blum/Rabin-style)
# Requires: digest
if (!requireNamespace("digest", quietly = TRUE)) {
  stop("Please install.packages('digest')")
}

commit <- function(value, nonce) {
  # value: "H" or "T" (or 0/1); nonce: random string
  raw <- paste0(value, "|", nonce)
  digest::digest(raw, algo="sha256", serialize=FALSE)
}

verify <- function(commitment, value, nonce) {
  commit(value, nonce) == commitment
}

protocol_coinflip <- function(alice_choice = c("H","T"), bob_choice = c("H","T")) {
  alice_choice <- match.arg(alice_choice)
  bob_choice <- match.arg(bob_choice)
  # Alice commits
  nonce <- paste(sample(c(letters, LETTERS, 0:9), 16, replace=TRUE), collapse="")
  C <- commit(alice_choice, nonce)
  # Bob announces
  # Alice reveals
  ok <- verify(C, alice_choice, nonce)
  if (!ok) stop("Commitment verification failed")
  # Outcome: XOR-like (H=1, T=0) to ensure fairness
  a <- ifelse(alice_choice=="H",1,0); b <- ifelse(bob_choice=="H",1,0)
  out <- (a + b) %% 2
  if (out==1) "H" else "T"
}

example_coinflip <- function() {
  set.seed(42)
  res <- replicate(10, protocol_coinflip(sample(c("H","T"),1), sample(c("H","T"),1)))
  print(res)
}

if (sys.nframe() == 0) example_coinflip()
