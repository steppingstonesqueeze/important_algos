# Online learning: Weighted Majority, Hedge, and FTRL-Proximal (logistic loss)
# Helpers
sigmoid <- function(x) 1 / (1 + exp(-x))

weighted_majority <- function(expert_preds, y, eta=0.5) {
  # expert_preds: matrix [T x K] of expert binary predictions in {0,1}
  # y: length-T labels in {0,1}
  T <- nrow(expert_preds); K <- ncol(expert_preds)
  w <- rep(1, K)
  preds <- numeric(T); regret <- numeric(T)
  mistakes_alg <- 0; mistakes_best <- 0
  for (t in 1:T) {
    p_hat <- as.numeric((w %*% expert_preds[t,]) / sum(w) >= 0.5)
    preds[t] <- p_hat
    mistakes_alg <- mistakes_alg + (p_hat != y[t])
    # update weights multiplicatively: penalize mistaken experts
    wrong <- expert_preds[t,] != y[t]
    w[wrong] <- w[wrong] * (1 - eta)
    # best expert hindsight
    if (t == 1) {
      best_so_far <- min(colSums(abs(expert_preds[1:t,] - y[1:t])))
    } else {
      best_so_far <- min(colSums(abs(expert_preds[1:t,] - y[1:t])))
    }
    regret[t] <- mistakes_alg - best_so_far
  }
  list(preds=preds, regret=regret)
}

hedge <- function(losses, eta=1.0) {
  # losses: matrix [T x K], lower is better; returns weights over experts each round
  T <- nrow(losses); K <- ncol(losses)
  w <- rep(1/K, K)
  W <- matrix(NA_real_, T, K)
  for (t in 1:T) {
    W[t,] <- w
    w <- w * exp(-eta * losses[t,])
    w <- w / sum(w)
  }
  W
}

ftrl_prox <- function(X, y, alpha=0.1, beta=1.0, lambda1=1e-5, lambda2=1e-5, n_passes=1) {
  # FTRL-Proximal for logistic regression (sparse-friendly formulation approximated in dense R)
  n <- nrow(X); d <- ncol(X)
  z <- rep(0, d); nacc <- rep(0, d)
  w <- rep(0, d)
  for (pass in 1:n_passes) {
    for (i in 1:n) {
      # compute w from z,nacc (lazy)
      for (j in 1:d) {
        if (abs(z[j]) <= lambda1) { w[j] <- 0 }
        else {
          signz <- ifelse(z[j] > 0, 1, -1)
          w[j] <- -(1 / ((beta + sqrt(nacc[j]))/alpha + lambda2)) * (z[j] - signz * lambda1)
        }
      }
      p <- sigmoid(sum(w * X[i,]))
      g <- (p - y[i]) * X[i,]
      sigma <- (sqrt(nacc + g*g) - sqrt(nacc)) / alpha
      z <- z + g - sigma * w
      nacc <- nacc + g*g
    }
  }
  list(w=w, predict=function(Xnew) sigmoid(as.numeric(Xnew %*% w)))
}

example_online_learning <- function() {
  set.seed(1)
  # Weighted Majority / Hedge toy
  T <- 200; K <- 3
  expert_preds <- matrix(sample(0:1, T*K, replace=TRUE), nrow=T, ncol=K)
  y <- rbinom(T, 1, 0.5)
  wma <- weighted_majority(expert_preds, y, eta=0.3)
  cat("Final WMA regret:", tail(wma$regret,1), "\n")
  # FTRL-Proximal demo
  n <- 500; d <- 5
  X <- matrix(rnorm(n*d), n, d)
  true_w <- rnorm(d)
  y <- rbinom(n, 1, sigmoid(X %*% true_w))
  model <- ftrl_prox(X, y, alpha=0.2, beta=1.0, lambda1=1e-4, lambda2=1e-4, n_passes=3)
  p <- model$predict(X)
  acc <- mean((p>0.5) == y)
  cat("FTRL-Prox training accuracy:", round(acc,3), "\n")
}

if (sys.nframe() == 0) example_online_learning()
