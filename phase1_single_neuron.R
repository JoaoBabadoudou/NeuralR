# ==============================================================================
# NeuralR - Phase 1: Single Neuron & Alternative Paradigms (From Scratch in Base R)
# ==============================================================================
# All models accept:
#   X : numeric matrix of shape (n_samples, n_features)
#   y : numeric vector of length n_samples with values in {0, 1}
# All models return a list with fitted parameters, training history, and
# a unified predict_proba() / predict_class() interface.
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. Shared Utilities
# ------------------------------------------------------------------------------

sigmoid <- function(z) {
  # Numerically stable sigmoid
  ifelse(z >= 0, 1 / (1 + exp(-z)), exp(z) / (1 + exp(z)))
}

clip_prob <- function(p, eps = 1e-15) {
  pmin(pmax(p, eps), 1 - eps)
}

binary_cross_entropy <- function(y_true, p_pred) {
  p <- clip_prob(p_pred)
  -mean(y_true * log(p) + (1 - y_true) * log(1 - p))
}

compute_accuracy <- function(y_true, y_pred) {
  mean(as.numeric(y_true) == as.numeric(y_pred))
}

standardize_fit <- function(X) {
  mu <- colMeans(X)
  sd_vec <- apply(X, 2, sd)
  sd_vec[sd_vec == 0] <- 1
  list(mu = mu, sd = sd_vec)
}

standardize_apply <- function(X, scaler) {
  sweep(sweep(X, 2, scaler$mu, "-"), 2, scaler$sd, "/")
}

# ------------------------------------------------------------------------------
# 1. Standard Single Neuron (Logistic Regression via Gradient Descent)
# ------------------------------------------------------------------------------
# Fixes from original NeuralProgramation.R:
#   - Proper weight initialization: W ~ N(0, 0.01) of shape (p, 1), scalar b = 0
#   - Numerically stable sigmoid & clipped log-loss
#   - Vectorized gradient without sleep()
# ------------------------------------------------------------------------------

train_single_neuron <- function(X, y, lr = 0.1, n_iter = 1000, seed = 42) {
  set.seed(seed)
  n <- nrow(X)
  p <- ncol(X)
  W <- matrix(rnorm(p, mean = 0, sd = 0.01), nrow = p, ncol = 1)
  b <- 0.0
  loss_history <- numeric(n_iter)

  for (i in seq_len(n_iter)) {
    Z <- as.vector(X %*% W) + b
    A <- sigmoid(Z)
    loss_history[i] <- binary_cross_entropy(y, A)

    err <- A - y
    dW <- (1 / n) * crossprod(X, err)
    db <- mean(err)

    W <- W - lr * dW
    b <- b - lr * db
  }

  list(
    model_type = "single_neuron",
    W = W,
    b = b,
    loss_history = loss_history
  )
}

predict_single_neuron <- function(model, X, type = c("class", "prob")) {
  type <- match.arg(type)
  probs <- sigmoid(as.vector(X %*% model$W) + model$b)
  if (type == "prob") return(probs)
  ifelse(probs >= 0.5, 1, 0)
}

# ------------------------------------------------------------------------------
# 2A. Linear SVM-Neuron (Primal Max-Margin: Hinge Loss + L2 Regularization)
# ------------------------------------------------------------------------------
# Replaces sigmoid + log-loss with margin maximization:
#   y_signed in {-1, +1}
#   L(W, b) = (lambda / 2) * ||W||^2 + (1 / n) * sum(max(0, 1 - y_i * (x_i^T W + b)))
# Optimized via subgradient descent with decaying step size (Pegasos-style).
# ------------------------------------------------------------------------------

train_svm_linear <- function(X, y, lambda = 0.01, lr = 0.1, n_iter = 1000, seed = 42) {
  set.seed(seed)
  n <- nrow(X)
  p <- ncol(X)
  y_signed <- ifelse(y == 1, 1, -1)

  W <- matrix(0, nrow = p, ncol = 1)
  b <- 0.0
  loss_history <- numeric(n_iter)

  for (t in seq_len(n_iter)) {
    margins <- y_signed * (as.vector(X %*% W) + b)
    hinge <- pmax(0, 1 - margins)
    loss_history[t] <- 0.5 * lambda * sum(W^2) + mean(hinge)

    active <- margins < 1
    if (any(active)) {
      dW <- lambda * W - (1 / n) * crossprod(X[active, , drop = FALSE], y_signed[active])
      db <- -(1 / n) * sum(y_signed[active])
    } else {
      dW <- lambda * W
      db <- 0.0
    }

    step <- lr / sqrt(t)
    W <- W - step * dW
    b <- b - step * db
  }

  list(
    model_type = "svm_linear",
    W = W,
    b = b,
    lambda = lambda,
    loss_history = loss_history
  )
}

predict_svm_linear <- function(model, X, type = c("class", "score", "prob")) {
  type <- match.arg(type)
  score <- as.vector(X %*% model$W) + model$b
  if (type == "score") return(score)
  if (type == "prob") return(sigmoid(score))
  ifelse(score >= 0, 1, 0)
}

# ------------------------------------------------------------------------------
# 2B. Kernel SVM-Neuron (RBF Kernel via Representer Theorem + Kernel Pegasos)
# ------------------------------------------------------------------------------
# High-dimensional adaptability without explicit feature mapping:
#   K(x_i, x_j) = exp(-gamma * ||x_i - x_j||^2)
#   f(x) = sum_i alpha_i * y_i * K(x_i, x) + b
# This is the core "SVM internal system" we will later embed into neurons.
# ------------------------------------------------------------------------------

rbf_kernel_matrix <- function(X1, X2, gamma = 1.0) {
  n1 <- nrow(X1)
  n2 <- nrow(X2)
  sq1 <- rowSums(X1^2)
  sq2 <- rowSums(X2^2)
  dist_sq <- outer(sq1, sq2, "+") - 2 * tcrossprod(X1, X2)
  dist_sq[dist_sq < 0] <- 0
  exp(-gamma * dist_sq)
}

train_svm_kernel <- function(X, y, gamma = 1.0, lambda = 0.01, n_iter = 2000, seed = 42) {
  set.seed(seed)
  n <- nrow(X)
  y_signed <- ifelse(y == 1, 1, -1)
  K <- rbf_kernel_matrix(X, X, gamma = gamma)

  alpha <- numeric(n)
  b <- 0.0
  loss_history <- numeric(n_iter)

  # Stochastic Kernel Pegasos updates (alpha_j >= 0; sign comes from y_signed[j])
  for (t in seq_len(n_iter)) {
    i <- sample.int(n, 1)
    eta <- 1 / (lambda * (t + 10))

    # Decision value for sample i: sum_j alpha_j * y_j * K_ji + b
    f_i <- sum(alpha * y_signed * K[, i]) + b
    # Shrinkage on all dual weights
    alpha <- (1 - 1 / (t + 10)) * alpha

    if (y_signed[i] * f_i < 1) {
      alpha[i] <- alpha[i] + eta
      b <- b + 0.05 * min(1, eta) * y_signed[i]
    }

    if (t %% 20 == 0 || t == 1) {
      f_all <- as.vector(K %*% (alpha * y_signed)) + b
      hinge <- pmax(0, 1 - y_signed * f_all)
      reg <- 0.5 * lambda * sum((alpha * y_signed) * as.vector(K %*% (alpha * y_signed)))
      loss_history[t] <- reg + mean(hinge)
    } else {
      loss_history[t] <- loss_history[t - 1]
    }
  }

  # Keep only non-zero support vectors
  sv_idx <- which(abs(alpha) > 1e-8)

  list(
    model_type = "svm_kernel",
    X_sv = X[sv_idx, , drop = FALSE],
    y_sv = y_signed[sv_idx],
    alpha_sv = alpha[sv_idx],
    b = b,
    gamma = gamma,
    n_sv = length(sv_idx),
    loss_history = loss_history
  )
}

predict_svm_kernel <- function(model, X, type = c("class", "score", "prob")) {
  type <- match.arg(type)
  if (model$n_sv == 0) {
    score <- rep(model$b, nrow(X))
  } else {
    K_test <- rbf_kernel_matrix(X, model$X_sv, gamma = model$gamma)
    score <- as.vector(K_test %*% (model$alpha_sv * model$y_sv)) + model$b
  }
  if (type == "score") return(score)
  if (type == "prob") return(sigmoid(score))
  ifelse(score >= 0, 1, 0)
}

# ------------------------------------------------------------------------------
# 3. Gradient Boosting Machine (From Scratch with Decision Stumps)
# ------------------------------------------------------------------------------
# Binary Log-Loss GBM:
#   F_0(x) = log(p_bar / (1 - p_bar))
#   For m = 1..M:
#     r_i = y_i - sigmoid(F_{m-1}(x_i))   (negative gradient of BCE)
#     Fit 1-split decision stump h_m(x) to residuals r_i
#     Compute optimal Newton leaf values: sum(r_i) / sum(p_i * (1 - p_i))
#     F_m(x) = F_{m-1}(x) + lr * h_m(x)
# ------------------------------------------------------------------------------

fit_decision_stump <- function(X, residuals, probs) {
  n <- nrow(X)
  p <- ncol(X)
  best_sse <- Inf
  best_feat <- 1
  best_thresh <- 0
  best_left_val <- 0
  best_right_val <- 0

  hess <- pmax(probs * (1 - probs), 1e-6)

  for (j in seq_len(p)) {
    vals <- sort(unique(X[, j]))
    if (length(vals) < 2) next
    thresholds <- (vals[-length(vals)] + vals[-1]) / 2

    for (th in thresholds) {
      left_idx <- X[, j] <= th
      right_idx <- !left_idx
      if (!any(left_idx) || !any(right_idx)) next

      # MSE split criterion on pseudo-residuals
      l_mean <- mean(residuals[left_idx])
      r_mean <- mean(residuals[right_idx])
      sse <- sum((residuals[left_idx] - l_mean)^2) + sum((residuals[right_idx] - r_mean)^2)

      if (sse < best_sse) {
        best_sse <- sse
        best_feat <- j
        best_thresh <- th
        # Newton-Raphson leaf step for log-loss
        best_left_val <- sum(residuals[left_idx]) / sum(hess[left_idx])
        best_right_val <- sum(residuals[right_idx]) / sum(hess[right_idx])
      }
    }
  }

  list(
    feature = best_feat,
    threshold = best_thresh,
    left_val = best_left_val,
    right_val = best_right_val
  )
}

predict_stump <- function(stump, X) {
  ifelse(X[, stump$feature] <= stump$threshold, stump$left_val, stump$right_val)
}

train_gbm <- function(X, y, n_trees = 100, lr = 0.1) {
  p_bar <- clip_prob(mean(y))
  F0 <- log(p_bar / (1 - p_bar))
  F_curr <- rep(F0, nrow(X))

  stumps <- vector("list", n_trees)
  loss_history <- numeric(n_trees)

  for (m in seq_len(n_trees)) {
    probs <- sigmoid(F_curr)
    residuals <- y - probs
    stump <- fit_decision_stump(X, residuals, probs)
    stumps[[m]] <- stump
    F_curr <- F_curr + lr * predict_stump(stump, X)
    loss_history[m] <- binary_cross_entropy(y, sigmoid(F_curr))
  }

  list(
    model_type = "gbm",
    F0 = F0,
    lr = lr,
    stumps = stumps,
    loss_history = loss_history
  )
}

predict_gbm <- function(model, X, type = c("class", "prob")) {
  type <- match.arg(type)
  F_val <- rep(model$F0, nrow(X))
  for (stump in model$stumps) {
    F_val <- F_val + model$lr * predict_stump(stump, X)
  }
  probs <- sigmoid(F_val)
  if (type == "prob") return(probs)
  ifelse(probs >= 0.5, 1, 0)
}

# ------------------------------------------------------------------------------
# 4. Bayesian Belief Neuron (Bayesian Logistic Regression via Laplace Approx.)
# ------------------------------------------------------------------------------
# Prior: w ~ N(0, (1 / alpha_prior) * I)  (including bias via augmented X_aug = [1, X])
# Step 1 (MAP): Find w_MAP minimizing -log p(y|X,w) + (alpha_prior/2) * ||w||^2
#               using Newton-Raphson / IRLS.
# Step 2 (Laplace): Posterior covariance Sigma = H^{-1}, where
#                   H = alpha_prior * I + X_aug^T diag(p * (1 - p)) X_aug
# Step 3 (Predictive): For new x*, mu_z = x*^T w_MAP, sigma_z^2 = x*^T Sigma x*
#                      P(y*=1|x*, D) approx sigmoid(mu_z / sqrt(1 + pi * sigma_z^2 / 8))
# This gives calibrated uncertainty: far from data, probabilities soften toward 0.5!
# ------------------------------------------------------------------------------

train_bayesian_neuron <- function(X, y, alpha_prior = 1.0, max_iter = 50, tol = 1e-6) {
  n <- nrow(X)
  X_aug <- cbind(1, X)
  d <- ncol(X_aug)

  w <- rep(0, d)
  I_d <- diag(d)
  loss_history <- numeric(max_iter)
  actual_iter <- max_iter

  for (iter in seq_len(max_iter)) {
    z <- as.vector(X_aug %*% w)
    p <- sigmoid(z)
    r <- pmax(p * (1 - p), 1e-8)

    # Negative log-posterior (proportional)
    nlp <- -sum(y * log(clip_prob(p)) + (1 - y) * log(clip_prob(1 - p))) +
      0.5 * alpha_prior * sum(w^2)
    loss_history[iter] <- nlp / n

    grad <- as.vector(crossprod(X_aug, p - y)) + alpha_prior * w
    H <- alpha_prior * I_d + crossprod(X_aug, X_aug * r)

    step <- solve(H, grad)
    w_new <- w - step

    if (sqrt(sum((w_new - w)^2)) < tol) {
      w <- w_new
      actual_iter <- iter
      break
    }
    w <- w_new
  }

  # Final Hessian & Covariance at w_MAP
  p_map <- sigmoid(as.vector(X_aug %*% w))
  r_map <- pmax(p_map * (1 - p_map), 1e-8)
  H_map <- alpha_prior * I_d + crossprod(X_aug, X_aug * r_map)
  Sigma <- solve(H_map)

  list(
    model_type = "bayesian_neuron",
    w_map = w,
    Sigma = Sigma,
    alpha_prior = alpha_prior,
    loss_history = loss_history[seq_len(actual_iter)]
  )
}

predict_bayesian_neuron <- function(model, X, type = c("class", "prob", "uncertainty")) {
  type <- match.arg(type)
  X_aug <- cbind(1, X)
  mu_z <- as.vector(X_aug %*% model$w_map)
  # Predictive variance: diag(X_aug %*% Sigma %*% t(X_aug))
  sigma2_z <- rowSums((X_aug %*% model$Sigma) * X_aug)
  kappa <- 1 / sqrt(1 + (pi / 8) * sigma2_z)
  probs <- sigmoid(kappa * mu_z)

  if (type == "prob") return(probs)
  if (type == "uncertainty") return(list(prob = probs, std_logit = sqrt(sigma2_z)))
  ifelse(probs >= 0.5, 1, 0)
}
