# ==============================================================================
# NeuralR - Phase 3: Bayesian ARD-SVM-NN
# ==============================================================================
# Combines:
#   1. ARD-RBF Kernel Neurons + L2-SVM representation learning (Phase 2)
#      phi_k(x) = exp(-sum_j gamma_{k,j} * (x_j - c_{k,j})^2)
#   2. Bayesian Belief Output Layer via Laplace Approximation (Phase 1)
#      w ~ N(0, (1 / alpha_prior) * I), posterior N(w_MAP, Sigma)
#      P(y* = 1 | x*, D) approx sigmoid(mu_z / sqrt(1 + (pi / 8) * sigma_z^2))
#
# Key property:
#   - In-distribution: sharp, well-calibrated probabilities (low BCE) + high accuracy
#   - Out-of-distribution (far from prototypes): phi_k(x*) -> 0 exponentially,
#     preventing linear overconfidence; max_sim -> 0 signals OOD!
# ==============================================================================

source("phase2_network.R")

compute_ard_phi <- function(C, gamma, X) {
  n <- nrow(X)
  c_term <- rowSums(gamma * C * C)
  d_weighted <- tcrossprod(X * X, gamma) - 2 * tcrossprod(X, gamma * C) +
    rep(c_term, each = n)
  d_weighted[d_weighted < 0] <- 0
  exp(-d_weighted)
}

train_bayesian_svm_nn <- function(X, y, n_hidden = 24, lr = 0.05, n_iter = 4000,
                                  lambda = 0.001, init_gamma = NULL, ard = TRUE,
                                  batch_size = 512, alpha_prior = 1.0,
                                  bayes_max_iter = 30, seed = 42) {
  # Step 1: Learn ARD-RBF prototypes & bandwidths with L2-SVM margin loss
  svm_nn <- train_svm_nn(
    X = X, y = y,
    n_hidden = n_hidden,
    lr = lr,
    n_iter = n_iter,
    lambda = lambda,
    init_gamma = init_gamma,
    ard = ard,
    batch_size = batch_size,
    seed = seed
  )

  # Step 2: Compute kernel feature representation Phi(X)
  Phi_train <- if (isTRUE(svm_nn$ard)) {
    compute_ard_phi(svm_nn$C, svm_nn$gamma, X)
  } else {
    x_sq <- rowSums(X * X)
    c_sq <- rowSums(svm_nn$C * svm_nn$C)
    dist2 <- outer(x_sq, c_sq, "+") - 2 * tcrossprod(X, svm_nn$C)
    dist2[dist2 < 0] <- 0
    exp(-(dist2 * rep(svm_nn$gamma, each = nrow(X))))
  }

  # Step 3: Fit Bayesian Belief Neuron (Laplace Approximation) on Phi_train
  bayes_head <- train_bayesian_neuron(
    X = Phi_train,
    y = y,
    alpha_prior = alpha_prior,
    max_iter = bayes_max_iter
  )

  list(
    model_type = "bayesian_svm_nn",
    svm_nn = svm_nn,
    bayes_head = bayes_head,
    n_hidden = n_hidden,
    ard = ard,
    loss_history = svm_nn$loss_history
  )
}

predict_bayesian_svm_nn <- function(model, X,
                                    type = c("class", "prob", "uncertainty")) {
  type <- match.arg(type)
  svm_nn <- model$svm_nn

  Phi <- if (isTRUE(svm_nn$ard)) {
    compute_ard_phi(svm_nn$C, svm_nn$gamma, X)
  } else {
    x_sq <- rowSums(X * X)
    c_sq <- rowSums(svm_nn$C * svm_nn$C)
    dist2 <- outer(x_sq, c_sq, "+") - 2 * tcrossprod(X, svm_nn$C)
    dist2[dist2 < 0] <- 0
    exp(-(dist2 * rep(svm_nn$gamma, each = nrow(X))))
  }

  res <- predict_bayesian_neuron(model$bayes_head, Phi, type = "uncertainty")
  max_sim <- apply(Phi, 1, max)
  # Combined epistemic + prototype-distance uncertainty in [0, 1]
  ood_novelty <- 1 - max_sim

  if (type == "prob") return(res$prob)
  if (type == "uncertainty") {
    return(list(
      prob = res$prob,
      std_logit = res$std_logit,
      max_sim = max_sim,
      ood_novelty = ood_novelty
    ))
  }
  ifelse(res$prob >= 0.5, 1, 0)
}
