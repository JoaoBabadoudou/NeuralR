# ==============================================================================
# NeuralR - Phase 2: Multi-Neuron Networks & Hybrid SVM-Neural Network
# ==============================================================================
# Implements from scratch in base R:
#   1. Standard Multi-Layer Neural Network (configurable n_hidden = 3, 6, ...)
#      - Fixes FirstNeuralNetwork .R (He/Xavier init, proper orientation, Adam)
#   2. Hybrid SVM-Neural Network (train_svm_nn)
#      - Each hidden neuron is an adaptive RBF Kernel unit:
#          phi_k(x) = exp(-gamma_k * ||x - c_k||^2), gamma_k = exp(eta_k)
#      - Output layer is a Max-Margin L2-SVM:
#          f(x) = sum_k v_k * phi_k(x) + b_out
#          L = (lambda/2)*||v||^2 + (1/2n)*sum(max(0, 1 - y_i * f(x_i))^2)
#      - All parameters (prototypes c_k, log-scales eta_k, v, b_out) trained
#        jointly end-to-end via Adam!
#   3. Visualization helpers (base R):
#      - plot_decision_boundary()
#      - plot_training_curves()
# ==============================================================================

source("phase1_single_neuron.R")

tanh_act <- function(z) tanh(z)
tanh_deriv <- function(a) 1 - a^2

# ------------------------------------------------------------------------------
# 1. Standard Multi-Neuron Neural Network (1 Hidden Layer, n_hidden neurons)
# ------------------------------------------------------------------------------
# X: (n, p), y: length n in {0, 1}
# Hidden layer: Z1 = X %*% W1 + b1 (tanh activation -> A1)
# Output layer: Z2 = A1 %*% W2 + b2 (sigmoid activation -> A2)
# ------------------------------------------------------------------------------

train_nn <- function(X, y, n_hidden = 3, lr = 0.05, n_iter = 2000,
                     l2 = 1e-4, batch_size = NULL, lr_min = 1e-3, seed = 42) {
  set.seed(seed)
  n <- nrow(X)
  p <- ncol(X)

  # Xavier/Glorot initialization (breaks symmetry!)
  W1 <- matrix(rnorm(p * n_hidden, 0, sqrt(1 / p)), nrow = p, ncol = n_hidden)
  b1 <- rep(0, n_hidden)
  W2 <- matrix(rnorm(n_hidden, 0, sqrt(1 / n_hidden)), nrow = n_hidden, ncol = 1)
  b2 <- 0.0

  # Adam state
  beta1 <- 0.9; beta2 <- 0.999; eps <- 1e-8
  mW1 <- W1 * 0; vW1 <- W1 * 0
  mb1 <- b1 * 0; vb1 <- b1 * 0
  mW2 <- W2 * 0; vW2 <- W2 * 0
  mb2 <- 0; vb2 <- 0

  loss_history <- numeric(n_iter)
  use_minibatch <- !is.null(batch_size) && batch_size < n
  if (use_minibatch) {
    perm <- sample.int(n)
    cursor <- 1L
  }

  for (t in seq_len(n_iter)) {
    if (use_minibatch) {
      end_idx <- cursor + batch_size - 1L
      if (end_idx > n) {
        perm <- sample.int(n)
        cursor <- 1L
        end_idx <- batch_size
      }
      idx <- perm[cursor:end_idx]
      cursor <- end_idx + 1L
      Xb <- X[idx, , drop = FALSE]
      yb <- y[idx]
      nb <- batch_size
    } else {
      Xb <- X
      yb <- y
      nb <- n
    }

    lr_t <- lr_min + 0.5 * (lr - lr_min) * (1 + cos(pi * t / n_iter))

    # Forward pass (column-major vector recycling replaces slow sweep())
    Z1 <- Xb %*% W1 + rep(b1, each = nb)
    A1 <- tanh(Z1)
    Z2 <- as.vector(A1 %*% W2) + b2
    A2 <- sigmoid(Z2)

    loss_history[t] <- binary_cross_entropy(yb, A2) +
      0.5 * l2 * (sum(W1^2) + sum(W2^2))

    # Backward pass
    dZ2 <- (A2 - yb) / nb
    dW2 <- crossprod(A1, dZ2) + l2 * W2
    db2 <- sum(dZ2)

    dA1 <- tcrossprod(dZ2, as.vector(W2))
    dZ1 <- dA1 * (1 - A1 * A1)
    dW1 <- crossprod(Xb, dZ1) + l2 * W1
    db1 <- colSums(dZ1)

    # Adam updates
    bc1 <- 1 - beta1^t; bc2 <- 1 - beta2^t

    mW1 <- beta1 * mW1 + (1 - beta1) * dW1
    vW1 <- beta2 * vW1 + (1 - beta2) * (dW1 * dW1)
    W1  <- W1 - lr_t * (mW1 / bc1) / (sqrt(vW1 / bc2) + eps)

    mb1 <- beta1 * mb1 + (1 - beta1) * db1
    vb1 <- beta2 * vb1 + (1 - beta2) * (db1 * db1)
    b1  <- b1 - lr_t * (mb1 / bc1) / (sqrt(vb1 / bc2) + eps)

    mW2 <- beta1 * mW2 + (1 - beta1) * dW2
    vW2 <- beta2 * vW2 + (1 - beta2) * (dW2 * dW2)
    W2  <- W2 - lr_t * (mW2 / bc1) / (sqrt(vW2 / bc2) + eps)

    mb2 <- beta1 * mb2 + (1 - beta1) * db2
    vb2 <- beta2 * vb2 + (1 - beta2) * (db2 * db2)
    b2  <- b2 - lr_t * (mb2 / bc1) / (sqrt(vb2 / bc2) + eps)
  }

  list(
    model_type = "standard_nn",
    n_hidden = n_hidden,
    W1 = W1, b1 = b1, W2 = W2, b2 = b2,
    loss_history = loss_history
  )
}

predict_nn <- function(model, X, type = c("class", "prob")) {
  type <- match.arg(type)
  A1 <- tanh(X %*% model$W1 + rep(model$b1, each = nrow(X)))
  probs <- sigmoid(as.vector(A1 %*% model$W2) + model$b2)
  if (type == "prob") return(probs)
  ifelse(probs >= 0.5, 1, 0)
}

# ------------------------------------------------------------------------------
# 2. Hybrid SVM-Neural Network (n_hidden Kernel-SVM Neurons + L2-SVM Output)
# ------------------------------------------------------------------------------
# Each hidden neuron k in 1..n_hidden:
#   - Has a learned support prototype c_k in R^p
#   - Has a learned bandwidth gamma_k = exp(eta_k) > 0
#   - Computes RBF kernel similarity: phi_k(x) = exp(-gamma_k * ||x - c_k||^2)
# Output layer:
#   - Linear max-margin combination: f(x) = sum_k v_k * phi_k(x) + b_out
#   - Trained with Squared Hinge Loss (L2-SVM) + L2 regularization on v
# ------------------------------------------------------------------------------

init_prototypes_stratified <- function(X, y, n_hidden, seed = 42) {
  set.seed(seed)
  idx0 <- which(y == 0)
  idx1 <- which(y == 1)
  n0 <- floor(n_hidden / 2)
  n1 <- n_hidden - n0
  s0 <- if (length(idx0) >= n0) sample(idx0, n0) else sample(idx0, n0, replace = TRUE)
  s1 <- if (length(idx1) >= n1) sample(idx1, n1) else sample(idx1, n1, replace = TRUE)
  C <- X[c(s0, s1), , drop = FALSE]
  # Small jitter to avoid exact overlap
  C + matrix(rnorm(length(C), 0, 0.05), nrow = n_hidden, ncol = ncol(X))
}

train_svm_nn <- function(X, y, n_hidden = 3, lr = 0.05, n_iter = 2000,
                         lambda = 0.005, init_gamma = NULL, ard = FALSE,
                         batch_size = NULL, lr_min = 1e-3, seed = 42) {
  set.seed(seed)
  n <- nrow(X)
  p <- ncol(X)
  if (is.null(init_gamma)) init_gamma <- 1 / p
  y_signed <- ifelse(y == 1, 1, -1)

  # Precompute X^2 once when using ARD to avoid squaring in the hot loop
  X_sq_all <- if (ard) X * X else rowSums(X * X)

  # Learnable support prototypes C: (n_hidden, p)
  C <- init_prototypes_stratified(X, y, n_hidden, seed = seed)
  # Learnable log-bandwidths eta: scalar per neuron (n_hidden,) or ARD (n_hidden, p)
  eta <- if (ard) {
    matrix(log(init_gamma), nrow = n_hidden, ncol = p)
  } else {
    rep(log(init_gamma), n_hidden)
  }
  # Output SVM weights v: (n_hidden, 1) and bias b_out
  v <- matrix(rnorm(n_hidden, 0, 0.2), nrow = n_hidden, ncol = 1)
  b_out <- 0.0

  # Adam state
  beta1 <- 0.9; beta2 <- 0.999; eps <- 1e-8
  mC <- C * 0; vC <- C * 0
  meta <- eta * 0; veta <- eta * 0
  mv <- v * 0; vv <- v * 0
  mb <- 0; vb <- 0

  loss_history <- numeric(n_iter)
  use_minibatch <- !is.null(batch_size) && batch_size < n
  if (use_minibatch) {
    perm <- sample.int(n)
    cursor <- 1L
  }

  for (t in seq_len(n_iter)) {
    if (use_minibatch) {
      end_idx <- cursor + batch_size - 1L
      if (end_idx > n) {
        perm <- sample.int(n)
        cursor <- 1L
        end_idx <- batch_size
      }
      idx <- perm[cursor:end_idx]
      cursor <- end_idx + 1L
      Xb <- X[idx, , drop = FALSE]
      yb <- y_signed[idx]
      nb <- batch_size
      if (ard) Xb2 <- X_sq_all[idx, , drop = FALSE] else x_sq <- X_sq_all[idx]
    } else {
      Xb <- X
      yb <- y_signed
      nb <- n
      if (ard) Xb2 <- X_sq_all else x_sq <- X_sq_all
    }

    lr_t <- lr_min + 0.5 * (lr - lr_min) * (1 + cos(pi * t / n_iter))
    gamma <- exp(eta)
    C2 <- C * C

    if (ard) {
      gC <- gamma * C
      c_term <- rowSums(gamma * C2)
      d_weighted <- tcrossprod(Xb2, gamma) - 2 * tcrossprod(Xb, gC) + rep(c_term, each = nb)
      d_weighted[d_weighted < 0] <- 0
      Phi <- exp(-d_weighted)
    } else {
      c_sq <- rowSums(C2)
      dist2 <- outer(x_sq, c_sq, "+") - 2 * tcrossprod(Xb, C)
      dist2[dist2 < 0] <- 0
      Phi <- exp(-(dist2 * rep(gamma, each = nb)))
    }

    # Max-margin output
    f <- as.vector(Phi %*% v) + b_out
    margins <- 1 - yb * f
    active <- margins > 0

    hinge_sq <- ifelse(active, 0.5 * margins * margins, 0)
    loss_history[t] <- mean(hinge_sq) + 0.5 * lambda * sum(v * v)

    # Backprop through L2-SVM loss
    df <- ifelse(active, -yb * margins, 0) / nb

    dv <- crossprod(Phi, df) + lambda * v
    db <- sum(df)

    # Backprop to Phi
    dPhi <- tcrossprod(df, as.vector(v))
    W_phi <- dPhi * Phi
    wx <- crossprod(W_phi, Xb)
    w_sum <- colSums(W_phi)

    if (ard) {
      dC <- 2 * gamma * (wx - C * w_sum)
      deta <- -gamma * (crossprod(W_phi, Xb2) - 2 * C * wx + C2 * w_sum)
    } else {
      deta <- -gamma * colSums(W_phi * dist2)
      dC <- 2 * gamma * (wx - C * w_sum)
    }

    # Adam updates
    bc1 <- 1 - beta1^t; bc2 <- 1 - beta2^t

    mC <- beta1 * mC + (1 - beta1) * dC
    vC <- beta2 * vC + (1 - beta2) * (dC * dC)
    C  <- C - lr_t * (mC / bc1) / (sqrt(vC / bc2) + eps)

    meta <- beta1 * meta + (1 - beta1) * deta
    veta <- beta2 * veta + (1 - beta2) * (deta * deta)
    eta  <- eta - lr_t * (meta / bc1) / (sqrt(veta / bc2) + eps)
    eta  <- pmin(pmax(eta, log(1e-4)), log(50))

    mv <- beta1 * mv + (1 - beta1) * dv
    vv <- beta2 * vv + (1 - beta2) * (dv * dv)
    v  <- v - lr_t * (mv / bc1) / (sqrt(vv / bc2) + eps)

    mb <- beta1 * mb + (1 - beta1) * db
    vb <- beta2 * vb + (1 - beta2) * (db * db)
    b_out <- b_out - lr_t * (mb / bc1) / (sqrt(vb / bc2) + eps)
  }

  list(
    model_type = "svm_nn",
    n_hidden = n_hidden,
    ard = ard,
    C = C,
    gamma = exp(eta),
    v = v,
    b_out = b_out,
    loss_history = loss_history
  )
}

predict_svm_nn <- function(model, X, type = c("class", "score", "prob")) {
  type <- match.arg(type)
  n <- nrow(X)
  if (isTRUE(model$ard)) {
    c_term <- rowSums(model$gamma * model$C * model$C)
    d_weighted <- tcrossprod(X * X, model$gamma) - 2 * tcrossprod(X, model$gamma * model$C) +
      rep(c_term, each = n)
    d_weighted[d_weighted < 0] <- 0
    Phi <- exp(-d_weighted)
  } else {
    x_sq <- rowSums(X * X)
    c_sq <- rowSums(model$C * model$C)
    dist2 <- outer(x_sq, c_sq, "+") - 2 * tcrossprod(X, model$C)
    dist2[dist2 < 0] <- 0
    Phi <- exp(-(dist2 * rep(model$gamma, each = n)))
  }
  score <- as.vector(Phi %*% model$v) + model$b_out

  if (type == "score") return(score)
  if (type == "prob") return(sigmoid(score))
  ifelse(score >= 0, 1, 0)
}

# ------------------------------------------------------------------------------
# 3. Visualization Functions (Base R)
# ------------------------------------------------------------------------------

plot_decision_boundary <- function(model, predict_fn, X, y, title = "Decision Boundary",
                                   grid_res = 120, show_prototypes = FALSE) {
  x1_range <- range(X[, 1]) + c(-0.4, 0.4)
  x2_range <- range(X[, 2]) + c(-0.4, 0.4)
  g1 <- seq(x1_range[1], x1_range[2], length.out = grid_res)
  g2 <- seq(x2_range[1], x2_range[2], length.out = grid_res)
  grid_mat <- as.matrix(expand.grid(g1, g2))

  probs <- predict_fn(model, grid_mat, type = "prob")
  z_mat <- matrix(probs, nrow = grid_res, ncol = grid_res)

  pal <- colorRampPalette(c("#D4E6F1", "#F8F9F9", "#FADBD8"))(50)
  image(g1, g2, z_mat, col = pal, zlim = c(0, 1),
        xlab = "Feature 1 (standardized)", ylab = "Feature 2 (standardized)",
        main = title)
  contour(g1, g2, z_mat, levels = 0.5, add = TRUE, lwd = 2, drawlabels = FALSE)

  pts_col <- ifelse(y == 1, "#C0392B", "#2471A3")
  points(X[, 1], X[, 2], col = pts_col, pch = 19, cex = 0.85)

  if (show_prototypes && !is.null(model$C)) {
    points(model$C[, 1], model$C[, 2], pch = 8, cex = 1.8, lwd = 2, col = "#117A65")
  }
}

plot_training_curves <- function(models_list, labels, title = "Training Loss Curves") {
  max_len <- max(vapply(models_list, function(m) length(m$loss_history), integer(1)))
  all_vals <- unlist(lapply(models_list, function(m) m$loss_history))
  y_lim <- c(0, min(max(all_vals, na.rm = TRUE), 1.5))

  cols <- c("#2471A3", "#8E44AD", "#117A65", "#D35400", "#C0392B")
  plot(seq_along(models_list[[1]]$loss_history), models_list[[1]]$loss_history,
       type = "l", col = cols[1], lwd = 2, xlim = c(1, max_len), ylim = y_lim,
       xlab = "Iteration", ylab = "Training Loss", main = title)
  if (length(models_list) > 1) {
    for (i in 2:length(models_list)) {
      lines(seq_along(models_list[[i]]$loss_history), models_list[[i]]$loss_history,
            col = cols[i], lwd = 2)
    }
  }
  legend("topright", legend = labels, col = cols[seq_along(models_list)], lwd = 2, bty = "n")
}
