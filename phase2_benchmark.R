# ==============================================================================
# NeuralR - Phase 2: Benchmark & Visualization
# Compares:
#   - Standard NN (3 neurons, 6 neurons)
#   - Standalone Kernel SVM (RBF Pegasos)
#   - Hybrid SVM-NN (3 neurons, 6 neurons)
# ==============================================================================

source("phase2_network.R")

make_circles <- function(n = 300, noise = 0.12, factor = 0.45, seed = 42) {
  set.seed(seed)
  n1 <- floor(n / 2); n2 <- n - n1
  t1 <- runif(n1, 0, 2 * pi); t2 <- runif(n2, 0, 2 * pi)
  X1 <- cbind(cos(t1), sin(t1)) + matrix(rnorm(n1 * 2, 0, noise), ncol = 2)
  X2 <- factor * cbind(cos(t2), sin(t2)) + matrix(rnorm(n2 * 2, 0, noise), ncol = 2)
  list(X = rbind(X1, X2), y = c(rep(0, n1), rep(1, n2)))
}

make_moons <- function(n = 300, noise = 0.14, seed = 42) {
  set.seed(seed)
  n1 <- floor(n / 2); n2 <- n - n1
  t1 <- seq(0, pi, length.out = n1)
  t2 <- seq(0, pi, length.out = n2)
  X1 <- cbind(cos(t1), sin(t1)) + matrix(rnorm(n1 * 2, 0, noise), ncol = 2)
  X2 <- cbind(1 - cos(t2), 1 - sin(t2) - 0.5) + matrix(rnorm(n2 * 2, 0, noise), ncol = 2)
  list(X = rbind(X1, X2), y = c(rep(0, n1), rep(1, n2)))
}

eval_row <- function(name, params_count, elapsed, y_tr, p_tr, prob_tr, y_te, p_te, prob_te) {
  data.frame(
    Model = name,
    Params = params_count,
    Train_Acc = round(compute_accuracy(y_tr, p_tr) * 100, 2),
    Test_Acc  = round(compute_accuracy(y_te, p_te) * 100, 2),
    Test_BCE  = round(binary_cross_entropy(y_te, prob_te), 4),
    Time_ms   = round(elapsed * 1000, 1),
    stringsAsFactors = FALSE
  )
}

run_phase2_benchmark <- function(X, y, dataset_name, train_ratio = 0.8, seed = 123,
                                 gamma_svm = 0.8) {
  set.seed(seed)
  n <- nrow(X)
  p <- ncol(X)
  idx <- sample.int(n, size = floor(train_ratio * n))

  scaler <- standardize_fit(X[idx, , drop = FALSE])
  X_tr <- standardize_apply(X[idx, , drop = FALSE], scaler)
  y_tr <- y[idx]
  X_te <- standardize_apply(X[-idx, , drop = FALSE], scaler)
  y_te <- y[-idx]

  rows <- list()

  # 1. Standard NN (3 neurons)
  t0 <- proc.time()[["elapsed"]]
  m_nn3 <- train_nn(X_tr, y_tr, n_hidden = 3, lr = 0.05, n_iter = 2000, seed = seed)
  t1 <- proc.time()[["elapsed"]]
  rows[[1]] <- eval_row(
    "Standard NN (3 neurons)", p * 3 + 3 + 3 + 1, t1 - t0,
    y_tr, predict_nn(m_nn3, X_tr, "class"), predict_nn(m_nn3, X_tr, "prob"),
    y_te, predict_nn(m_nn3, X_te, "class"), predict_nn(m_nn3, X_te, "prob")
  )

  # 2. Standard NN (6 neurons)
  t0 <- proc.time()[["elapsed"]]
  m_nn6 <- train_nn(X_tr, y_tr, n_hidden = 6, lr = 0.05, n_iter = 2000, seed = seed)
  t1 <- proc.time()[["elapsed"]]
  rows[[2]] <- eval_row(
    "Standard NN (6 neurons)", p * 6 + 6 + 6 + 1, t1 - t0,
    y_tr, predict_nn(m_nn6, X_tr, "class"), predict_nn(m_nn6, X_tr, "prob"),
    y_te, predict_nn(m_nn6, X_te, "class"), predict_nn(m_nn6, X_te, "prob")
  )

  # 3. Standalone Kernel SVM (RBF)
  t0 <- proc.time()[["elapsed"]]
  m_svm <- train_svm_kernel(X_tr, y_tr, gamma = gamma_svm, lambda = 0.005, n_iter = 3000, seed = seed)
  t1 <- proc.time()[["elapsed"]]
  rows[[3]] <- eval_row(
    sprintf("Kernel SVM (RBF, %d SVs)", m_svm$n_sv), m_svm$n_sv * p + m_svm$n_sv + 1, t1 - t0,
    y_tr, predict_svm_kernel(m_svm, X_tr, "class"), predict_svm_kernel(m_svm, X_tr, "prob"),
    y_te, predict_svm_kernel(m_svm, X_te, "class"), predict_svm_kernel(m_svm, X_te, "prob")
  )

  # 4. Hybrid SVM-NN (3 neurons)
  t0 <- proc.time()[["elapsed"]]
  m_h3 <- train_svm_nn(X_tr, y_tr, n_hidden = 3, lr = 0.05, n_iter = 2000,
                       lambda = 0.005, init_gamma = gamma_svm, seed = seed)
  t1 <- proc.time()[["elapsed"]]
  rows[[4]] <- eval_row(
    "Hybrid SVM-NN (3 neurons)", 3 * p + 3 + 3 + 1, t1 - t0,
    y_tr, predict_svm_nn(m_h3, X_tr, "class"), predict_svm_nn(m_h3, X_tr, "prob"),
    y_te, predict_svm_nn(m_h3, X_te, "class"), predict_svm_nn(m_h3, X_te, "prob")
  )

  # 5. Hybrid SVM-NN (6 neurons)
  t0 <- proc.time()[["elapsed"]]
  m_h6 <- train_svm_nn(X_tr, y_tr, n_hidden = 6, lr = 0.05, n_iter = 2000,
                       lambda = 0.005, init_gamma = gamma_svm, seed = seed)
  t1 <- proc.time()[["elapsed"]]
  rows[[5]] <- eval_row(
    "Hybrid SVM-NN (6 neurons)", 6 * p + 6 + 6 + 1, t1 - t0,
    y_tr, predict_svm_nn(m_h6, X_tr, "class"), predict_svm_nn(m_h6, X_tr, "prob"),
    y_te, predict_svm_nn(m_h6, X_te, "class"), predict_svm_nn(m_h6, X_te, "prob")
  )

  df <- do.call(rbind, rows)
  cat("\n==============================================================================\n")
  cat(sprintf("Dataset: %s (n_train=%d, n_test=%d, features=%d)\n",
              dataset_name, nrow(X_tr), nrow(X_te), p))
  cat("==============================================================================\n")
  print(df, row.names = FALSE)

  invisible(list(
    table = df,
    X_tr = X_tr, y_tr = y_tr, X_te = X_te, y_te = y_te,
    models = list(nn3 = m_nn3, nn6 = m_nn6, svm = m_svm, h3 = m_h3, h6 = m_h6)
  ))
}

# 1. Iris (Versicolor vs Virginica)
iris_sub <- subset(iris, Species %in% c("versicolor", "virginica"))
res_iris <- run_phase2_benchmark(
  as.matrix(iris_sub[, 1:4]),
  ifelse(iris_sub$Species == "virginica", 1, 0),
  "Iris (Versicolor vs Virginica, 4 features)",
  gamma_svm = 0.25
)

# 2. Concentric Circles
circles <- make_circles(n = 300, noise = 0.12, factor = 0.45, seed = 42)
res_circles <- run_phase2_benchmark(
  circles$X, circles$y,
  "2D Concentric Circles",
  gamma_svm = 1.0
)

# 3. Two Moons
moons <- make_moons(n = 300, noise = 0.14, seed = 42)
res_moons <- run_phase2_benchmark(
  moons$X, moons$y,
  "2D Two Moons",
  gamma_svm = 1.0
)

# Generate 2x2 decision boundary plot on Two Moons
png("phase2_two_moons_boundaries.png", width = 1000, height = 900, res = 120)
par(mfrow = c(2, 2), mar = c(4, 4, 3, 1))
plot_decision_boundary(res_moons$models$nn3, predict_nn,
                       res_moons$X_te, res_moons$y_te,
                       title = sprintf("Standard NN (3 neurons) | Acc: %.1f%%",
                                       res_moons$table$Test_Acc[1]))
plot_decision_boundary(res_moons$models$nn6, predict_nn,
                       res_moons$X_te, res_moons$y_te,
                       title = sprintf("Standard NN (6 neurons) | Acc: %.1f%%",
                                       res_moons$table$Test_Acc[2]))
plot_decision_boundary(res_moons$models$svm, predict_svm_kernel,
                       res_moons$X_te, res_moons$y_te,
                       title = sprintf("Kernel SVM (%d SVs) | Acc: %.1f%%",
                                       res_moons$models$svm$n_sv, res_moons$table$Test_Acc[3]))
plot_decision_boundary(res_moons$models$h6, predict_svm_nn,
                       res_moons$X_te, res_moons$y_te,
                       title = sprintf("Hybrid SVM-NN (6 neurons) | Acc: %.1f%%",
                                       res_moons$table$Test_Acc[5]),
                       show_prototypes = TRUE)
dev.off()
cat("\nSaved visualization: phase2_two_moons_boundaries.png\n")
