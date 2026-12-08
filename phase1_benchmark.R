# ==============================================================================
# NeuralR - Phase 1: Benchmark Suite
# Compares:
#   1. Single Logistic Neuron (GD)
#   2. Linear SVM-Neuron (Primal Hinge + L2)
#   3. Kernel SVM-Neuron (RBF Kernel Pegasos)
#   4. Gradient Boosting Machine (Stumps)
#   5. Bayesian Belief Neuron (Laplace Approx.)
# ==============================================================================

source("phase1_single_neuron.R")

# Helper to evaluate a model
evaluate_model <- function(name, train_time, y_train, pred_train, prob_train,
                           y_test, pred_test, prob_test) {
  data.frame(
    Model = name,
    Train_Acc = round(compute_accuracy(y_train, pred_train) * 100, 2),
    Test_Acc  = round(compute_accuracy(y_test, pred_test) * 100, 2),
    Test_BCE  = round(binary_cross_entropy(y_test, prob_test), 4),
    Time_ms   = round(train_time * 1000, 2),
    stringsAsFactors = FALSE
  )
}

run_benchmark <- function(X, y, dataset_name, train_ratio = 0.8, seed = 123,
                          gamma_rbf = 0.5) {
  set.seed(seed)
  n <- nrow(X)
  idx <- sample.int(n, size = floor(train_ratio * n))

  X_train_raw <- X[idx, , drop = FALSE]
  y_train <- y[idx]
  X_test_raw  <- X[-idx, , drop = FALSE]
  y_test  <- y[-idx]

  scaler <- standardize_fit(X_train_raw)
  X_train <- standardize_apply(X_train_raw, scaler)
  X_test  <- standardize_apply(X_test_raw, scaler)

  results <- list()

  # 1. Standard Single Neuron
  t0 <- proc.time()[["elapsed"]]
  m_nn <- train_single_neuron(X_train, y_train, lr = 0.1, n_iter = 1000, seed = seed)
  t1 <- proc.time()[["elapsed"]]
  results[[1]] <- evaluate_model(
    "Single Neuron (Logistic)", t1 - t0,
    y_train, predict_single_neuron(m_nn, X_train, "class"), predict_single_neuron(m_nn, X_train, "prob"),
    y_test,  predict_single_neuron(m_nn, X_test,  "class"), predict_single_neuron(m_nn, X_test,  "prob")
  )

  # 2. Linear SVM-Neuron
  t0 <- proc.time()[["elapsed"]]
  m_svm_lin <- train_svm_linear(X_train, y_train, lambda = 0.01, lr = 0.5, n_iter = 1000, seed = seed)
  t1 <- proc.time()[["elapsed"]]
  results[[2]] <- evaluate_model(
    "Linear SVM-Neuron", t1 - t0,
    y_train, predict_svm_linear(m_svm_lin, X_train, "class"), predict_svm_linear(m_svm_lin, X_train, "prob"),
    y_test,  predict_svm_linear(m_svm_lin, X_test,  "class"), predict_svm_linear(m_svm_lin, X_test,  "prob")
  )

  # 3. Kernel SVM-Neuron (RBF)
  t0 <- proc.time()[["elapsed"]]
  m_svm_rbf <- train_svm_kernel(X_train, y_train, gamma = gamma_rbf, lambda = 0.005, n_iter = 3000, seed = seed)
  t1 <- proc.time()[["elapsed"]]
  results[[3]] <- evaluate_model(
    sprintf("Kernel SVM-Neuron (RBF, SVs=%d)", m_svm_rbf$n_sv), t1 - t0,
    y_train, predict_svm_kernel(m_svm_rbf, X_train, "class"), predict_svm_kernel(m_svm_rbf, X_train, "prob"),
    y_test,  predict_svm_kernel(m_svm_rbf, X_test,  "class"), predict_svm_kernel(m_svm_rbf, X_test,  "prob")
  )

  # 4. Gradient Boosting Machine
  t0 <- proc.time()[["elapsed"]]
  m_gbm <- train_gbm(X_train, y_train, n_trees = 100, lr = 0.1)
  t1 <- proc.time()[["elapsed"]]
  results[[4]] <- evaluate_model(
    "GBM (100 Stumps)", t1 - t0,
    y_train, predict_gbm(m_gbm, X_train, "class"), predict_gbm(m_gbm, X_train, "prob"),
    y_test,  predict_gbm(m_gbm, X_test,  "class"), predict_gbm(m_gbm, X_test,  "prob")
  )

  # 5. Bayesian Belief Neuron
  t0 <- proc.time()[["elapsed"]]
  m_bayes <- train_bayesian_neuron(X_train, y_train, alpha_prior = 1.0)
  t1 <- proc.time()[["elapsed"]]
  results[[5]] <- evaluate_model(
    "Bayesian Neuron (Laplace)", t1 - t0,
    y_train, predict_bayesian_neuron(m_bayes, X_train, "class"), predict_bayesian_neuron(m_bayes, X_train, "prob"),
    y_test,  predict_bayesian_neuron(m_bayes, X_test,  "class"), predict_bayesian_neuron(m_bayes, X_test,  "prob")
  )

  df_res <- do.call(rbind, results)
  cat("\n==============================================================================\n")
  cat(sprintf("Dataset: %s (n_train=%d, n_test=%d, features=%d)\n",
              dataset_name, nrow(X_train), nrow(X_test), ncol(X_train)))
  cat("==============================================================================\n")
  print(df_res, row.names = FALSE)
  invisible(df_res)
}

# ------------------------------------------------------------------------------
# Dataset 1: Iris (versicolor vs virginica - overlapping / nearly linear)
# ------------------------------------------------------------------------------
iris_sub <- subset(iris, Species %in% c("versicolor", "virginica"))
X_iris <- as.matrix(iris_sub[, 1:4])
y_iris <- ifelse(iris_sub$Species == "virginica", 1, 0)
res_iris <- run_benchmark(X_iris, y_iris, "Iris (Versicolor vs Virginica, 4 features)",
                          gamma_rbf = 0.25)

# ------------------------------------------------------------------------------
# Dataset 2: Concentric Circles (Non-linearly separable in 2D)
# ------------------------------------------------------------------------------
make_circles <- function(n = 300, noise = 0.12, factor = 0.45, seed = 42) {
  set.seed(seed)
  n1 <- floor(n / 2)
  n2 <- n - n1
  theta1 <- runif(n1, 0, 2 * pi)
  theta2 <- runif(n2, 0, 2 * pi)

  X1 <- cbind(cos(theta1), sin(theta1)) + matrix(rnorm(n1 * 2, 0, noise), ncol = 2)
  X2 <- factor * cbind(cos(theta2), sin(theta2)) + matrix(rnorm(n2 * 2, 0, noise), ncol = 2)

  list(
    X = rbind(X1, X2),
    y = c(rep(0, n1), rep(1, n2))
  )
}

circles <- make_circles(n = 300, noise = 0.12, factor = 0.45, seed = 42)
res_circles <- run_benchmark(circles$X, circles$y, "2D Concentric Circles (Non-Linear)",
                             gamma_rbf = 1.0)
