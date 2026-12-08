# ==============================================================================
# NeuralR - Large-Scale Benchmark: 50,000 Observations, 10 Features (Non-Linear)
# ==============================================================================
# Dataset: 50,000 rows x 10 features:
#   - x1..x4: 4D non-linear manifold combining a radial hypersphere (x1^2 + x2^2)
#             with a multiplicative XOR interaction (x3 * x4 > 0), plus 3% noise
#   - x5..x10: 6 correlated distractor / noise features
# Split: 40,000 train / 10,000 test
# ==============================================================================

source("phase2_network.R")

make_complex_50k <- function(n = 50000, p_noise = 6, flip_prob = 0.03, seed = 2026) {
  set.seed(seed)
  X_sig <- matrix(rnorm(n * 4, 0, 1), nrow = n, ncol = 4)

  r2 <- X_sig[, 1]^2 + X_sig[, 2]^2
  xor_term <- X_sig[, 3] * X_sig[, 4]
  # Non-linear boundary combining radial shell + XOR quadrant
  y <- as.numeric(xor(r2 < 1.35, xor_term > 0))

  # Add realistic label noise
  flips <- rbinom(n, 1, flip_prob) == 1
  y[flips] <- 1 - y[flips]

  # Add correlated distractor features (x5..x10)
  W_corr <- matrix(rnorm(4 * p_noise, 0, 0.3), nrow = 4, ncol = p_noise)
  X_dist <- X_sig %*% W_corr + matrix(rnorm(n * p_noise, 0, 1), nrow = n, ncol = p_noise)

  X <- cbind(X_sig, X_dist)
  list(X = X, y = y)
}

cat("Generating 50,000-observation, 10-feature non-linear dataset...\n")
dat <- make_complex_50k(n = 50000, p_noise = 6, flip_prob = 0.03, seed = 2026)

set.seed(123)
train_idx <- sample.int(nrow(dat$X), size = 40000)
scaler <- standardize_fit(dat$X[train_idx, , drop = FALSE])
X_tr <- standardize_apply(dat$X[train_idx, , drop = FALSE], scaler)
y_tr <- dat$y[train_idx]
X_te <- standardize_apply(dat$X[-train_idx, , drop = FALSE], scaler)
y_te <- dat$y[-train_idx]

cat(sprintf("Train: %d x %d | Test: %d x %d | Class balance: %.2f%% positive\n",
            nrow(X_tr), ncol(X_tr), nrow(X_te), ncol(X_te), mean(y_tr) * 100))

eval_large <- function(name, params, train_s, infer_s, y_tr, p_tr, prob_tr, y_te, p_te, prob_te) {
  data.frame(
    Model = name,
    Params = params,
    Train_Acc = round(compute_accuracy(y_tr, p_tr) * 100, 2),
    Test_Acc  = round(compute_accuracy(y_te, p_te) * 100, 2),
    Test_BCE  = round(binary_cross_entropy(y_te, prob_te), 4),
    Train_s   = round(train_s, 2),
    Infer_s   = round(infer_s, 2),
    stringsAsFactors = FALSE
  )
}

results <- list()

# 1. Single Neuron (Logistic, mini-batch via phase1 full or quick baseline)
t0 <- proc.time()[["elapsed"]]
m_s1 <- train_single_neuron(X_tr, y_tr, lr = 0.1, n_iter = 200, seed = 42)
t1 <- proc.time()[["elapsed"]]
p_tr <- predict_single_neuron(m_s1, X_tr, "class")
prob_tr <- predict_single_neuron(m_s1, X_tr, "prob")
ti0 <- proc.time()[["elapsed"]]
p_te <- predict_single_neuron(m_s1, X_te, "class")
prob_te <- predict_single_neuron(m_s1, X_te, "prob")
ti1 <- proc.time()[["elapsed"]]
results[[1]] <- eval_large("Single Neuron (Logistic)", 11, t1 - t0, ti1 - ti0, y_tr, p_tr, prob_tr, y_te, p_te, prob_te)

# 2. Budgeted Kernel SVM (RBF on 2,000-row subsample; 40k x 40k matrix = 12.8 GB!)
sub_idx <- sample.int(nrow(X_tr), 2000)
t0 <- proc.time()[["elapsed"]]
m_svm_sub <- train_svm_kernel(X_tr[sub_idx, ], y_tr[sub_idx], gamma = 0.2, lambda = 0.005, n_iter = 4000, seed = 42)
t1 <- proc.time()[["elapsed"]]
p_tr <- predict_svm_kernel(m_svm_sub, X_tr, "class")
prob_tr <- predict_svm_kernel(m_svm_sub, X_tr, "prob")
ti0 <- proc.time()[["elapsed"]]
p_te <- predict_svm_kernel(m_svm_sub, X_te, "class")
prob_te <- predict_svm_kernel(m_svm_sub, X_te, "prob")
ti1 <- proc.time()[["elapsed"]]
results[[2]] <- eval_large(
  sprintf("Kernel SVM (2k cap, %d SVs)", m_svm_sub$n_sv),
  m_svm_sub$n_sv * 10 + m_svm_sub$n_sv + 1,
  t1 - t0, ti1 - ti0, y_tr, p_tr, prob_tr, y_te, p_te, prob_te
)

# 3. Standard NN (6 neurons, mini-batch Adam)
t0 <- proc.time()[["elapsed"]]
m_nn6 <- train_nn(X_tr, y_tr, n_hidden = 6, lr = 0.03, n_iter = 2500, batch_size = 512, seed = 42)
t1 <- proc.time()[["elapsed"]]
p_tr <- predict_nn(m_nn6, X_tr, "class")
prob_tr <- predict_nn(m_nn6, X_tr, "prob")
ti0 <- proc.time()[["elapsed"]]
p_te <- predict_nn(m_nn6, X_te, "class")
prob_te <- predict_nn(m_nn6, X_te, "prob")
ti1 <- proc.time()[["elapsed"]]
results[[3]] <- eval_large("Standard NN (6 neurons)", 10 * 6 + 6 + 6 + 1, t1 - t0, ti1 - ti0, y_tr, p_tr, prob_tr, y_te, p_te, prob_te)

# 4. Standard NN (24 neurons, mini-batch Adam)
t0 <- proc.time()[["elapsed"]]
m_nn24 <- train_nn(X_tr, y_tr, n_hidden = 24, lr = 0.03, n_iter = 2500, batch_size = 512, seed = 42)
t1 <- proc.time()[["elapsed"]]
p_tr <- predict_nn(m_nn24, X_tr, "class")
prob_tr <- predict_nn(m_nn24, X_tr, "prob")
ti0 <- proc.time()[["elapsed"]]
p_te <- predict_nn(m_nn24, X_te, "class")
prob_te <- predict_nn(m_nn24, X_te, "prob")
ti1 <- proc.time()[["elapsed"]]
results[[4]] <- eval_large("Standard NN (24 neurons)", 10 * 24 + 24 + 24 + 1, t1 - t0, ti1 - ti0, y_tr, p_tr, prob_tr, y_te, p_te, prob_te)

# 5. Hybrid SVM-NN (6 neurons, mini-batch Adam)
t0 <- proc.time()[["elapsed"]]
m_h6 <- train_svm_nn(X_tr, y_tr, n_hidden = 6, lr = 0.03, n_iter = 2500,
                     lambda = 0.002, init_gamma = 0.25, batch_size = 512, seed = 42)
t1 <- proc.time()[["elapsed"]]
p_tr <- predict_svm_nn(m_h6, X_tr, "class")
prob_tr <- predict_svm_nn(m_h6, X_tr, "prob")
ti0 <- proc.time()[["elapsed"]]
p_te <- predict_svm_nn(m_h6, X_te, "class")
prob_te <- predict_svm_nn(m_h6, X_te, "prob")
ti1 <- proc.time()[["elapsed"]]
results[[5]] <- eval_large("Hybrid SVM-NN (6 neurons)", 6 * 10 + 6 + 6 + 1, t1 - t0, ti1 - ti0, y_tr, p_tr, prob_tr, y_te, p_te, prob_te)

# 6. Hybrid SVM-NN (24 neurons, ARD Kernel, optimized mini-batch Adam)
t0 <- proc.time()[["elapsed"]]
m_h24_ard <- train_svm_nn(X_tr, y_tr, n_hidden = 24, lr = 0.05, n_iter = 4000,
                          lambda = 0.001, ard = TRUE, batch_size = 512, seed = 42)
t1 <- proc.time()[["elapsed"]]
p_tr <- predict_svm_nn(m_h24_ard, X_tr, "class")
prob_tr <- predict_svm_nn(m_h24_ard, X_tr, "prob")
ti0 <- proc.time()[["elapsed"]]
p_te <- predict_svm_nn(m_h24_ard, X_te, "class")
prob_te <- predict_svm_nn(m_h24_ard, X_te, "prob")
ti1 <- proc.time()[["elapsed"]]
results[[6]] <- eval_large("Hybrid SVM-NN (24 ARD, opt)", 24 * 10 * 2 + 24 + 1, t1 - t0, ti1 - ti0, y_tr, p_tr, prob_tr, y_te, p_te, prob_te)

# 7. Hybrid SVM-NN (48 neurons, ARD Kernel, optimized mini-batch Adam)
t0 <- proc.time()[["elapsed"]]
m_h48_ard <- train_svm_nn(X_tr, y_tr, n_hidden = 48, lr = 0.05, n_iter = 4000,
                          lambda = 0.001, ard = TRUE, batch_size = 512, seed = 42)
t1 <- proc.time()[["elapsed"]]
p_tr <- predict_svm_nn(m_h48_ard, X_tr, "class")
prob_tr <- predict_svm_nn(m_h48_ard, X_tr, "prob")
ti0 <- proc.time()[["elapsed"]]
p_te <- predict_svm_nn(m_h48_ard, X_te, "class")
prob_te <- predict_svm_nn(m_h48_ard, X_te, "prob")
ti1 <- proc.time()[["elapsed"]]
results[[7]] <- eval_large("Hybrid SVM-NN (48 ARD, opt)", 48 * 10 * 2 + 48 + 1, t1 - t0, ti1 - ti0, y_tr, p_tr, prob_tr, y_te, p_te, prob_te)

df_res <- do.call(rbind, results)
cat("\n==============================================================================\n")
cat("50,000-Observation Complex 10D Benchmark (40,000 Train / 10,000 Test)\n")
cat("==============================================================================\n")
print(df_res, row.names = FALSE)
