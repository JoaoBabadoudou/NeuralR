# ==============================================================================
# NeuralR - Phase 3: Bayesian ARD-SVM-NN Benchmark & OOD Uncertainty Test
# ==============================================================================

source("phase3_bayesian_svm_nn.R")

# ------------------------------------------------------------------------------
# 1. 50,000-Observation 10D Benchmark + OOD Calibration Test
# ------------------------------------------------------------------------------
set.seed(2026)
n <- 50000; p_noise <- 6; flip_prob <- 0.03
X_sig <- matrix(rnorm(n * 4, 0, 1), nrow = n, ncol = 4)
y <- as.numeric(xor(X_sig[, 1]^2 + X_sig[, 2]^2 < 1.35, (X_sig[, 3] * X_sig[, 4]) > 0))
flips <- rbinom(n, 1, flip_prob) == 1
y[flips] <- 1 - y[flips]
W_corr <- matrix(rnorm(4 * p_noise, 0, 0.3), nrow = 4, ncol = p_noise)
X_dist <- X_sig %*% W_corr + matrix(rnorm(n * p_noise, 0, 1), nrow = n, ncol = p_noise)
X_all <- cbind(X_sig, X_dist)

set.seed(123)
train_idx <- sample.int(n, 40000)
scaler <- standardize_fit(X_all[train_idx, , drop = FALSE])
X_tr <- standardize_apply(X_all[train_idx, , drop = FALSE], scaler)
y_tr <- y[train_idx]
X_te <- standardize_apply(X_all[-train_idx, , drop = FALSE], scaler)
y_te <- y[-train_idx]

# Out-of-distribution points (far from training manifold)
set.seed(999)
X_ood <- matrix(rnorm(1000 * 10, mean = 4.0, sd = 1.0), nrow = 1000, ncol = 10)

# Train Standard NN (24)
t0 <- proc.time()[["elapsed"]]
m_nn <- train_nn(X_tr, y_tr, n_hidden = 24, lr = 0.03, n_iter = 2500, batch_size = 512, seed = 42)
t_nn <- proc.time()[["elapsed"]] - t0

# Train Hybrid SVM-NN (48 ARD)
t0 <- proc.time()[["elapsed"]]
m_svm_nn <- train_svm_nn(X_tr, y_tr, n_hidden = 48, lr = 0.05, n_iter = 4000,
                         lambda = 0.001, ard = TRUE, batch_size = 512, seed = 42)
t_svm_nn <- proc.time()[["elapsed"]] - t0

# Train Bayesian ARD-SVM-NN (48 ARD)
t0 <- proc.time()[["elapsed"]]
m_bayes <- train_bayesian_svm_nn(X_tr, y_tr, n_hidden = 48, lr = 0.05, n_iter = 4000,
                                 lambda = 0.001, ard = TRUE, batch_size = 512,
                                 alpha_prior = 1.0, seed = 42)
t_bayes <- proc.time()[["elapsed"]] - t0

# Evaluate In-Distribution
p_nn    <- predict_nn(m_nn, X_te, "prob")
p_svmnn <- predict_svm_nn(m_svm_nn, X_te, "prob")
u_in    <- predict_bayesian_svm_nn(m_bayes, X_te, "uncertainty")

# Evaluate Out-Of-Distribution
p_nn_ood    <- predict_nn(m_nn, X_ood, "prob")
p_svmnn_ood <- predict_svm_nn(m_svm_nn, X_ood, "prob")
u_ood       <- predict_bayesian_svm_nn(m_bayes, X_ood, "uncertainty")

df_50k <- data.frame(
  Model = c("Standard NN (24)", "Hybrid SVM-NN (48 ARD)", "Bayesian ARD-SVM-NN (48)"),
  Test_Acc = c(
    round(compute_accuracy(y_te, ifelse(p_nn >= 0.5, 1, 0)) * 100, 2),
    round(compute_accuracy(y_te, ifelse(p_svmnn >= 0.5, 1, 0)) * 100, 2),
    round(compute_accuracy(y_te, ifelse(u_in$prob >= 0.5, 1, 0)) * 100, 2)
  ),
  Test_BCE = c(
    round(binary_cross_entropy(y_te, p_nn), 4),
    round(binary_cross_entropy(y_te, p_svmnn), 4),
    round(binary_cross_entropy(y_te, u_in$prob), 4)
  ),
  InDist_Conf = c(
    round(mean(abs(p_nn - 0.5)) * 2, 3),
    round(mean(abs(p_svmnn - 0.5)) * 2, 3),
    round(mean(abs(u_in$prob - 0.5)) * 2, 3)
  ),
  OOD_Conf = c(
    round(mean(abs(p_nn_ood - 0.5)) * 2, 3),
    round(mean(abs(p_svmnn_ood - 0.5)) * 2, 3),
    round(mean(abs(u_ood$prob - 0.5)) * 2, 3)
  ),
  Train_s = round(c(t_nn, t_svm_nn, t_bayes), 2)
)

cat("\n==============================================================================\n")
cat("Phase 3: 50,000-Row Calibration & Out-of-Distribution (OOD) Confidence\n")
cat("==============================================================================\n")
print(df_50k, row.names = FALSE)
cat(sprintf("\nBayesian ARD-SVM-NN Prototype Novelty (1 - max_sim): In-Dist = %.3f | OOD = %.3f\n",
            mean(u_in$ood_novelty), mean(u_ood$ood_novelty)))

# ------------------------------------------------------------------------------
# 2. 2D Two Moons Uncertainty Visualization
# ------------------------------------------------------------------------------
set.seed(42)
n_m <- 300; n1 <- 150; n2 <- 150
t1 <- seq(0, pi, length.out = n1); t2 <- seq(0, pi, length.out = n2)
X_m <- rbind(
  cbind(cos(t1), sin(t1)) + matrix(rnorm(n1 * 2, 0, 0.14), ncol = 2),
  cbind(1 - cos(t2), 1 - sin(t2) - 0.5) + matrix(rnorm(n2 * 2, 0, 0.14), ncol = 2)
)
y_m <- c(rep(0, n1), rep(1, n2))
sc_m <- standardize_fit(X_m)
X_m_std <- standardize_apply(X_m, sc_m)

m_moons_bayes <- train_bayesian_svm_nn(X_m_std, y_m, n_hidden = 6, lr = 0.05,
                                       n_iter = 2000, lambda = 0.005, init_gamma = 1.0,
                                       ard = TRUE, alpha_prior = 1.0, seed = 42)

grid_res <- 140
g1 <- seq(-3.2, 3.2, length.out = grid_res)
g2 <- seq(-3.2, 3.2, length.out = grid_res)
grid_mat <- as.matrix(expand.grid(g1, g2))
u_grid <- predict_bayesian_svm_nn(m_moons_bayes, grid_mat, type = "uncertainty")

z_prob <- matrix(u_grid$prob, nrow = grid_res, ncol = grid_res)
z_nov  <- matrix(u_grid$ood_novelty, nrow = grid_res, ncol = grid_res)

png("phase3_bayesian_uncertainty.png", width = 1100, height = 500, res = 120)
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))

pal_prob <- colorRampPalette(c("#2471A3", "#F8F9F9", "#C0392B"))(60)
image(g1, g2, z_prob, col = pal_prob, zlim = c(0, 1),
      xlab = "Feature 1", ylab = "Feature 2",
      main = "Bayesian ARD-SVM-NN: Predictive P(y=1)")
contour(g1, g2, z_prob, levels = 0.5, add = TRUE, lwd = 2, drawlabels = FALSE)
points(X_m_std[, 1], X_m_std[, 2], col = ifelse(y_m == 1, "#7B241C", "#154360"), pch = 19, cex = 0.7)

pal_nov <- colorRampPalette(c("#117A65", "#F9E79F", "#F4ECF7"))(60)
image(g1, g2, z_nov, col = pal_nov, zlim = c(0, 1),
      xlab = "Feature 1", ylab = "Feature 2",
      main = "Epistemic / OOD Novelty (1 - max kernel sim)")
points(X_m_std[, 1], X_m_std[, 2], col = ifelse(y_m == 1, "#C0392B", "#2471A3"), pch = 19, cex = 0.7)
points(m_moons_bayes$svm_nn$C[, 1], m_moons_bayes$svm_nn$C[, 2], pch = 8, cex = 1.6, lwd = 2, col = "black")

dev.off()
cat("Saved visualization: phase3_bayesian_uncertainty.png\n")
