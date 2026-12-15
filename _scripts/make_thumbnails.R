# Project thumbnails for the Research section, as genuine (simulated) analyses.
# Usage: Rscript make_figs.R <output_dir>
suppressPackageStartupMessages({
  library(ggplot2); library(patchwork); library(MASS)
})
out <- commandArgs(TRUE)[1]
set.seed(2025)
W <- 4.6; H <- 5   # matches the ~0.92 aspect of the scRNA-seq UMAP thumbnail

theme_thumb <- theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 11),
        legend.position = "bottom", legend.title = element_blank())

# ============================================================ microbiome
# Binary disease outcome predicted by a logistic classifier from (simulated)
# microbiome features; split vs cross conformal prediction sets.
sim <- function(n, p = 15) {
  X <- matrix(rnorm(n * p), n, p)
  beta <- c(1.2, -1, 0.8, 0.6, rep(0, p - 4))
  y <- rbinom(n, 1, plogis(X %*% beta))
  data.frame(y = factor(y), X)
}
score <- function(fit, d) {            # nonconformity of each label: 1 - p(label)
  p1 <- predict(fit, d, type = "response")
  cbind(`0` = p1, `1` = 1 - p1)
}
levels_ <- seq(0.5, 0.95, by = 0.05)
one_rep <- function() {
  train <- sim(200); test <- sim(500)
  ytest <- as.integer(as.character(test$y)) + 1
  res <- list()
  # split conformal: 2/3 proper training, 1/3 calibration
  idx <- sample(nrow(train), 120)
  fit <- suppressWarnings(glm(y ~ ., binomial, train[idx, ]))
  cal <- train[-idx, ]
  s_cal <- score(fit, cal)[cbind(seq_len(nrow(cal)), as.integer(as.character(cal$y)) + 1)]
  s_te <- score(fit, test)
  pv_split <- sapply(1:2, function(k)
    (colSums(outer(s_cal, s_te[, k], ">=")) + 1) / (length(s_cal) + 1))
  # cross conformal (Vovk): K folds, pooled calibration scores
  K <- 5; folds <- sample(rep(1:K, length.out = nrow(train)))
  cnt <- matrix(0, nrow(test), 2)
  for (k in 1:K) {
    f <- suppressWarnings(glm(y ~ ., binomial, train[folds != k, ]))
    v <- train[folds == k, ]
    sv <- score(f, v)[cbind(seq_len(nrow(v)), as.integer(as.character(v$y)) + 1)]
    st <- score(f, test)
    for (l in 1:2) cnt[, l] <- cnt[, l] + colSums(outer(sv, st[, l], ">="))
  }
  pv_cross <- (cnt + 1) / (nrow(train) + 1)
  for (m in c("Split conformal", "Cross conformal")) {
    pv <- if (m == "Split conformal") pv_split else pv_cross
    for (lv in levels_) {
      sets <- pv > 1 - lv
      res[[length(res) + 1]] <- data.frame(
        method = m, level = lv,
        coverage = mean(sets[cbind(seq_along(ytest), ytest)]),
        size = mean(rowSums(sets)))
    }
  }
  do.call(rbind, res)
}
reps <- do.call(rbind, replicate(40, one_rep(), simplify = FALSE))
summ <- aggregate(cbind(coverage, size) ~ method + level, reps, mean)

cols <- c("Split conformal" = "#1E3765", "Cross conformal" = "#E07A3F")
p_cov <- ggplot(summ, aes(level, coverage, colour = method)) +
  geom_abline(linetype = "dashed", colour = "grey55") +
  geom_line(linewidth = 0.9) + geom_point(size = 1.6) +
  scale_colour_manual(values = cols) +
  labs(x = NULL, y = "Empirical coverage", title = "Coverage") +
  theme_thumb
p_size <- ggplot(summ, aes(level, size, colour = method)) +
  geom_line(linewidth = 0.9) + geom_point(size = 1.6) +
  scale_colour_manual(values = cols) +
  labs(x = "Confidence level", y = "Mean set size", title = "Prediction set size") +
  theme_thumb
g <- (p_cov / p_size) + plot_layout(heights = c(1, 1), guides = "collect") &
  theme(legend.position = "bottom")
ggsave(file.path(out, "project-microbiome.png"), g, width = W, height = H,
       dpi = 220, bg = "white")

# ============================================================ covariance
# Data from a covariance that is linear in known structure matrices,
# Sigma = t0*I + t1*A1 + t2*A2. Compare the sample covariance (n = 25, p = 20)
# with the structured estimate (least squares on vec(S) over the basis).
p <- 20; n <- 25
A1 <- outer(1:p, 1:p, function(i, j) as.numeric(abs(i - j) == 1))          # neighbours
A2 <- outer(1:p, 1:p, function(i, j) as.numeric((i <= 10) == (j <= 10) & i != j)) # blocks
theta <- c(1, 0.35, 0.25)
Sigma <- theta[1] * diag(p) + theta[2] * A1 + theta[3] * A2
X <- mvrnorm(n, rep(0, p), Sigma)
S <- cov(X)
B <- cbind(c(diag(p)), c(A1), c(A2))
th_hat <- qr.solve(B, c(S))
Sig_hat <- matrix(B %*% th_hat, p)

to_df <- function(M, lab) {
  data.frame(i = rep(1:p, p), j = rep(1:p, each = p), v = c(M), panel = lab)
}
df <- rbind(to_df(Sigma, "True"),
            to_df(S, sprintf("Sample (n = %d)", n)),
            to_df(Sig_hat, "GLM estimate"))
df$panel <- factor(df$panel, levels = unique(df$panel))
lim <- max(abs(df$v))

# error vs sample size, averaged over replicates
err <- do.call(rbind, lapply(c(10, 20, 40, 80, 160), function(nn) {
  e <- replicate(50, {
    Xn <- mvrnorm(nn, rep(0, p), Sigma); Sn <- cov(Xn)
    Sh <- matrix(B %*% qr.solve(B, c(Sn)), p)
    c(norm(Sn - Sigma, "F"), norm(Sh - Sigma, "F"))
  })
  data.frame(n = nn, est = c("Sample", "Structured GLM"), err = rowMeans(e))
}))

hm <- ggplot(df, aes(j, i, fill = v)) + geom_raster() +
  scale_y_reverse() + coord_equal() +
  scale_fill_gradient2(low = "#2C7BB6", mid = "white", high = "#7B3294",
                       limits = c(-lim, lim), name = NULL) +
  facet_wrap(~panel, ncol = 3) +
  theme_void(base_size = 10) +
  theme(strip.text = element_text(size = 9, margin = margin(b = 3)),
        legend.position = "none")
ln <- ggplot(err, aes(n, err, colour = est)) +
  geom_line(linewidth = 0.9) + geom_point(size = 1.6) +
  scale_x_log10(breaks = c(10, 20, 40, 80, 160)) +
  scale_colour_manual(values = c("Sample" = "grey50", "Structured GLM" = "#7B3294")) +
  labs(x = "Sample size n", y = "Frobenius error", title = "Estimation error") +
  theme_thumb
g2 <- hm / ln + plot_layout(heights = c(0.8, 1.2))
ggsave(file.path(out, "project-covariance.png"), g2, width = W, height = H,
       dpi = 220, bg = "white")
cat("done\n")
