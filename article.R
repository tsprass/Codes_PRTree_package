#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## Replication script for
## "PRTree: An R Package for Probabilistic Regression Trees"
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## Package and options ----

library("PRTree")
library("ggplot2")
library("rpart")
library("dplyr")

options(
  prompt = "R> ",
  continue = "+  ",
  width = 70,
  useFancyQuotes = FALSE,
  scipen = 999
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#
# Section 3: The PRTree Package ----
# 
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## 3.1 Main Interface ----
pr_tree_control()


## 3.4 Auxiliary Functions ----
##     Sigma Grid Generation
set.seed(1234)
expand_sigma_grid(n_feat = 3)
expand_sigma_grid(X = matrix(runif(100 * 3, 0, 10), ncol = 3))

#     Data Splitting 
set.seed(1234)
n_obs <- 100
is_NA <- c(rep(TRUE, 10), rep(FALSE, 90))
summary(train_test_split(n_obs = n_obs, is_NA = is_NA))
summary(train_test_split(n_obs = n_obs, is_NA = is_NA, stratify = TRUE))


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#
# Section 4: llustrative Examples ----
# 
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
## 4.1 Data description ----
data("economics")
X <- as.data.frame(economics[, sapply(economics, is.numeric)])
y <- X$uempmed
X$uempmed <- NULL

set.seed(1234)
X_miss <- X
for (i in 1:ncol(X)) {
  q90 <- quantile(X_miss[, i], 0.9)
  X_miss[X_miss[, i] > q90, i] <- NA
}

## 4.2 Basic usage ----
ctrl <- pr_tree_control(
  max_terminal_nodes = 30,
  dist = "gamma",
  shape = 1.5,
  by_node = TRUE)

set.seed(1234)
fit <- pr_tree(y = y, X = X, control = ctrl)
print(fit)

s <- summary(fit)
print(head(s$terminal_nodes), digits = 4, row.names = FALSE)

plot(fit, y = y)
# pdf("plot.pdf", width = 15, height = 8)
# plot(fit, y = y)
# dev.off()

plot_tree(fit)
# pdf("plot_tree.pdf", width = 11, height = 8)
# plot_tree(fit)
# dev.off()

head(predict(fit, X))

## 4.3. Handling Missing Predictors ----
set.seed(1234)
idx <- train_test_split(
  n_obs = nrow(X_miss),
  is_NA = apply(X_miss, 1, anyNA),
  stratify = TRUE)
summary(idx)

ctrl <- pr_tree_control(
  max_terminal_nodes = 30,
  by_node = TRUE,
  n_candidates = ncol(X),
  tiny_sigma = 0,
  dist = "gamma",
  shape = 1.5,
  idx_train = idx$idx_train)
ctrlC <- rpart.control(minbucket = 5, minsplit = 10)

set.seed(1234)
fit <- pr_tree(y = y, X = X, control = ctrl)
set.seed(1234)
fit_miss <- pr_tree(y = y, X = X_miss, control = ctrl)
set.seed(1234)
cart <- rpart(y ~ ., data =  data.frame(y, X), control = ctrlC)
cp_best <- cart$cptable[which.min(cart$cptable[, "xerror"]), "CP"]
fit_cart <- prune(cart, cp = cp_best)
set.seed(1234)
cart_miss <- rpart(y ~ ., data = data.frame(y, X_miss), control = ctrlC)
w_best <- which.min(cart_miss$cptable[, "xerror"])
cp_best_miss <- cart_miss$cptable[w_best, "CP"]
fit_cart_miss <- prune(cart_miss, cp = cp_best_miss)

rmse <- c(
  PRTree = sqrt(mean((y - fit$yhat)^2)),
  PRTree_missing = sqrt(mean((y - fit_miss$yhat)^2)),
  CART = sqrt(mean((y - predict(fit_cart))^2)),
  CART_missing = sqrt(mean((y - predict(fit_cart_miss))^2))
)
round(rmse, 5)


ord <- order(X$pop)
df_plot <- bind_rows(
  data.frame(pop = X$pop[ord], observed = y[ord], 
             fitted = fit$yhat[ord], Method = "PRTree"),
  data.frame(pop = X$pop[ord], observed = y[ord],
             fitted = fit_miss$yhat[ord], Method = "PRTree (MNAR)"),
  data.frame(pop = X$pop[ord], observed = y[ord],
             fitted = predict(fit_cart)[ord], Method = "CART"),
  data.frame(pop = X$pop[ord], observed = y[ord],
             fitted = predict(fit_cart_miss)[ord], Method = "CART (MNAR)"))

cols <- c("PRTree" = "#0072B2", "PRTree (MNAR)" = "#0072B2",
          "CART" = "#D55E00", "CART (MNAR)" = "#D55E00")
ggplot(df_plot, aes(x = pop)) +
  geom_point(aes(y = observed), colour = "black", alpha = 0.45,size = 0.9) +
  geom_line(aes(y = fitted, colour = Method),linewidth = 0.9) +
  facet_wrap(~Method, ncol = 2) +
  scale_colour_manual(values = cols) +
  labs(x = "Population",
       y = "Median unemployment duration") +
  theme_bw(base_size = 16) +
  theme(legend.position = "none")
# pdf("missing.pdf", width = 16, height = 8)
# ggplot(df_plot, aes(x = pop)) +
#   geom_point(aes(y = observed), colour = "black", alpha = 0.45,size = 0.9) +
#   geom_line(aes(y = fitted, colour = Method),linewidth = 0.9) +
#   facet_wrap(~Method, ncol = 2) +
#   scale_colour_manual(values = cols) +
#   labs(x = "Population",
#        y = "Median unemployment duration") +
#   theme_bw(base_size = 16) +
#   theme(legend.position = "none")
# dev.off()


## 4.4 Cross-validation ----
set.seed(1234)
folds <- train_test_split(
  n_obs = nrow(X_miss),
  is_NA = apply(X_miss, 1, anyNA),
  stratify = TRUE,
  n_rep = 10
)
summary(folds)

ctrl_cv <- pr_tree_control_cv(
  max_terminal_nodes = 30,
  by_node = TRUE,
  n_candidates = ncol(X_miss),
  dist = "gamma",
  shape = 1.5,
  fold_idx = folds$fold_idx,
  method = "kfold"
)
print(ctrl_cv)

cv_fits <- lapply(0:2, function(fill) {
  set.seed(1234)
  pr_tree_cv(y = y, X = X_miss, verbose = FALSE, 
             fill_type = fill, control_cv = ctrl_cv
  )
})
names(cv_fits) <- paste0("fill_type=", 0:2)

print(cv_fits[["fill_type=0"]], digits = 6)
print(summary(cv_fits[["fill_type=0"]]), digits = 5)

plot(cv_fits[["fill_type=0"]])
# pdf("plot_cv.pdf", width = 12, height = 8)
# plot(cv_fits[["fill_type=0"]])
# dev.off()

df <- do.call(rbind, lapply(seq_along(cv_fits), function(i) {
  fit <- cv_fits[[i]]
  fill <- as.character(i - 1)
  rbind(data.frame(RMSE = fit$rmse_by_rep$test, Fill = fill, type = "test"),
        data.frame(RMSE = fit$rmse_by_rep$validation, Fill = fill, 
                   type = "validation"))
}))
ggplot(df, aes(x = Fill, y = RMSE, fill = type)) +
  geom_boxplot(position = position_dodge(width = 0.8), width = 0.6) +
  labs(x = "Fill", y = "RMSE", fill = "Type") +
  theme_bw()
# pdf("comparison.pdf", width = 8, height = 4)
# ggplot(df, aes(x = Fill, y = RMSE, fill = type)) +
#   geom_boxplot(position = position_dodge(width = 0.8), width = 0.6) +
#   labs(x = "Fill", y = "RMSE", fill = "Type") +
#   theme_bw()
# dev.off()


sessionInfo()
