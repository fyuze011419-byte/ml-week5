## 隨機森林與集群分析（授課教師：盧宏益）
## 班級：統資四乙
## 學號：412422218
## 姓名：王立翔

## ---- p.5 套件準備 ----
pkgs <- c("palmerpenguins", "rpart", "caret",
          "randomForest", "cluster")
missing <- pkgs[!vapply(pkgs, requireNamespace,
                        logical(1), quietly = TRUE)]
if (length(missing) > 0) {
  install.packages(missing, repos = "https://cloud.r-project.org")
}

## ---- p.6 資料整理 ----
library(palmerpenguins)
features <- c("bill_length_mm", "bill_depth_mm",
              "flipper_length_mm", "body_mass_g")
dat <- as.data.frame(penguins[, c("species", features)])
dat <- dat[complete.cases(dat), ]
dat$species <- droplevels(factor(dat$species))
nrow(dat)
table(dat$species)

## ---- p.8 訓練與測試資料 ----
set.seed(42)
idx <- as.integer(caret::createDataPartition(
  dat$species, p = 0.7, list = FALSE))
train <- dat[idx, ]
test <- dat[-idx, ]
tree_pre <- rpart::rpart(species ~ ., data = train,
  method = "class", parms = list(split = "gini"),
  control = rpart::rpart.control(maxdepth = 3,
    minsplit = 10, minbucket = 3, cp = 0.01, xval = 0))
table(train$species)
table(test$species)

## ---- p.13 建立森林並預測 ----
set.seed(2026)
rf <- randomForest::randomForest(
  species ~ ., data = train,
  ntree = 500, mtry = 2, importance = TRUE)
print(rf)
pred_rf <- predict(rf, newdata = test, type = "class")
table(Predicted = pred_rf, Actual = test$species)
mean(pred_rf == test$species)
tail(rf$err.rate[, "OOB"], 1)

## ---- p.16 比較表與單筆森林投票 ----
pred_tree <- predict(tree_pre, test, type = "class")
comparison <- data.frame(
  Model = c("Pre-pruned tree", "Random forest"),
  Correct = c(sum(pred_tree == test$species),
              sum(pred_rf == test$species)),
  N = nrow(test),
  Accuracy = c(mean(pred_tree == test$species),
               mean(pred_rf == test$species)))
comparison
new_penguin <- data.frame(bill_length_mm = 46,
  bill_depth_mm = 18, flipper_length_mm = 190,
  body_mass_g = 3500)
predict(rf, new_penguin, type = "prob")

## ---- p.25 特徵、標準化與距離 ----
X <- dat[, features]
summary(X)
Z <- scale(X)
round(colMeans(Z), 6)
round(apply(Z, 2, sd), 6)
d <- dist(Z, method = "euclidean")
as.matrix(d)[1:3, 1:3]

## ---- p.28 K-means 分三群 ----
set.seed(2026)
km3 <- kmeans(Z, centers = 3,
              nstart = 50, iter.max = 100)
km3$size
round(km3$centers, 2)
km3$tot.withinss
km3$iter

## ---- p.30 原尺度群特徵 ----
profile <- aggregate(X,
  by = list(Cluster = km3$cluster), FUN = mean)
round(profile, 1)
table(km3$cluster)
table(Cluster = km3$cluster, Species = dat$species)

## ---- p.33 分群散布圖 ----
cols <- c("#0072B2", "#D55E00", "#009E73")
plot(X$bill_length_mm, X$flipper_length_mm,
     col = cols[km3$cluster], pch = 19,
     xlab = "Bill length (mm)", ylab = "Flipper length (mm)")
legend("topleft", legend = paste("Cluster", 1:3),
       col = cols, pch = 19, bty = "n")

## ---- p.37 不同 K 的模型 ----
ks <- 2:6
fits <- lapply(ks, function(k) {
  set.seed(2026)
  kmeans(Z, centers = k, nstart = 50, iter.max = 100)
})
wss <- vapply(fits, function(m) m$tot.withinss, numeric(1))

## ---- p.38 平均輪廓係數 ----
sil <- vapply(fits, function(m) {
  s <- cluster::silhouette(m$cluster, d)
  mean(s[, "sil_width"])
}, numeric(1))
k_summary <- data.frame(
  K = ks, WSS = wss, Silhouette = sil)
k_summary
ks[which.max(sil)]

## ---- p.41 群數比較圖 ----
plot(ks, wss, type = "b", pch = 19,
     xlab = "Number of clusters K", ylab = "Within-cluster SS")
plot(ks, sil, type = "b", pch = 19,
     xlab = "Number of clusters K", ylab = "Mean silhouette")

## ---- p.43 樹狀圖與切群 ----
hc <- hclust(d, method = "ward.D2")
plot(hc, labels = FALSE, hang = -1,
     main = "Hierarchical clustering", xlab = "", sub = "")
rect.hclust(hc, k = 3,
            border = c("#0072B2", "#D55E00", "#009E73"))
hc3 <- cutree(hc, k = 3)
table(hc3)
table(Kmeans = km3$cluster, Hierarchical = hc3)
aggregate(X, by = list(Cluster = hc3), FUN = mean)

## ---- p.48 原尺度分群的敏感度 ----
set.seed(2026)
km_raw <- kmeans(X, centers = 3,
                 nstart = 50, iter.max = 100)
table(Standardized = km3$cluster, Raw = km_raw$cluster)
raw_sil <- mean(cluster::silhouette(
  km_raw$cluster, d)[, "sil_width"])
c(Standardized = mean(cluster::silhouette(
    km3$cluster, d)[, "sil_width"]),
  Raw_partition_on_Z = raw_sil)
