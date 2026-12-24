## 存檔用程式（不是簡報內容，是為了 README 的圖和表格另外寫的）
## 請先在同一個 R 視窗依序跑完 01 和 02，再執行這一支
dir.create("results", showWarnings = FALSE)
cols <- c("#0072B2", "#D55E00", "#009E73")

## 決策樹
png("results/fig1_tree_pre.png", width = 1500, height = 950, res = 150)
rpart.plot(tree_pre, type = 4, extra = 104, digits = 4, box.palette = "BuGn")
dev.off()
png("results/fig2_tree_post.png", width = 2000, height = 1000, res = 150)
rpart.plot(tree_post, type = 2, extra = 104, fallen.leaves = TRUE,
           box.palette = "auto", shadow.col = "gray", cex = 0.8)
dev.off()
png("results/cp_plot.png", width = 1200, height = 800, res = 150)
plotcp(tree_unpruned)
dev.off()

## 四個模型比較
models <- list("Large tree" = tree_unpruned, "Pre-pruned tree" = tree_pre,
               "1-SE pruned tree" = tree_post, "Random forest" = rf)
acc <- function(m, data) round(100 * mean(predict(m, data, type = "class") == data$species), 2)
model_comparison <- data.frame(Model = names(models),
                               Train_acc = sapply(models, acc, data = train),
                               Test_acc = sapply(models, acc, data = test),
                               row.names = NULL)
print(model_comparison)
write.csv(model_comparison, "results/model_comparison.csv", row.names = FALSE)

## 群數比較
write.csv(k_summary, "results/k_comparison.csv", row.names = FALSE)
png("results/fig3_choose_k.png", width = 1500, height = 650, res = 150)
par(mfrow = c(1, 2), mar = c(4, 4, 2, 1))
plot(ks, wss, type = "b", pch = 19,
     xlab = "Number of clusters K", ylab = "Within-cluster SS")
plot(ks, sil, type = "b", pch = 19,
     xlab = "Number of clusters K", ylab = "Mean silhouette")
dev.off()

## 分群結果與實際品種
scatter <- function(file, group, title) {
  png(file, width = 750, height = 690, res = 130)
  par(mar = c(4, 4, 3, 1))
  plot(X$bill_length_mm, X$flipper_length_mm, col = cols[as.integer(group)], pch = 19,
       xlab = "Bill length (mm)", ylab = "Flipper length (mm)", main = title)
  legend("topleft", legend = levels(group), col = cols, pch = 19, bty = "n")
  dev.off()
}
scatter("results/fig4_clusters.png",
        factor(km3$cluster, 1:3, paste("Cluster", 1:3)), "K-means (K = 3)")
scatter("results/fig5_species.png",
        factor(dat$species, c("Gentoo", "Adelie", "Chinstrap")), "Actual species")

## 階層式集群
png("results/fig6_dendrogram.png", width = 1500, height = 800, res = 150)
par(mar = c(2, 4, 3, 1))
plot(hc, labels = FALSE, hang = -1, main = "Hierarchical clustering", xlab = "", sub = "")
rect.hclust(hc, k = 3, border = cols)
dev.off()

## K = 2 的群特徵（README 的資料故事）
print(round(aggregate(X, by = list(Cluster = fits[[1]]$cluster), FUN = mean), 1))
print(table(Cluster = fits[[1]]$cluster, Species = dat$species))
cat("圖和表格已存入 results/\n")
