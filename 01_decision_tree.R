## 決策樹 R 
## 班級：統資四乙
## 學號：412422218
## 姓名：王立翔

## ---- p.3 安裝與載入套件 ----
pkgs <- c("palmerpenguins", "rpart",
          "rpart.plot", "caret", "dplyr")
missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace,
                             logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  install.packages(missing_pkgs,
                   repos = "https://cloud.r-project.org")
}
library(palmerpenguins)
library(rpart)
library(rpart.plot)
library(caret)
library(dplyr)

## ---- p.4 選取變數與完整個案 ----
vars <- c("species", "bill_length_mm", "bill_depth_mm",
          "flipper_length_mm", "body_mass_g")
clean_penguins <- penguins %>%
  dplyr::select(dplyr::all_of(vars)) %>%
  as.data.frame()
keep <- complete.cases(clean_penguins)
clean_penguins <- clean_penguins[keep, ]
clean_penguins$species <-
  droplevels(factor(clean_penguins$species))
nrow(clean_penguins)
table(clean_penguins$species)

## ---- p.5 70%／30% 分層切分 ----
set.seed(42)
train_idx <- as.integer(caret::createDataPartition(
  clean_penguins$species, p = 0.7, list = FALSE
))
train_data <- clean_penguins[train_idx, ]
test_data <- clean_penguins[-train_idx, ]
table(train_data$species)
table(test_data$species)
nrow(train_data)
nrow(test_data)

## ---- p.6 較大樹 ----
set.seed(2026)
tree_unpruned <- rpart(
  species ~ ., data = train_data, method = "class",
  parms = list(split = "gini"),
  control = rpart.control(
    cp = 0, minsplit = 2, minbucket = 1,
    maxdepth = 30, xval = 10
  )
)
print(tree_unpruned)

dev.new(width = 28, height = 8)
rpart.plot(
  tree_unpruned,
  type = 2,
  extra = 104,
  fallen.leaves = TRUE,
  box.palette = "auto",
  shadow.col = "gray",
  cex = 0.7
)

## ---- p.8 預剪枝樹 ----
tree_pre <- rpart(
  species ~ ., data = train_data, method = "class",
  parms = list(split = "gini"),
  control = rpart.control(
    maxdepth = 3, minsplit = 10,
    minbucket = 3, cp = 0.01, xval = 0
  )
)
rpart.plot(tree_pre, type = 4, extra = 104,
           digits = 4, box.palette = "BuGn")

## ---- p.10 新個案 ----
new_penguin <- data.frame(
  bill_length_mm = 46, bill_depth_mm = 18,
  flipper_length_mm = 190, body_mass_g = 3500
)
predict(tree_pre, newdata = new_penguin,
        type = "class")
predict(tree_pre, newdata = new_penguin,
        type = "prob")

## ---- p.11 測試集混淆矩陣 ----
pred_species <- predict(
  tree_pre, newdata = test_data, type = "class"
)
pred_species <- factor(pred_species,
                       levels = levels(test_data$species))
conf_matrix <- caret::confusionMatrix(
  data = pred_species, reference = test_data$species
)
print(conf_matrix$table)
cat(sprintf("Test accuracy: %.2f%%\n",
            100 * conf_matrix$overall["Accuracy"]))

## ---- p.13 特徵重要性 ----
importance <- tree_pre$variable.importance
importance_df <- data.frame(
  Feature = names(importance),
  Score = as.numeric(importance)
)
importance_df$Percent <-
  100 * importance_df$Score / sum(importance_df$Score)
importance_df <- importance_df[
  order(importance_df$Percent, decreasing = TRUE), ]
print(transform(importance_df,
                Percent = round(Percent, 1)))

ggplot(importance_df,
       aes(x = reorder(Feature, Percent), y = Percent)) +   # 簡報漏了這個 +
  geom_col(width = 0.5, fill = "steelblue") +
  geom_text(
    aes(label = sprintf("%.1f%%", Percent)),
    hjust = -0.2,
    size = 4
  ) +
  coord_flip() +
  scale_y_continuous(
    breaks = seq(0, 100, 5),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  )

## ---- p.15 交叉驗證與 1-SE 後剪枝 ----
printcp(tree_unpruned)
cp_tab <- tree_unpruned$cptable
i_min <- which.min(cp_tab[, "xerror"])
limit <- cp_tab[i_min, "xerror"] +
  cp_tab[i_min, "xstd"]
i_1se <- which(cp_tab[, "xerror"] <= limit)[1]
cp_1se <- cp_tab[i_1se, "CP"]
tree_post <- prune(tree_unpruned, cp = cp_1se)
plotcp(tree_unpruned)

dev.new(width = 24, height = 9)
# 繪製剪枝後的決策樹
rpart.plot(
  tree_post,
  type = 2,
  extra = 104,
  fallen.leaves = TRUE,
  box.palette = "auto",
  shadow.col = "gray",
  cex = 0.8,
  tweak = 1.0
)

## ---- p.19 延伸：加入棲息島嶼 island ----
extended <- as.data.frame(
  penguins[keep, c(vars, "island")]
)
extended$island <- factor(extended$island)
train_extended <- extended[train_idx, ]
tree_island <- rpart(
  species ~ ., data = train_extended, method = "class",
  control = rpart.control(maxdepth = 3,
                          minsplit = 10, minbucket = 3, cp = 0.01, xval = 0)
)
print(tree_island)
