# ================================================================
# 0. 载入包 -------------------------------------------------------
# ================================================================
library(raster)
library(lubridate)
library(tidyverse)
library(dplyr)
library(caret)
library(xgboost)
library(Matrix)
library(doParallel)
library(SHAPforxgboost)
library(ParBayesianOptimization)

# ================================================================
# 1. 通用函数 / 并行 ------------------------------------------------
# ================================================================
set.seed(123)

cl <- makeCluster(detectCores() - 4)
clusterEvalQ(cl, library(xgboost))
clusterEvalQ(cl, library(Matrix))
registerDoParallel(cl)

setwd("E:\\GEDI_resilience\\Machine_Learning_explain")

data1 <- stack("mean_LAI_Relationwith_lambdaAR1_2019_2023_6km_R5pixels_LULCchange_PCA.tif")
data2 <- stack("obs_all_variables1_6km.tif")
all1  <- stack(data1, data2)

template <- raster(extent(all1), res = c(0.1, 0.1), crs = crs(all1))

all1_01deg <- projectRaster(from = all1, to   = template, method = "bilinear", alignOnly = FALSE)

dt_table <- as.data.frame(all1_01deg, xy = TRUE) %>%
  na.omit() %>%
  mutate(across(c(x, y), round, digits = 4)) %>%
  dplyr::select(pr, Temp, VPD, swe, RD, sand_0.5cm_mean, soc_0.5cm_mean, cec_0.5cm_mean, pop, HM, Nightlight, R_AR1_PC1) 

M <- cor(dt_table)
library(corrplot)
# 画热图，按层次聚类排序
corrplot(M,
         method    = "color",       # “color” 表示方块填色
         type      = "upper",       # 只画上三角
         order     = "hclust",      # 聚类排序
         tl.col    = "black",       # 标签颜色
         tl.srt    = 45,            # 标签倾斜角度
         addCoef.col = "black",     # 在格子里加相关系数
         number.cex  = 0.7,         # 系数字体大小
         col       = colorRampPalette(c("blue", "white", "red"))(200)
)

y_name <- c("R_AR1_PC1")
x_cols <- c("pr", "Temp", "VPD", "swe", "RD", "sand_0.5cm_mean", "soc_0.5cm_mean", "cec_0.5cm_mean", "pop", "HM", "Nightlight")

#=================================
r2_summary <- function(data, lev = NULL, model = NULL) {
  ss_res <- sum((data$obs - data$pred)^2)
  ss_tot <- sum((data$obs - mean(data$obs))^2)
  r2 <- 1 - (ss_res / ss_tot)
  out <- c(R2 = r2)
  return(out)
}

# (c) trainControl 与 tuneGrid
train_control <- trainControl(
  method = "cv",
  number = 5,
  verboseIter = TRUE,
  summaryFunction = r2_summary,
  allowParallel = TRUE
)

tune_grid <- expand.grid(
  nrounds = c(200,400, 600,800),   # 需要搜索的树数
  max_depth = c(3, 6, 8),       # 需要搜索的深度
  eta = c(0.01, 0.1),           # 需要搜索的学习率
  gamma = 0,                    # 其余参数用固定值
  colsample_bytree = 0.8,
  min_child_weight = 1,
  subsample = 0.8
)


# -----------------------------
# 2. 遍历所有目标变量，逐个执行
# -----------------------------

cat("\n==============================\n")
cat("开始处理目标变量: ", y_name, "\n")

# 2.1 提取 Y 向量
Y_vector <- as.numeric(dt_table[[y_name]])
X_matrix_all <- as.matrix(dt_table[, x_cols])
# 2.2 划分训练/测试集
set.seed(123)
train_index <- createDataPartition(Y_vector, p = 0.7, list = FALSE)

X_train <- X_matrix_all[train_index, ]
Y_train <- Y_vector[train_index]
X_test  <- X_matrix_all[-train_index, ]
Y_test  <- Y_vector[-train_index]

# 2.3 用 caret+xgbTree 进行调参 (5折交叉验证)
#     如果调参很费时，可考虑只在第一次循环时调参，后续直接用相同参数
set.seed(123)
xgb_caret_model <- train(
  x = X_train,
  y = Y_train,
  method = "xgbTree",
  trControl = train_control,
  tuneGrid = tune_grid,
  metric = "R2",
  maximize = TRUE
)

perf <- getTrainPerf(xgb_caret_model)
print(perf)

# 2.4 提取最佳参数, 并用 xgb.train() 训练最终模型
best_params <- xgb_caret_model$bestTune

# 创建 DMatrix
dtrain <- xgb.DMatrix(data = X_train, label = Y_train)
dtest  <- xgb.DMatrix(data = X_test,  label = Y_test)

params <- list(
  objective = "reg:squarederror",
  eta = best_params$eta,
  max_depth = best_params$max_depth,
  gamma = best_params$gamma,
  colsample_bytree = best_params$colsample_bytree,
  min_child_weight = best_params$min_child_weight,
  subsample = best_params$subsample
)

watchlist <- list(train = dtrain, eval = dtest)

model_best <- xgb.train(
  params = params,
  data = dtrain,
  nrounds = best_params$nrounds,
  watchlist = watchlist,
  early_stopping_rounds = 10,
  print_every_n = 50
)

# 2.5 进行预测并计算 R²
preds_best <- predict(model_best, X_test)

ss_res_best <- sum((Y_test - preds_best)^2)
ss_tot_best <- sum((Y_test - mean(Y_test))^2)
r_squared_best <- 1 - (ss_res_best / ss_tot_best)

cat("目标变量:", y_name, " 的 R²:", r_squared_best, "\n")

# 将结果记录下来
results <- rbind(results, data.frame(y_name = y_name, R2 = r_squared_best))

# 如果想保留模型对象，也可以放进列表
model_list[[y_name]] <- model_best

# 2.6 绘制并保存2D binning图 (PDF)
library(ggpmisc)
df_plot1 <- data.frame(Actual = Y_test, Predicted = predict(model_best, X_test))
df_plot2 <- data.frame(Actual = Y_train, Predicted = predict(model_best, X_train))

formula <- y ~ x

p1 <- ggplot(df_plot1, aes(x = Actual, y = Predicted)) +
  geom_bin2d(bins = 60) +
  scale_fill_viridis_c(option = "magma") +
  geom_smooth(method = "lm", color = "red", linetype = "dashed", se = FALSE) +
  stat_poly_eq(
    aes(label = paste(..eq.label.., ..rr.label.., sep = "~~~")),
    formula = formula,
    parse = TRUE,
    label.x.npc = "left",    # 放左侧
    label.y.npc = 0.95       # 放顶部稍下
  ) +
  labs(title = paste("Testing", y_name)) +
  theme_bw()

p2 <- ggplot(df_plot2, aes(x = Actual, y = Predicted)) +
  geom_bin2d(bins = 60) +
  scale_fill_viridis_c(option = "magma") +
  geom_smooth(method = "lm", color = "red", linetype = "dashed", se = FALSE) +
  stat_poly_eq(
    aes(label = paste(..eq.label.., ..rr.label.., sep = "~~~")),
    formula = formula,
    parse = TRUE,
    label.x.npc = "left",    # 放左侧
    label.y.npc = 0.95       # 放顶部稍下
  ) +
  labs(title = paste("Testing", y_name)) +
  theme_bw()

B = ggpubr::ggarrange(p1, p2, ncol = 2)

#===========================================
model_best  <- readRDS("R_AR1_PC1_XGB_model_explain.rds")
library(caret)
set.seed(123)

# 目标子样本大小
n_sample <- 30000

# 计算抽样比例
frac <- n_sample / length(Y_test)

# 分层抽样，返回索引
sample_idx <- createDataPartition(Y_test, p = frac, list = FALSE)

# 构造子集
X_sub <- X_test[sample_idx, ]
Y_sub <- Y_test[sample_idx]

# 计算这部分的 SHAP
shap_sub <- shap.values(xgb_model = model_best,
                        X_train   = X_sub)$shap_score
shap_sub_long <- shap.prep(shap_contrib = shap_sub, X_train = X_sub)

A = shap.plot.summary(shap_sub_long)

g1 <- shap.plot.dependence(data_long = shap_sub_long, x = 'Temp', y = 'Temp', color_feature = 'Temp') 
g2 <- shap.plot.dependence(data_long = shap_sub_long, x = 'pr', y = 'pr', color_feature = 'pr') 
g3 <- shap.plot.dependence(data_long = shap_sub_long, x = 'VPD', y = 'VPD', color_feature = 'VPD') 

C = ggpubr::ggarrange(g2,g3,g1, nrow = 3)

D = ggpubr::ggarrange(A,C, ncol = 2)
ggpubr::ggarrange(B,D, nrow = 2,heights = c(0.3, 0.7))

# 如果您也想保存模型, 可以在这里:
saveRDS(model_best, file = paste0(y_name, "_XGB_model_explain.rds"))

# 结束循环
stopCluster(cl)
registerDoSEQ()