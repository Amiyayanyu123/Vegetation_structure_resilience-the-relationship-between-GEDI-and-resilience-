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

setwd("E:\\GEDI_resilience\\Machine_Learning_topredict")

data1 <- stack("mean_LAI_Relationwith_lambdaAR1_2019_2023_6km_R5pixels_LULCchange_PCA.tif")
data2 <- stack("obs.tif")
all1  <- stack(data1, data2)

template <- raster(extent(all1), res = c(0.1, 0.1), crs = crs(all1))

all1_01deg <- projectRaster(from = all1, to   = template, method = "bilinear", alignOnly = FALSE)

dt_table <- as.data.frame(all1_01deg, xy = TRUE) %>%
  na.omit() %>%
  mutate(across(c(x, y), round, digits = 4)) %>%
  dplyr::select(pr, Temp, PET, VPD, SM, swe, AET, DEM, R_AR1_PC1) %>%
  rename(Pre = pr, SWE = swe)

y_name <- c("R_AR1_PC1")
x_cols       <- c("Pre", "Temp", "PET", "VPD", "SM", "SWE", "AET", "DEM")

results    <- data.frame(y_name = character(), R2 = numeric(), stringsAsFactors = FALSE)
model_list <- list()

#=================================
r2_summary <- function(data, lev = NULL, model = NULL) {
  ss_res <- sum((data$obs - data$pred)^2)
  ss_tot <- sum((data$obs - mean(data$obs))^2)
  r2 <- 1 - (ss_res / ss_tot)
  out <- c(R2 = r2)
  return(out)
}

# (b) 并行环境(如需要可放在循环外，下面的示例把调参过程也在循环里)
cl <- makeCluster(detectCores() - 3)
registerDoParallel(cl)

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
  df_plot1 <- data.frame(Actual = Y_test, Predicted = preds_best)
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
  
  ggpubr::ggarrange(p1, p2, ncol = 2)
  
  
  # 如果您也想保存模型, 可以在这里:
  saveRDS(model_best, file = paste0(y_name, "_XGB_model_Terraclimate.rds"))

# 结束循环
stopCluster(cl)
registerDoSEQ()
#==============================================SHAP

library(shapviz)
model_best = readRDS("R_AR1_PC1_XGB_model_Terraclimate.rds")

X_train_df <- as.data.frame(X_train)

cor_mat <- cor(X_train_df, use = "pairwise.complete.obs")

# 构建 shapviz 对象，传入分组信息
sv <- shapviz(
  object      = model_best,
  X           = X_train,        # 用于背景分布
  X_pred      = X_test,         # 要解释的那部分
  type        = "raw",          # 原始 SHAP
  group_features = list(
    Climate = c("Temp","PET","VPD"),
    Water   = c("Pre","AET"),
    DEM = "DEM",
    SM = "SM",
    SWE = "SWE"
  )
)

# 绘制按组聚合的全局重要性条形图
plot(sv, kind = "bar", groups = TRUE) +
  ggtitle("Grouped SHAP Importance")




#=======================Prediction
setwd("E:\\GEDI_resilience\\Machine_Learning_topredict")
mask1 = stack("mask1_obs_2019_2023.tif") 
mask1 <- projectRaster(from = mask1, to   = template, method = "ngb", alignOnly = FALSE)
mask1[mask1 == 0] <- NA

data1 <- stack("obs.tif") 
data2 <- stack("variables_2c_Future.tif") 
data3 <- stack("variables_4c_Future.tif") 

data1 <- projectRaster(from = data1, to   = template, method = "bilinear", alignOnly = FALSE)
data2 <- projectRaster(from = data2, to   = template, method = "bilinear", alignOnly = FALSE)
data3 <- projectRaster(from = data3, to   = template, method = "bilinear", alignOnly = FALSE)

names(data1) = c("Pre","Temp","PET","VPD","SM","SWE","AET","DEM")
names(data2) = c("Pre","Temp","PET","VPD","SM","SWE","AET","DEM")
names(data3) = c("Pre","Temp","PET","VPD","SM","SWE","AET","DEM")

data1 <- mask(x = data1, mask = mask1)
data2 <- mask(x = data2, mask = mask1)
data3 <- mask(x = data3, mask = mask1)

raster_list <- list(
  data1 = data1,
  data2 = data2,
  data3 = data3
)

model_files <- list.files(pattern = "\\.rds$", full.names = TRUE)

my_predict_xgb <- function(model, newdata) {
  newdata_mat <- as.matrix(newdata)
  preds <- predict(model, newdata_mat)
  return(preds)
}

library(raster)

# 定义一个全球经度、南北纬度限区的 extent
lat_extent <- extent(-180, 180, -51.6, 51.6)

# 创建一个文件夹用来存储预测结果（若已存在可忽略）
if (!dir.exists("Predictions")) dir.create("Predictions")

for (m_i in seq_along(model_files)) {
  
  model_path <- model_files[m_i]
  model_obj  <- readRDS(model_path)
  model_name <- gsub("\\.rds$", "", basename(model_path))
  
  for (d_i in seq_along(raster_list)) {
    cur_data  <- raster_list[[d_i]]
    data_name <- names(raster_list)[d_i]
    
    # —— 在预测前先裁剪到目标纬度带 —— 
    cur_data_trimmed <- crop(cur_data, lat_extent)
    
    # 重点：指定 fun = my_predict_xgb
    pred_raster <- raster::predict(
      cur_data_trimmed,
      model = model_obj,
      fun   = my_predict_xgb,
      progress = "text"
    )
    
    # （可选）再做一次 crop，确保没有越界的像元
    pred_raster <- crop(pred_raster, lat_extent)
    
    # 输出文件
    output_name <- paste0(data_name, "_", model_name, ".tif")
    writeRaster(
      pred_raster,
      filename = file.path("E:\\GEDI_resilience\\Machine_Learning_topredict", 
                           "Predictions",
                           output_name),
      overwrite = TRUE
    )
  }
}

#============================
library(raster)

# 1. 指定文件夹，列出所有 tif 文件
pred_dir <- "E:\\GEDI_resilience\\Machine_Learning_topredict\\Predictions"
tif_files <- list.files(pred_dir, pattern = "\\.tif$", full.names = TRUE)

# 2. 构建一个空的数据框，用于存储最终结果
results_df <- data.frame(
  file_name       = character(),
  median_value    = numeric(),
  Q25             = numeric(),
  Q75             = numeric(),
  weighted_mean   = numeric(),
  weighted_se     = numeric(),         # 新增一列存放加权均值的标准误
  stringsAsFactors = FALSE
)

# 3. 循环处理每个 .tif 文件
for (f in tif_files) {
  
  # 3.1 读取栅格
  r <- raster(f)
  
  # 3.2 将栅格转换为点数据 [x, y, value]
  r_points <- rasterToPoints(r)
  r_df <- as.data.frame(r_points)
  colnames(r_df) <- c("x", "y", "value")
  
  # 3.3 去除 NA 像元
  r_df <- r_df[!is.na(r_df$value), ]
  
  # 如果栅格全部是 NA，这里需要跳过或给出提示
  if (nrow(r_df) == 0) {
    warning(paste("栅格文件仅包含 NA，跳过:", f))
    next
  }
  
  # 3.4 计算 median, Q25, Q75
  med_val <- median(r_df$value)
  q25_val <- quantile(r_df$value, probs = 0.25)
  q75_val <- quantile(r_df$value, probs = 0.75)
  
  # 3.5 计算加权平均及其标准误
  #     假设权重 = cos(latitude_in_degrees)
  r_df$weight <- cos(r_df$y * pi/180)
  
  # 加权平均
  sum_w  <- sum(r_df$weight, na.rm = TRUE)
  wmean_val <- sum(r_df$value * r_df$weight, na.rm = TRUE) / sum_w
  
  # 加权方差 (人口方差公式)
  diff_val <- (r_df$value - wmean_val)
  wvar_val <- sum(r_df$weight * diff_val^2, na.rm = TRUE) / sum_w
  
  # 加权平均值的标准误
  wse_val  <- sqrt(wvar_val / sum_w)
  
  # 3.6 去掉 .tif 后缀
  short_name <- gsub("\\.tif$", "", basename(f))
  
  # 3.7 将结果存入临时行
  temp_row <- data.frame(
    file_name      = short_name,
    median_value   = med_val,
    Q25            = as.numeric(q25_val),
    Q75            = as.numeric(q75_val),
    weighted_mean  = wmean_val,
    weighted_se    = wse_val,
    stringsAsFactors = FALSE
  )
  
  # 3.8 绑定到总结果
  results_df <- rbind(results_df, temp_row)
}

results_df <- results_df %>% 
  separate(file_name, into = c("id1", "id2", "id3","id4","id5","id6","id7"), sep = "_", fill = "right") 

plot_data = results_df %>%
  mutate(id1 = recode(id1,
                      "data1" = "Now_20192023",
                      "data2" = "Now_20102014",
                      "data3" = "Now_19901994",
                      "data4" = "2C_20102014",
                      "data5" = "4C_20102014",
                      "data6" = "2C_19901994",
                      "data7" = "4C_19901994")) %>%
  separate(id1, into = c("Var1", "Var2"), sep = "_", fill = "right")

all = plot_data %>% filter(Var1 %in% "Now")

ggplot(all, aes(x = id5, y = weighted_mean, group = Var2, color = Var2)) +
  geom_line() +    # 连线
  geom_point() +   # 点
  theme_minimal() +
  facet_wrap(~id2)

