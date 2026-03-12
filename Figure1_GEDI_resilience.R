library(tidyverse)
library(ggpmisc)
library(ggpubr)
##################simple compare Figure 1a,#y>25

setwd("E:\\GEDI_resilience\\Figure1\\correlation_value")

file_list <- list.files(pattern = "AR1.*\\.csv$", full.names = TRUE)

df_list <- lapply(file_list, function(file) {
  # 读取 CSV，可以根据需要选择 read.csv、read_csv 等方法
  data <- read.csv(file, stringsAsFactors = FALSE)
  
  # 从完整路径中提取文件名，并去掉后缀 .csv
  file_name <- basename(file)         # 提取文件名
  file_name <- sub("\\.csv$", "", file_name)  # 去掉 .csv
  
  # 将文件名赋值给新列 ID
  data$ID <- file_name
  
  return(data)
})

AR1_data <- bind_rows(df_list) %>% separate(ID, into = c("id1", "id2", "id3"), sep = "_", fill = "right") %>% select(-.geo,-system.index)

AR1_data_0 <- AR1_data %>% pivot_longer(cols = -c(id1, id2, id3), names_to = "variable", values_to = "value") %>% 
  separate(variable, into = c("var1", "var2", "var3","var4"), sep = "_", fill = "right")

df_plot <- AR1_data_0 %>%
  filter(var4 %in% c("median", "p25", "p75")) %>%
  pivot_wider(names_from = var4, values_from = value) %>%
  rename(lower = p25, upper = p75, center = median) %>% 
  mutate(id1 = ifelse(id1 == "Shan", "shan", id1)) 

df_plot = df_plot%>%
  group_by(id1, var3) %>%  # 按 id1 和 var3 分组
  summarise(mean_center = mean(center, na.rm = TRUE), .groups = "drop") %>%  # 计算每组的中心平均值
  arrange(id1, mean_center) %>%  # 按中心值排序
  mutate(sorted_var3 = factor(var3, levels = unique(var3))) %>%  # 为每个分组创建排序后的因子
  select(id1, var3, sorted_var3) %>%
  right_join(df_plot, by = c("id1", "var3"))  # 将排序后的因子合并回原数据


# 绘图
A = ggplot(df_plot, aes(x = sorted_var3, y = center, color = id2, fill = id2)) + 
  geom_point(size = 2, position = position_dodge(0.5)) + 
  geom_errorbar(aes(ymin = lower, ymax = upper),width = 0,  position = position_dodge(0.5)) + 
  facet_wrap(~id1, scales = "free_x") +  # 允许每个小图的 x 轴独立
  labs(x = "Variable", y = "Correlation") + 
  theme_bw() + 
  ylim(-0.4, 0.4) +  # 设置 y 轴范围
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", size = 0.8) +  # 添加 y=0 的红线
  theme(
    axis.text = element_text(face = "plain", color = "black", size = 12),
    axis.title = element_text(size = 12, face = "bold", color = "black"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"  # 隐藏图例
  ) +
  scale_color_manual(
    values = c("KNDVI" = "#86C166", "SIF" = "#58B2DC", "LAI" = "#F596AA")  # 自定义颜色，低饱和度
  ) +
  scale_fill_manual(
    values = c("KNDVI" = "#86C166", "SIF" = "#58B2DC", "LAI" = "#F596AA")  # 自定义填充色，低饱和度
  )




###############
setwd("E:\\GEDI_resilience\\Figure1\\correlation_value")

file_list <- list.files(pattern = "Var.*\\.csv$", full.names = TRUE)

df_list <- lapply(file_list, function(file) {
  # 读取 CSV，可以根据需要选择 read.csv、read_csv 等方法
  data <- read.csv(file, stringsAsFactors = FALSE)
  
  # 从完整路径中提取文件名，并去掉后缀 .csv
  file_name <- basename(file)         # 提取文件名
  file_name <- sub("\\.csv$", "", file_name)  # 去掉 .csv
  
  # 将文件名赋值给新列 ID
  data$ID <- file_name
  
  return(data)
})

AR1_data <- bind_rows(df_list) %>% separate(ID, into = c("id1", "id2", "id3"), sep = "_", fill = "right") %>% select(-.geo,-system.index)

AR1_data_0 <- AR1_data %>% pivot_longer(cols = -c(id1, id2, id3), names_to = "variable", values_to = "value") %>% 
  separate(variable, into = c("var1", "var2", "var3","var4"), sep = "_", fill = "right")

df_plot <- AR1_data_0 %>%
  filter(var4 %in% c("median", "p25", "p75")) %>%
  pivot_wider(names_from = var4, values_from = value) %>%
  rename(lower = p25, upper = p75, center = median) 

df_plot = df_plot%>%
  group_by(id1, var3) %>%  # 按 id1 和 var3 分组
  summarise(mean_center = mean(center, na.rm = TRUE), .groups = "drop") %>%  # 计算每组的中心平均值
  arrange(id1, mean_center) %>%  # 按中心值排序
  mutate(sorted_var3 = factor(var3, levels = unique(var3))) %>%  # 为每个分组创建排序后的因子
  select(id1, var3, sorted_var3) %>%
  right_join(df_plot, by = c("id1", "var3"))  # 将排序后的因子合并回原数据


# 绘图
B = ggplot(df_plot, aes(x = sorted_var3, y = center, color = id2, fill = id2)) + 
  geom_point(size = 2, position = position_dodge(0.5)) + 
  geom_errorbar(aes(ymin = lower, ymax = upper),width = 0,  position = position_dodge(0.5)) + 
  facet_wrap(~id1, scales = "free_x") +  # 允许每个小图的 x 轴独立
  labs(x = "Variable", y = "Correlation") + 
  theme_bw() + 
  ylim(-0.4, 0.4) +  # 设置 y 轴范围
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", size = 0.8) +  # 添加 y=0 的红线
  theme(
    axis.text = element_text(face = "plain", color = "black", size = 12),
    axis.title = element_text(size = 12, face = "bold", color = "black"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"  # 隐藏图例
  ) +
  scale_color_manual(
    values = c("KNDVI" = "#86C166", "SIF" = "#58B2DC", "LAI" = "#F596AA")  # 自定义颜色，低饱和度
  ) +
  scale_fill_manual(
    values = c("KNDVI" = "#86C166", "SIF" = "#58B2DC", "LAI" = "#F596AA")  # 自定义填充色，低饱和度
  )

ggpubr::ggarrange(A,B,nrow = 2)


################################# (1) frequency
setwd("E:\\GEDI_resilience\\Figure1\\frequency")

file_list <- list.files(pattern = "AR1.*\\.csv$", full.names = TRUE)

df_list <- lapply(file_list, function(file) {
  # 读取 CSV，可以根据需要选择 read.csv、read_csv 等方法
  data <- read.csv(file, stringsAsFactors = FALSE)
  
  # 从完整路径中提取文件名，并去掉后缀 .csv
  file_name <- basename(file)         # 提取文件名
  file_name <- sub("\\.csv$", "", file_name)  # 去掉 .csv
  
  # 将文件名赋值给新列 ID
  data$ID <- file_name
  
  return(data)
})

AR1_data <- bind_rows(df_list) %>% separate(ID, into = c("id1", "id2", "id3"), sep = "_", fill = "right") %>% select(-.geo,-system.index)

AR_long <- AR1_data %>%
  # 给每一行加一个“行号”，以便后续还能区分来自同一行的记录
  mutate(row_id = row_number()) %>%
  
  # 将所有 class_R_AR1_ 开头的列转为长格式
  pivot_longer(
    cols = starts_with("class_R_AR1_"), 
    names_to = "variable",    # 新列：原列名
    values_to = "raw_values"  # 新列：原花括号字符串
  ) %>%
  
  # 去除最外面的 { }，并用逗号把内容拆开
  mutate(raw_values = gsub("^\\{|\\}$", "", raw_values)) %>%
  separate_rows(raw_values, sep = ",\\s*") %>%  # 用逗号分隔并展开多行
  
  # 再按 "=" 切分成两列，第一列是class(1,2,3,4...)，第二列是值
  separate(raw_values, into = c("class", "value"), sep = "=") %>%
  
  # 将“长格式”再转回“宽格式”，把各个原本的“variable”列重新变成不同列
  pivot_wider(
    names_from = "variable", 
    values_from = "value"
  ) %>%
  
  # 如果不想保留临时的 row_id 列，可以 select(-row_id)
  # 但如果你想看清楚哪个“拆分后行”来自同一原始行，可以保留 row_id
  select(row_id, everything()) %>%
  na.omit()


df_ratio_all <- AR_long %>%
  # 先保留 row_id, id1, id2, id3, class 这几个关键
  select(row_id, id1, id2, id3, class, starts_with("class_R_AR1_")) %>%
  
  # 把所有以 class_R_AR1_ 开头的列 pivot 到同一列
  pivot_longer(
    cols = starts_with("class_R_AR1_"),
    names_to = "indicator",         # 如 "class_R_AR1_agb", "class_R_AR1_cv" ...
    values_to = "pixel_count"
  ) %>%
  mutate(pixel_count = as.numeric(pixel_count)) %>%
  
  # 只保留想要的 class，假设只关心 1,2,3,4
  filter(class %in% c("1", "2", "3", "4")) %>%
  
  group_by(row_id, id1, id2, id3, indicator) %>%
  summarise(
    sum_1 = sum(pixel_count[class == "1"], na.rm = TRUE),
    sum_2 = sum(pixel_count[class == "2"], na.rm = TRUE),
    sum_3 = sum(pixel_count[class == "3"], na.rm = TRUE),
    sum_4 = sum(pixel_count[class == "4"], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    total   = sum_1 + sum_2 + sum_3 + sum_4,
    prop_1  = sum_1 / total,
    prop_2  = sum_2 / total,
    prop_3  = sum_3 / total,
    prop_4  = sum_4 / total,
    prop_positive = (sum_1 + sum_3) / total,
    prop_negative = -(sum_2 + sum_4) / total,
    prop_posSig   = sum_3 / total,
    prop_negSig   = -(sum_4 / total)
  ) %>% select(id1,id2,id3,indicator,prop_positive,prop_negative,prop_posSig,prop_negSig)


data_long <- df_ratio_all %>%
  pivot_longer(cols = c(prop_positive, prop_negative, prop_posSig, prop_negSig), 
               names_to = "Metric", values_to = "Value") %>%
  mutate(id1 = ifelse(id1 == "Shan", "shan", id1)) 

# 绘制条形图
ggplot(data_long) +
  geom_col(data = data_long %>% filter(Metric %in% c("prop_positive","prop_negative")),aes(x = indicator, y = Value,fill = Metric,color = Metric),width = 0.8, position = position_dodge(), fill = NA,color = "black") +
  geom_col(data = data_long %>% filter(Metric %in% c("prop_posSig","prop_negSig")),width = 0.6,aes(x = indicator, y = Value,fill = Metric)) +
  scale_fill_manual(values = c( "#2EA9DF", "#DB4D6D")) +
  theme_bw() + 
  ylim(-0.8,0.8)+
  facet_wrap(~ id2+id1, scales = "free",ncol = 2)+
    theme(
      axis.text = element_text(face = "plain", color = "black", size = 12),
      axis.title = element_text(size = 12, face = "bold", color = "black"),
      axis.text.x = element_text(angle = 45, hjust = 1),
      legend.position = "none" )

#summarise
plot1 = data_long %>% group_by(id1,indicator,Metric) %>% summarise(Value = mean(Value,na.rm = T))

A = ggplot(plot1) +
  geom_col(data = plot1 %>% filter(Metric %in% c("prop_positive","prop_negative")),aes(x = indicator, y = Value,fill = Metric,color = Metric),width = 0.8, position = position_dodge(), fill = NA,color = "black") +
  geom_col(data = plot1 %>% filter(Metric %in% c("prop_posSig","prop_negSig")),width = 0.6,aes(x = indicator, y = Value,fill = Metric)) +
  scale_fill_manual(values = c( "#2EA9DF", "#DB4D6D")) +
  theme_bw() + 
  ylim(-0.8,0.8)+
  facet_wrap(~ id1, scales = "free",ncol = 2)+
  theme(
    axis.text = element_text(face = "plain", color = "black", size = 12),
    axis.title = element_text(size = 12, face = "bold", color = "black"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" )










##############(2) for lambda Var

setwd("E:\\GEDI_resilience\\Figure1\\frequency")

file_list <- list.files(pattern = "Var.*\\.csv$", full.names = TRUE)

df_list <- lapply(file_list, function(file) {
  # 读取 CSV，可以根据需要选择 read.csv、read_csv 等方法
  data <- read.csv(file, stringsAsFactors = FALSE)
  
  # 从完整路径中提取文件名，并去掉后缀 .csv
  file_name <- basename(file)         # 提取文件名
  file_name <- sub("\\.csv$", "", file_name)  # 去掉 .csv
  
  # 将文件名赋值给新列 ID
  data$ID <- file_name
  
  return(data)
})

AR1_data <- bind_rows(df_list) %>% separate(ID, into = c("id1", "id2", "id3"), sep = "_", fill = "right") %>% select(-.geo,-system.index)

AR_long <- AR1_data %>%
  # 给每一行加一个“行号”，以便后续还能区分来自同一行的记录
  mutate(row_id = row_number()) %>%
  
  # 将所有 class_R_AR1_ 开头的列转为长格式
  pivot_longer(
    cols = starts_with("class_R_Var_"), 
    names_to = "variable",    # 新列：原列名
    values_to = "raw_values"  # 新列：原花括号字符串
  ) %>%
  
  # 去除最外面的 { }，并用逗号把内容拆开
  mutate(raw_values = gsub("^\\{|\\}$", "", raw_values)) %>%
  separate_rows(raw_values, sep = ",\\s*") %>%  # 用逗号分隔并展开多行
  
  # 再按 "=" 切分成两列，第一列是class(1,2,3,4...)，第二列是值
  separate(raw_values, into = c("class", "value"), sep = "=") %>%
  
  # 将“长格式”再转回“宽格式”，把各个原本的“variable”列重新变成不同列
  pivot_wider(
    names_from = "variable", 
    values_from = "value"
  ) %>%
  
  # 如果不想保留临时的 row_id 列，可以 select(-row_id)
  # 但如果你想看清楚哪个“拆分后行”来自同一原始行，可以保留 row_id
  select(row_id, everything()) %>%
  na.omit()


df_ratio_all <- AR_long %>%
  # 先保留 row_id, id1, id2, id3, class 这几个关键
  select( id1, id2, id3, class, starts_with("class_R_Var_")) %>%
  
  # 把所有以 class_R_AR1_ 开头的列 pivot 到同一列
  pivot_longer(
    cols = starts_with("class_R_Var_"),
    names_to = "indicator",         # 如 "class_R_AR1_agb", "class_R_AR1_cv" ...
    values_to = "pixel_count"
  ) %>%
  mutate(pixel_count = as.numeric(pixel_count)) %>%
  
  # 只保留想要的 class，假设只关心 1,2,3,4
  filter(class %in% c("1", "2", "3", "4")) %>%
  
  group_by( id1, id2, id3, indicator) %>%
  summarise(
    sum_1 = sum(pixel_count[class == "1"], na.rm = TRUE),
    sum_2 = sum(pixel_count[class == "2"], na.rm = TRUE),
    sum_3 = sum(pixel_count[class == "3"], na.rm = TRUE),
    sum_4 = sum(pixel_count[class == "4"], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    total   = sum_1 + sum_2 + sum_3 + sum_4,
    prop_1  = sum_1 / total,
    prop_2  = sum_2 / total,
    prop_3  = sum_3 / total,
    prop_4  = sum_4 / total,
    prop_positive = (sum_1 + sum_3) / total,
    prop_negative = -(sum_2 + sum_4) / total,
    prop_posSig   = sum_3 / total,
    prop_negSig   = -(sum_4 / total)
  ) %>% select(id1,id2,id3,indicator,prop_positive,prop_negative,prop_posSig,prop_negSig)


data_long <- df_ratio_all %>%
  pivot_longer(cols = c(prop_positive, prop_negative, prop_posSig, prop_negSig), 
               names_to = "Metric", values_to = "Value")

# 绘制条形图
ggplot(data_long) +
  geom_col(data = data_long %>% filter(Metric %in% c("prop_positive","prop_negative")),aes(x = indicator, y = Value,fill = Metric,color = Metric),width = 0.8, position = position_dodge(), fill = NA,color = "black") +
  geom_col(data = data_long %>% filter(Metric %in% c("prop_posSig","prop_negSig")),width = 0.6,aes(x = indicator, y = Value,fill = Metric)) +
  scale_fill_manual(values = c( "#2EA9DF", "#DB4D6D")) +
  theme_bw() + 
  ylim(-0.8,0.8)+
  facet_wrap(~ id2+id1, scales = "free",ncol = 2)+
  theme(
    axis.text = element_text(face = "plain", color = "black", size = 12),
    axis.title = element_text(size = 12, face = "bold", color = "black"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" )


#summarise
plot1 = data_long %>% group_by(id1,indicator,Metric) %>% summarise(Value = mean(Value,na.rm = T))

B = ggplot(plot1) +
  geom_col(data = plot1 %>% filter(Metric %in% c("prop_positive","prop_negative")),aes(x = indicator, y = Value,fill = Metric,color = Metric),width = 0.8, position = position_dodge(), fill = NA,color = "black") +
  geom_col(data = plot1 %>% filter(Metric %in% c("prop_posSig","prop_negSig")),width = 0.6,aes(x = indicator, y = Value,fill = Metric)) +
  scale_fill_manual(values = c( "#2EA9DF", "#DB4D6D")) +
  theme_bw() + 
  ylim(-0.8,0.8)+
  facet_wrap(~ id1, scales = "free",ncol = 2)+
  theme(
    axis.text = element_text(face = "plain", color = "black", size = 12),
    axis.title = element_text(size = 12, face = "bold", color = "black"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" )

ggpubr::ggarrange(A,B,ncol = 2)


###################################for the resilience trend (the relationship between resilience trend and GEDI)

setwd("E:\\GEDI_resilience\\Resilience_trend_GEDI")

file_list <- list.files(pattern = "AR1.*\\.csv$", full.names = TRUE)

df_list <- lapply(file_list, function(file) {
  # 读取 CSV，可以根据需要选择 read.csv、read_csv 等方法
  data <- read.csv(file, stringsAsFactors = FALSE)
  
  # 从完整路径中提取文件名，并去掉后缀 .csv
  file_name <- basename(file)         # 提取文件名
  file_name <- sub("\\.csv$", "", file_name)  # 去掉 .csv
  
  # 将文件名赋值给新列 ID
  data$ID <- file_name
  
  return(data)
})

AR1_data <- bind_rows(df_list) %>% separate(ID, into = c("id1", "id2", "id3"), sep = "_", fill = "right") %>% select(-.geo,-system.index)

AR_long <- AR1_data %>%
  # 给每一行加一个“行号”，以便后续还能区分来自同一行的记录
  mutate(row_id = row_number()) %>%
  
  # 将所有 class_R_AR1_ 开头的列转为长格式
  pivot_longer(
    cols = starts_with("class_R_AR1_"), 
    names_to = "variable",    # 新列：原列名
    values_to = "raw_values"  # 新列：原花括号字符串
  ) %>%
  
  # 去除最外面的 { }，并用逗号把内容拆开
  mutate(raw_values = gsub("^\\{|\\}$", "", raw_values)) %>%
  separate_rows(raw_values, sep = ",\\s*") %>%  # 用逗号分隔并展开多行
  
  # 再按 "=" 切分成两列，第一列是class(1,2,3,4...)，第二列是值
  separate(raw_values, into = c("class", "value"), sep = "=") %>%
  
  # 将“长格式”再转回“宽格式”，把各个原本的“variable”列重新变成不同列
  pivot_wider(
    names_from = "variable", 
    values_from = "value"
  ) %>%
  
  # 如果不想保留临时的 row_id 列，可以 select(-row_id)
  # 但如果你想看清楚哪个“拆分后行”来自同一原始行，可以保留 row_id
  select(row_id, everything()) %>%
  na.omit()


df_ratio_all <- AR_long %>%
  # 先保留 row_id, id1, id2, id3, class 这几个关键
  select(row_id, id1, id2, id3, class, starts_with("class_R_AR1_")) %>%
  
  # 把所有以 class_R_AR1_ 开头的列 pivot 到同一列
  pivot_longer(
    cols = starts_with("class_R_AR1_"),
    names_to = "indicator",         # 如 "class_R_AR1_agb", "class_R_AR1_cv" ...
    values_to = "pixel_count"
  ) %>%
  mutate(pixel_count = as.numeric(pixel_count)) %>%
  
  # 只保留想要的 class，假设只关心 1,2,3,4
  filter(class %in% c("1", "2", "3", "4")) %>%
  
  group_by(row_id, id1, id2, id3, indicator) %>%
  summarise(
    sum_1 = sum(pixel_count[class == "1"], na.rm = TRUE),
    sum_2 = sum(pixel_count[class == "2"], na.rm = TRUE),
    sum_3 = sum(pixel_count[class == "3"], na.rm = TRUE),
    sum_4 = sum(pixel_count[class == "4"], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    total   = sum_1 + sum_2 + sum_3 + sum_4,
    prop_1  = sum_1 / total,
    prop_2  = sum_2 / total,
    prop_3  = sum_3 / total,
    prop_4  = sum_4 / total,
    prop_positive = (sum_1 + sum_3) / total,
    prop_negative = -(sum_2 + sum_4) / total,
    prop_posSig   = sum_3 / total,
    prop_negSig   = -(sum_4 / total)
  ) %>% select(id1,id2,id3,indicator,prop_positive,prop_negative,prop_posSig,prop_negSig)


data_long <- df_ratio_all %>%
  pivot_longer(cols = c(prop_positive, prop_negative, prop_posSig, prop_negSig), 
               names_to = "Metric", values_to = "Value") %>%
  mutate(id1 = ifelse(id1 == "Shan", "shan", id1)) 

#summarise
plot1 = data_long %>% group_by(id1,indicator,Metric) %>% summarise(Value = mean(Value,na.rm = T))

C = ggplot(plot1) +
  geom_col(data = plot1 %>% filter(Metric %in% c("prop_positive","prop_negative")),aes(x = indicator, y = Value,fill = Metric,color = Metric),width = 0.8, position = position_dodge(), fill = NA,color = "black") +
  geom_col(data = plot1 %>% filter(Metric %in% c("prop_posSig","prop_negSig")),width = 0.6,aes(x = indicator, y = Value,fill = Metric)) +
  scale_fill_manual(values = c( "#2EA9DF", "#DB4D6D")) +
  theme_bw() + 
  ylim(-0.8,0.8)+
  facet_wrap(~ id1, scales = "free",ncol = 2)+
  theme(
    axis.text = element_text(face = "plain", color = "black", size = 12),
    axis.title = element_text(size = 12, face = "bold", color = "black"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" )

###############################
setwd("E:\\GEDI_resilience\\Resilience_trend_GEDI")

file_list <- list.files(pattern = "Var.*\\.csv$", full.names = TRUE)

df_list <- lapply(file_list, function(file) {
  # 读取 CSV，可以根据需要选择 read.csv、read_csv 等方法
  data <- read.csv(file, stringsAsFactors = FALSE)
  
  # 从完整路径中提取文件名，并去掉后缀 .csv
  file_name <- basename(file)         # 提取文件名
  file_name <- sub("\\.csv$", "", file_name)  # 去掉 .csv
  
  # 将文件名赋值给新列 ID
  data$ID <- file_name
  
  return(data)
})

AR1_data <- bind_rows(df_list) %>% separate(ID, into = c("id1", "id2", "id3"), sep = "_", fill = "right") %>% select(-.geo,-system.index)

AR_long <- AR1_data %>%
  # 给每一行加一个“行号”，以便后续还能区分来自同一行的记录
  mutate(row_id = row_number()) %>%
  
  # 将所有 class_R_AR1_ 开头的列转为长格式
  pivot_longer(
    cols = starts_with("class_R_Var_"), 
    names_to = "variable",    # 新列：原列名
    values_to = "raw_values"  # 新列：原花括号字符串
  ) %>%
  
  # 去除最外面的 { }，并用逗号把内容拆开
  mutate(raw_values = gsub("^\\{|\\}$", "", raw_values)) %>%
  separate_rows(raw_values, sep = ",\\s*") %>%  # 用逗号分隔并展开多行
  
  # 再按 "=" 切分成两列，第一列是class(1,2,3,4...)，第二列是值
  separate(raw_values, into = c("class", "value"), sep = "=") %>%
  
  # 将“长格式”再转回“宽格式”，把各个原本的“variable”列重新变成不同列
  pivot_wider(
    names_from = "variable", 
    values_from = "value"
  ) %>%
  
  # 如果不想保留临时的 row_id 列，可以 select(-row_id)
  # 但如果你想看清楚哪个“拆分后行”来自同一原始行，可以保留 row_id
  select(row_id, everything()) %>%
  na.omit()


df_ratio_all <- AR_long %>%
  # 先保留 row_id, id1, id2, id3, class 这几个关键
  select(row_id, id1, id2, id3, class, starts_with("class_R_Var_")) %>%
  
  # 把所有以 class_R_AR1_ 开头的列 pivot 到同一列
  pivot_longer(
    cols = starts_with("class_R_Var_"),
    names_to = "indicator",         # 如 "class_R_AR1_agb", "class_R_AR1_cv" ...
    values_to = "pixel_count"
  ) %>%
  mutate(pixel_count = as.numeric(pixel_count)) %>%
  
  # 只保留想要的 class，假设只关心 1,2,3,4
  filter(class %in% c("1", "2", "3", "4")) %>%
  
  group_by(row_id, id1, id2, id3, indicator) %>%
  summarise(
    sum_1 = sum(pixel_count[class == "1"], na.rm = TRUE),
    sum_2 = sum(pixel_count[class == "2"], na.rm = TRUE),
    sum_3 = sum(pixel_count[class == "3"], na.rm = TRUE),
    sum_4 = sum(pixel_count[class == "4"], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    total   = sum_1 + sum_2 + sum_3 + sum_4,
    prop_1  = sum_1 / total,
    prop_2  = sum_2 / total,
    prop_3  = sum_3 / total,
    prop_4  = sum_4 / total,
    prop_positive = (sum_1 + sum_3) / total,
    prop_negative = -(sum_2 + sum_4) / total,
    prop_posSig   = sum_3 / total,
    prop_negSig   = -(sum_4 / total)
  ) %>% select(id1,id2,id3,indicator,prop_positive,prop_negative,prop_posSig,prop_negSig)


data_long <- df_ratio_all %>%
  pivot_longer(cols = c(prop_positive, prop_negative, prop_posSig, prop_negSig), 
               names_to = "Metric", values_to = "Value") %>%
  mutate(id1 = ifelse(id1 == "Shan", "shan", id1)) 

#summarise
plot1 = data_long %>% group_by(id1,indicator,Metric) %>% summarise(Value = mean(Value,na.rm = T))

D = ggplot(plot1) +
  geom_col(data = plot1 %>% filter(Metric %in% c("prop_positive","prop_negative")),aes(x = indicator, y = Value,fill = Metric,color = Metric),width = 0.8, position = position_dodge(), fill = NA,color = "black") +
  geom_col(data = plot1 %>% filter(Metric %in% c("prop_posSig","prop_negSig")),width = 0.6,aes(x = indicator, y = Value,fill = Metric)) +
  scale_fill_manual(values = c( "#2EA9DF", "#DB4D6D")) +
  theme_bw() + 
  ylim(-0.8,0.8)+
  facet_wrap(~ id1, scales = "free",ncol = 2)+
  theme(
    axis.text = element_text(face = "plain", color = "black", size = 12),
    axis.title = element_text(size = 12, face = "bold", color = "black"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none" )

ggpubr::ggarrange(C,D,ncol = 2)



##################for the linear fit
setwd("E:\\GEDI_resilience\\Figure1\\linear_fit")

file_list <- list.files(pattern = "AR1.*\\.csv$", full.names = TRUE)

df_list <- lapply(file_list, function(file) {
  # 读取 CSV，可以根据需要选择 read.csv、read_csv 等方法
  data <- read.csv(file, stringsAsFactors = FALSE)
  
  # 从完整路径中提取文件名，并去掉后缀 .csv
  file_name <- basename(file)         # 提取文件名
  file_name <- sub("\\.csv$", "", file_name)  # 去掉 .csv
  
  # 将文件名赋值给新列 ID
  data$ID <- file_name
  
  return(data)
})

AR1_data <- bind_rows(df_list) %>% separate(ID, into = c("id1", "id2", "id3"), sep = "_", fill = "right") %>% select(-.geo,-system.index)

AR1_data_0 <- AR1_data %>% pivot_longer(cols = -c(id1, id2, id3), names_to = "variable", values_to = "value") %>% 
  separate(variable, into = c("var1", "var2", "var3","var4"), sep = "_", fill = "right")

AR1_plot <- AR1_data_0 %>%
  filter(var4 %in% c("median", "p25", "p75")) %>%
  pivot_wider(names_from = var4, values_from = value) %>%
  rename(lower = p25, upper = p75, center = median) %>% 
  mutate(id1 = ifelse(id1 == "Shan", "shan", id1)) 

file_list <- list.files(pattern = "Var.*\\.csv$", full.names = TRUE)

df_list <- lapply(file_list, function(file) {
  # 读取 CSV，可以根据需要选择 read.csv、read_csv 等方法
  data <- read.csv(file, stringsAsFactors = FALSE)
  
  # 从完整路径中提取文件名，并去掉后缀 .csv
  file_name <- basename(file)         # 提取文件名
  file_name <- sub("\\.csv$", "", file_name)  # 去掉 .csv
  
  # 将文件名赋值给新列 ID
  data$ID <- file_name
  
  return(data)
})

AR1_data <- bind_rows(df_list) %>% separate(ID, into = c("id1", "id2", "id3"), sep = "_", fill = "right") %>% select(-.geo,-system.index)

AR1_data_0 <- AR1_data %>% pivot_longer(cols = -c(id1, id2, id3), names_to = "variable", values_to = "value") %>% 
  separate(variable, into = c("var1", "var2", "var3","var4"), sep = "_", fill = "right")

Var_plot <- AR1_data_0 %>%
  filter(var4 %in% c("median", "p25", "p75")) %>%
  pivot_wider(names_from = var4, values_from = value) %>%
  rename(lower = p25, upper = p75, center = median) 

all = rbind(AR1_plot,Var_plot)%>%
  mutate(
    id1 = replace(id1, id1 == "mean", "Forest structure"),
    id1 = replace(id1, id1 == "shan", "Shan_forest structure")
  )

# 绘图
ggplot(all, aes(x = var3, y = center, color = id2, fill = id2,shape = id3)) + 
  geom_point(size = 2, position = position_dodge(0.5)) + 
  facet_wrap(~var3+id1, scales = "free",nrow = 4) +  # 允许每个小图的 x 轴独立
  labs(x = "Variable", y = "Sensitivity") + 
  theme_bw() + 
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", size = 0.8) +  # 添加 y=0 的红线
  theme(
    axis.text = element_text(face = "plain", color = "black", size = 12),
    axis.title = element_text(size = 12, face = "bold", color = "black"),
    axis.text.x = element_text(angle = 0, hjust = 1),
    legend.position = "bottom"  # 隐藏图例
  ) 













