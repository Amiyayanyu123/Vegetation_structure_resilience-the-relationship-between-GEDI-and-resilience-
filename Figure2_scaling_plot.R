library(tidyverse)
library(ggpmisc)
library(ggpubr)
##################simple compare Figure 1a,#y>25

setwd("E:\\GEDI_resilience\\sensi_test_scaling")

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
A = ggplot(df_plot, aes(x = sorted_var3, y = center, color = id3, fill = id3)) + 
  geom_point(size = 2, position = position_dodge(0.6)) + 
  geom_errorbar(aes(ymin = lower, ymax = upper),width = 0,  position = position_dodge(0.6)) + 
  facet_wrap(~id1, scales = "free_x") +  # 允许每个小图的 x 轴独立
  labs(x = "Variable", y = "Correlation") + 
  theme_bw() + 
  ylim(-0.6, 0.6) +  # 设置 y 轴范围
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", size = 0.8) +  # 添加 y=0 的红线
  theme(
    axis.text = element_text(face = "plain", color = "black", size = 12),
    axis.title = element_text(size = 12, face = "bold", color = "black"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"  # 隐藏图例
  ) +
  # 添加RColorBrewer调色板
  scale_color_brewer(palette = "Set1") + 
  scale_fill_brewer(palette = "Set1")
####################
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
B = ggplot(df_plot, aes(x = sorted_var3, y = center, color = id3, fill = id3)) + 
  geom_point(size = 2, position = position_dodge(0.6)) + 
  geom_errorbar(aes(ymin = lower, ymax = upper),width = 0,  position = position_dodge(0.6)) + 
  facet_wrap(~id1, scales = "free_x") +  # 允许每个小图的 x 轴独立
  labs(x = "Variable", y = "Correlation") + 
  theme_bw() + 
  ylim(-0.6, 0.6) +  # 设置 y 轴范围
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", size = 0.8) +  # 添加 y=0 的红线
  theme(
    axis.text = element_text(face = "plain", color = "black", size = 12),
    axis.title = element_text(size = 12, face = "bold", color = "black"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"  # 隐藏图例
  ) +
  # 添加RColorBrewer调色板
  scale_color_brewer(palette = "Set1") + 
  scale_fill_brewer(palette = "Set1")



###############################################################
setwd("E:\\GEDI_resilience\\sensi_test_scaling\\R5_R100")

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

# 确保 id3 的 factor levels 顺序与颜色向量顺序对应
df_plot$id3 <- factor(df_plot$id3, levels = c("R5", "R10", "R25", "R50", "R100"))

C <- ggplot(df_plot, aes(x = sorted_var3, y = center, color = id3, fill = id3)) +
  geom_point(size = 2, position = position_dodge(0.6)) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0, position = position_dodge(0.6)) +
  facet_wrap(~id1, scales = "free_x") +
  labs(x = "Variable", y = "Correlation") +
  theme_bw() +
  ylim(-0.6, 0.6) + 
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", size = 0.8) +
  theme(
    axis.text = element_text(face = "plain", color = "black", size = 12),
    axis.title = element_text(size = 12, face = "bold", color = "black"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"
  ) +
  # 手动指定颜色
  scale_color_manual(values = c("#FCC5C0", "#FA9FB5", "#F768A1" ,
                                "#DD3497", "#AE017E")) +
  scale_fill_manual(values = c("#FCC5C0", "#FA9FB5", "#F768A1" ,
                               "#DD3497", "#AE017E"))



###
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
  rename(lower = p25, upper = p75, center = median) %>% 
  mutate(id1 = ifelse(id1 == "Shan", "shan", id1)) 

df_plot = df_plot%>%
  group_by(id1, var3) %>%  # 按 id1 和 var3 分组
  summarise(mean_center = mean(center, na.rm = TRUE), .groups = "drop") %>%  # 计算每组的中心平均值
  arrange(id1, mean_center) %>%  # 按中心值排序
  mutate(sorted_var3 = factor(var3, levels = unique(var3))) %>%  # 为每个分组创建排序后的因子
  select(id1, var3, sorted_var3) %>%
  right_join(df_plot, by = c("id1", "var3"))  # 将排序后的因子合并回原数据

# 确保 id3 的 factor levels 顺序与颜色向量顺序对应
df_plot$id3 <- factor(df_plot$id3, levels = c("R5", "R10", "R25", "R50", "R100"))

D <- ggplot(df_plot, aes(x = sorted_var3, y = center, color = id3, fill = id3)) +
  geom_point(size = 2, position = position_dodge(0.6)) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0, position = position_dodge(0.6)) +
  facet_wrap(~id1, scales = "free_x") +
  labs(x = "Variable", y = "Correlation") +
  theme_bw() +
  ylim(-0.6, 0.6) + 
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", size = 0.8) +
  theme(
    axis.text = element_text(face = "plain", color = "black", size = 12),
    axis.title = element_text(size = 12, face = "bold", color = "black"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"
  ) +
  # 手动指定颜色
  scale_color_manual(values = c("#FCC5C0", "#FA9FB5", "#F768A1" ,
                                "#DD3497", "#AE017E")) +
  scale_fill_manual(values = c("#FCC5C0", "#FA9FB5", "#F768A1" ,
                               "#DD3497", "#AE017E"))


ggpubr::ggarrange(A,B,C,D,ncol = 2,nrow = 2)


















