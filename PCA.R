# 多元统计分析作业：葡萄酒数据主成分分析(PCA)

# ==============================================================================
# 阶段1：数据加载与预处理
# ==============================================================================

# 1.1 加载必要的R包
library(ggplot2)
library(corrplot)
library(plotly)
library(factoextra)
library(dplyr)
library(tidyr)
library(tibble)

# 1.2 读取数据
data_path <- "d:/Working-documents/Assignment-Collection/多元统计分析/Homework-Week6/Wine.csv"
wine_data <- read.csv(data_path, stringsAsFactors = TRUE)

# 1.3 分离自变量和因变量
# 自变量：13个特征
X <- wine_data[, 1:13]
# 因变量：Customer_Segment（注意：数据文件中是大写S）
y <- wine_data$Customer_Segment

# 1.4 数据基本信息
cat("\n=== 阶段1：数据基本信息 ===\n")
cat("数据行数：", nrow(wine_data), "\n")
cat("数据列数：", ncol(wine_data), "\n")
cat("自变量特征数：", ncol(X), "\n")
cat("因变量类别数：", length(unique(y)), "\n")
cat("因变量分布：\n")
print(table(y))

# ==============================================================================
# 阶段2：数据分布和相关性可视化
# ==============================================================================

cat("\n=== 阶段2：数据分布和相关性可视化 ===\n")

# 2.1 因变量(Custom_Segment)分布
cat("\n2.1 因变量分布可视化...\n")
y_df <- data.frame(Custom_Segment = as.factor(y))
p_y_dist <- ggplot(y_df, aes(x = Custom_Segment, fill = Custom_Segment)) +
  geom_bar() +
  labs(title = "葡萄酒分类分布", x = "Custom_Segment", y = "样本数量") +
  theme_minimal()
ggsave("因变量分布.png", p_y_dist, width = 8, height = 6, dpi = 300)
print(p_y_dist)

# 2.2 自变量分布箱线图
cat("\n2.2 自变量箱线图可视化...\n")
# 数据转长格式用于绘图
X_long <- X %>%
  mutate(index = 1:n()) %>%
  pivot_longer(cols = -index, names_to = "feature", values_to = "value")

p_boxplot <- ggplot(X_long, aes(x = feature, y = value, fill = feature)) +
  geom_boxplot(show.legend = FALSE) +
  labs(title = "13个特征的箱线图", x = "特征", y = "数值") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave("自变量箱线图.png", p_boxplot, width = 12, height = 8, dpi = 300)
print(p_boxplot)

# 2.3 自变量相关性热图
cat("\n2.3 自变量相关性热图可视化...\n")
# 计算相关系数矩阵
cor_matrix <- cor(X)

# 使用ggplot2绘制更清晰的相关性热图
# 将相关系数矩阵转换为长格式
cor_long <- cor_matrix %>%
  as.data.frame() %>%
  rownames_to_column(var = "Var1") %>%
  pivot_longer(cols = -Var1, names_to = "Var2", values_to = "Correlation")

# 绘制相关性热图
p_corr <- ggplot(cor_long, aes(x = Var1, y = Var2, fill = Correlation)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(Correlation, 2)), color = "black", size = 3) +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white", 
                       midpoint = 0, limit = c(-1, 1), 
                       name = "Correlation") +
  labs(title = "Correlation Matrix of 13 Features") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
        axis.text.y = element_text(size = 10),
        panel.grid.major = element_blank(),
        panel.border = element_blank(),
        panel.background = element_blank(),
        plot.title = element_text(hjust = 0.5, size = 14)) +
  coord_fixed()

# 保存热图
# 使用ggsave保存，效果更好
ggsave("相关性热图.png", p_corr, width = 12, height = 10, dpi = 300)

# 同时绘制一个简化版的corrplot热图（备用）
png("相关性热图_corrplot.png", width = 1200, height = 1000, res = 300)
corrplot(cor_matrix, method = "color", type = "upper",
         tl.srt = 45,
         title = "Correlation Matrix",
         mar = c(0, 0, 1, 0),
         addCoef.col = "black",
         number.cex = 0.6,
         tl.cex = 0.8)
dev.off()

# 打印相关系数矩阵的部分结果
cat("相关系数矩阵（前5x5）：\n")
print(round(cor_matrix[1:5, 1:5], 2))

cat("相关性热图已生成，使用ggplot2绘制，效果更清晰\n")

# ==============================================================================
# 阶段3：主成分分析(PCA)
# ==============================================================================

cat("\n=== 阶段3：主成分分析(PCA) ===\n")

# 3.1 执行主成分分析
# 使用prcomp函数，基于相关系数矩阵（scale = TRUE）
pca_result <- prcomp(X, scale = TRUE)

# 3.2 输出样本相关系数矩阵
cat("\n3.1 样本相关系数矩阵：\n")
print(round(cor_matrix, 3))

# 3.3 计算各主成分的贡献率和累计贡献率
cat("\n3.2 各主成分的贡献率及累计贡献率：\n")
# 获取特征值
 eigenvalues <- pca_result$sdev^2
# 计算贡献率
 contribution_rate <- eigenvalues / sum(eigenvalues) * 100
# 计算累计贡献率
 cumulative_contribution <- cumsum(contribution_rate)

# 构建结果表格
pca_table <- data.frame(
  主成分 = paste0("PC", 1:length(eigenvalues)),
  特征值 = round(eigenvalues, 4),
  贡献率 = round(contribution_rate, 4),
  累计贡献率 = round(cumulative_contribution, 4)
)
print(pca_table)

# 3.4 前3个主成分的累计贡献率
cat("\n3.3 前3个主成分的累计贡献率：", round(cumulative_contribution[3], 2), "%\n")

# 3.5 绘制各主成分解释的方差
cat("\n3.4 各主成分解释的方差...\n")
p_var <- fviz_eig(pca_result, addlabels = TRUE, ylim = c(0, 50),
                  main = "各主成分解释的方差")
ggsave("主成分方差图.png", p_var, width = 10, height = 8, dpi = 300)
print(p_var)

# 3.6 绘制碎石图（折线图）
cat("\n3.5 碎石图（折线图）...\n")
# 使用ggplot2手动绘制折线式碎石图
scree_data <- data.frame(
  主成分 = 1:length(eigenvalues),
  特征值 = eigenvalues
)

p_scree <- ggplot(scree_data, aes(x = 主成分, y = 特征值)) +
  geom_line(color = "blue", size = 1.2) +
  geom_point(color = "red", size = 3) +
  geom_text(aes(label = round(特征值, 2)), vjust = -1, hjust = 0.5, size = 3) +
  labs(title = "PCA碎石图", x = "主成分", y = "特征值") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank())

ggsave("碎石图.png", p_scree, width = 10, height = 8, dpi = 300)
print(p_scree)

# ==============================================================================
# 阶段4：主成分意义解释
# ==============================================================================

cat("\n=== 阶段4：主成分意义解释 ===\n")

# 4.1 输出前3个主成分的载荷
cat("\n4.1 前3个主成分的载荷矩阵：\n")
loadings <- pca_result$rotation
loadings_3 <- loadings[, 1:3]
colnames(loadings_3) <- c("PC1", "PC2", "PC3")
print(round(loadings_3, 4))

# 4.2 生成主成分表达式
cat("\n4.2 主成分表达式：\n")
# 提取变量名
var_names <- colnames(X)

# 生成PC1表达式
pc1_expr <- "PC1 = "
for (i in 1:length(var_names)) {
  coeff <- loadings[i, 1]
  if (i == 1) {
    pc1_expr <- paste0(pc1_expr, round(coeff, 4), "*", var_names[i])
  } else {
    if (coeff >= 0) {
      pc1_expr <- paste0(pc1_expr, " + ", round(coeff, 4), "*", var_names[i])
    } else {
      pc1_expr <- paste0(pc1_expr, " - ", abs(round(coeff, 4)), "*", var_names[i])
    }
  }
}
cat(pc1_expr, "\n\n")

# 生成PC2表达式
pc2_expr <- "PC2 = "
for (i in 1:length(var_names)) {
  coeff <- loadings[i, 2]
  if (i == 1) {
    pc2_expr <- paste0(pc2_expr, round(coeff, 4), "*", var_names[i])
  } else {
    if (coeff >= 0) {
      pc2_expr <- paste0(pc2_expr, " + ", round(coeff, 4), "*", var_names[i])
    } else {
      pc2_expr <- paste0(pc2_expr, " - ", abs(round(coeff, 4)), "*", var_names[i])
    }
  }
}
cat(pc2_expr, "\n\n")

# 生成PC3表达式
pc3_expr <- "PC3 = "
for (i in 1:length(var_names)) {
  coeff <- loadings[i, 3]
  if (i == 1) {
    pc3_expr <- paste0(pc3_expr, round(coeff, 4), "*", var_names[i])
  } else {
    if (coeff >= 0) {
      pc3_expr <- paste0(pc3_expr, " + ", round(coeff, 4), "*", var_names[i])
    } else {
      pc3_expr <- paste0(pc3_expr, " - ", abs(round(coeff, 4)), "*", var_names[i])
    }
  }
}
cat(pc3_expr, "\n\n")

# 4.3 前三个主成分的意义解释
cat("\n4.3 前三个主成分的意义解释：\n")

# PC1意义解释
cat("PC1的意义：\n")
cat("- PC1解释了原始变量约", round(contribution_rate[1], 1), "%的方差\n")
cat("- 主要载荷（绝对值>0.3）：")
pc1_high_loadings <- var_names[abs(loadings[, 1]) > 0.3]
pc1_high_coeff <- round(loadings[abs(loadings[, 1]) > 0.3, 1], 3)
for (i in 1:length(pc1_high_loadings)) {
  if (i == 1) {
    cat(pc1_high_loadings[i], "(", pc1_high_coeff[i], ")")
  } else {
    cat(", ", pc1_high_loadings[i], "(", pc1_high_coeff[i], ")")
  }
}
# PC2意义解释
cat("\nPC2的意义：\n")
cat("- PC2解释了原始变量约", round(contribution_rate[2], 1), "%的方差\n")
cat("- 主要载荷（绝对值>0.3）：")
pc2_high_loadings <- var_names[abs(loadings[, 2]) > 0.3]
pc2_high_coeff <- round(loadings[abs(loadings[, 2]) > 0.3, 2], 3)
for (i in 1:length(pc2_high_loadings)) {
  if (i == 1) {
    cat(pc2_high_loadings[i], "(", pc2_high_coeff[i], ")")
  } else {
    cat(", ", pc2_high_loadings[i], "(", pc2_high_coeff[i], ")")
  }
}
# PC3意义解释
cat("\nPC3的意义：\n")
cat("- PC3解释了原始变量约", round(contribution_rate[3], 1), "%的方差\n")
cat("- 主要载荷（绝对值>0.3）：")
pc3_high_loadings <- var_names[abs(loadings[, 3]) > 0.3]
pc3_high_coeff <- round(loadings[abs(loadings[, 3]) > 0.3, 3], 3)
for (i in 1:length(pc3_high_loadings)) {
  if (i == 1) {
    cat(pc3_high_loadings[i], "(", pc3_high_coeff[i], ")")
  } else {
    cat(", ", pc3_high_loadings[i], "(", pc3_high_coeff[i], ")")
  }
}
# ==============================================================================
# 阶段5：基于主成分绘制三维散点图
# ==============================================================================

cat("\n=== 阶段5：三维散点图绘制 ===\n")

# 5.1 计算主成分得分
pc_scores <- pca_result$x

# 5.2 提取前3个主成分得分
pc_3_scores <- pc_scores[, 1:3]

# 5.3 绘制三维散点图
# 使用rgl包直接绘制并保存为PNG文件
cat("\n5.1 绘制三维散点图...\n")

# 加载rgl包
library(rgl)

# 创建数据框
plot_data <- data.frame(
  PC1 = pc_3_scores[, 1],
  PC2 = pc_3_scores[, 2],
  PC3 = pc_3_scores[, 3],
  Segment = factor(y)
)

# 设置颜色映射
colors <- c("red", "green", "blue")
point_colors <- colors[as.numeric(plot_data$Segment)]

# 绘制三维散点图
# 设置窗口大小
options(rgl.printRglwidget = FALSE)
open3d(windowRect = c(0, 0, 700, 700))  # 设置窗口大小为1000x800
plot3d(plot_data$PC1, plot_data$PC2, plot_data$PC3,
       col = point_colors,
       size = 5,
       xlab = "PC1",
       ylab = "PC2",
       zlab = "PC3",
       main = "3D Scatter Plot of First 3 PCs")

# 添加图例
legend3d("topright", 
         legend = levels(plot_data$Segment),
         col = colors,
         pch = 16,
         cex = 1)

# 保存为PNG文件
rgl.snapshot("3D_Scatter_Plot.png", fmt = "png")
cat("3D scatter plot saved as PNG file\n")

# 关闭3D设备
rgl.close()

cat("\n=== 主成分分析完成 ===\n")
cat("所有结果已保存到当前目录\n")
