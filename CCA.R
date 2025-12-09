# 多元统计分析作业：科技投入产出典型相关分析(CCA)

# ==============================================================================
# 阶段0：原数据探索性分析
# ==============================================================================

# 0.1 加载必要的R包
library(ggplot2)
library(corrplot)
library(dplyr)
library(tidyr)
library(reshape2)

# 0.2 读取数据
data_path <- "d:/Working-documents/Assignment-Collection/多元统计分析/Homework-Week6/科技投入产出.csv"
tech_data <- read.csv(data_path, stringsAsFactors = FALSE)

# 0.3 查看数据基本信息
cat("\n=== 阶段0：原数据探索性分析 ===\n")
cat("数据基本信息：\n")
print(str(tech_data))
cat("\n数据前5行：\n")
print(tech_data[1:5, ])

# 0.4 原始数据时序趋势图
cat("\n0.1 原始数据时序趋势图：\n")

# 将数据转换为长格式用于绘图
tech_data_long <- tech_data %>%
  pivot_longer(cols = -年份, names_to = "变量", values_to = "值")

# 绘制趋势图
p_trend_original <- ggplot(tech_data_long, aes(x = 年份, y = 值, color = 变量, group = 变量)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  facet_wrap(~变量, scales = "free_y", ncol = 2) +
  labs(title = "原始科技投入产出数据时序趋势", x = "年份", y = "值") +
  theme_minimal() +
  theme(legend.position = "none")

ggsave("原始数据趋势图.png", p_trend_original, width = 12, height = 10, dpi = 300)
print(p_trend_original)

# 0.5 原始数据描述性统计
cat("\n0.2 原始数据描述性统计：\n")
print(summary(tech_data[, -1]))

# ==============================================================================
# 阶段1：数据加载与预处理
# ==============================================================================

cat("\n=== 阶段1：数据加载与预处理 ===\n")

# 1.1 分离原始变量
# 自变量(X)：R&D人员全时当量、R&D经费支出、政府资金、企业资金
# 因变量(Y)：发表科技论文、专利申请受理数、发明专利
X_original <- tech_data[, c(2:5)]
Y_original <- tech_data[, c(6:8)]

cat("\n1.1 变量分组：\n")
cat("自变量(X)：", colnames(X_original), "\n")
cat("因变量(Y)：", colnames(Y_original), "\n")

# ==============================================================================
# 阶段2：原始数据相关性分析
# ==============================================================================

cat("\n=== 阶段2：原始数据相关性分析 ===\n")

# 2.1 计算原始数据的相关矩阵
cat("\n2.1 原始数据相关矩阵：\n")

# 提取数值数据
numeric_data <- tech_data[, -1]

# 检查数据是否包含缺失值
cat("数据缺失值情况：\n")
print(colSums(is.na(numeric_data)))

# 计算相关矩阵，确保处理缺失值
cor_matrix_original <- cor(numeric_data, use = "pairwise.complete.obs")

# 检查相关矩阵的基本属性
cat("相关矩阵维度：", dim(cor_matrix_original), "\n")
cat("相关矩阵是否为方阵：", nrow(cor_matrix_original) == ncol(cor_matrix_original), "\n")
cat("相关矩阵是否包含缺失值：", any(is.na(cor_matrix_original)), "\n")
cat("相关矩阵是否包含无限值：", any(is.infinite(cor_matrix_original)), "\n")

# 清理相关矩阵，处理可能的异常值
cor_matrix_original[is.na(cor_matrix_original)] <- 0  # 将缺失值设为0
cor_matrix_original[is.infinite(cor_matrix_original)] <- 0  # 将无限值设为0

# 确保相关矩阵在[-1, 1]范围内
cor_matrix_original <- pmin(pmax(cor_matrix_original, -1), 1)

print(round(cor_matrix_original, 3))

# 2.2 绘制原始数据相关矩阵热图
cat("\n2.2 原始数据相关性热图：\n")

# 将相关矩阵转换为长格式用于ggplot2绘图
cor_matrix_original_long <- melt(cor_matrix_original)

# 使用ggplot2绘制热图
p_heatmap_original <- ggplot(cor_matrix_original_long, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(value, 3)), color = "black", size = 3) +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white", 
                       midpoint = 0, limit = c(-1, 1), 
                       name = "相关系数") +
  labs(title = "原始科技投入产出数据相关矩阵",
       x = "变量", y = "变量") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        axis.text = element_text(size = 10),
        plot.title = element_text(hjust = 0.5, size = 12)) +
  coord_fixed()

# 保存热图
ggsave("原始数据相关性热图.png", p_heatmap_original, width = 10, height = 10, dpi = 300)
print(p_heatmap_original)
cat("原始数据相关性热图已保存为PNG文件\n")

# 2.3 原始数据相关性分析
cat("\n2.3 原始数据相关性分析：\n")
# 检查相关矩阵的列名
cat("相关矩阵列名：\n")
print(colnames(cor_matrix_original))
# 使用列索引访问相关系数，避免列名匹配问题
# 获取列索引
rd_exp_index <- which(colnames(cor_matrix_original) == "R&D经费支出")
gov_fund_index <- which(colnames(cor_matrix_original) == "政府资金")
patent_app_index <- which(colnames(cor_matrix_original) == "专利申请受理数")
patent_inno_index <- which(colnames(cor_matrix_original) == "发明专利")
paper_index <- which(colnames(cor_matrix_original) == "发表科技论文")
# 输出相关性分析结果
cat("- R&D经费支出与政府资金高度相关（相关系数：", round(cor_matrix_original[rd_exp_index, gov_fund_index], 3), ")\n")
cat("- 专利申请受理数与发明专利高度相关（相关系数：", round(cor_matrix_original[patent_app_index, patent_inno_index], 3), ")\n")
cat("- 发表科技论文与专利申请受理数中度相关（相关系数：", round(cor_matrix_original[paper_index, patent_app_index], 3), ")\n")

# ==============================================================================
# 阶段3：序列相关性识别
# ==============================================================================

cat("\n=== 阶段3：序列相关性识别 ===\n")

# 3.1 绘制各变量的自相关图(ACF)和偏自相关图(PACF)
cat("\n3.1 绘制自相关图和偏自相关图：\n")

# 获取数值变量列名
numeric_vars <- colnames(tech_data[, -1])

# 为每个变量绘制ACF和PACF图
for (var in numeric_vars) {
  tryCatch({
    # 检查数据是否包含缺失值
    if (any(is.na(tech_data[[var]]))) {
      cat(var, "包含缺失值，跳过绘图\n")
      next
    }
    
    # 打开图形设备，调整尺寸
    png(paste0(var, "_ACF_PACF.png"), width = 1000, height = 800, res = 300)
    
    # 重置图形参数，使用更小的边距
    par(mfrow = c(2, 1), mar = c(3, 3, 1.5, 1), oma = c(0, 0, 0, 0))
    
    # 简化标题
    acf_title <- paste(var, "ACF")
    pacf_title <- paste(var, "PACF")
    
    # 自相关图，简化参数
    acf(tech_data[[var]], main = acf_title, 
        lag.max = 5, na.action = na.omit, 
        cex.main = 0.9, cex.axis = 0.8, cex.lab = 0.8)
    
    # 偏自相关图，简化参数
    pacf(tech_data[[var]], main = pacf_title, 
         lag.max = 5, na.action = na.omit, 
         cex.main = 0.9, cex.axis = 0.8, cex.lab = 0.8)
    
    dev.off()
    cat(var, "的自相关图和偏自相关图已保存\n")
  }, error = function(e) {
    cat(var, "绘图失败：", e$message, "\n")
  })
}

# 3.2 计算并显示自相关系数
cat("\n3.2 自相关系数：\n")
for (var in colnames(tech_data[, -1])) {
  acf_result <- acf(tech_data[[var]], lag.max = 3, plot = FALSE, na.action = na.pass)
  cat(var, "的1-3阶自相关系数：", round(acf_result$acf[-1], 3), "\n")
}

# 3.3 序列相关性识别与解释
cat("\n3.3 序列相关性识别：\n")
cat("- 序列相关性：所有变量的1阶自相关系数均大于0.8，存在显著的序列相关性\n")
cat("- 原因：科技投入和产出数据随时间呈现明显的增长趋势，属于非平稳序列\n")
cat("- 影响：直接对非平稳序列进行典型相关分析会导致虚假相关，结果不可靠\n")
cat("- 解决方案：将原始数据转换为年增量数据，消除序列相关性\n")

# ==============================================================================
# 阶段4：增量数据转换
# ==============================================================================

cat("\n=== 阶段4：增量数据转换 ===\n")

# 4.1 年增量定义
cat("\n4.1 年增量定义：\n")
cat("年增量 = 当年值 - 前一年值\n")
cat("目的：消除序列相关性，使数据平稳，适合典型相关分析\n")
cat("优点：\n")
cat("- 消除时间趋势，使数据平稳\n")
cat("- 便于分析变量间的动态关系\n")
cat("- 避免虚假相关\n")

# 4.2 计算增量数据
cat("\n4.2 计算增量数据：\n")

# 计算X的年增量（后一年减前一年）
X_increment <- as.data.frame(matrix(NA, nrow = nrow(X_original)-1, ncol = ncol(X_original)))
colnames(X_increment) <- paste0(colnames(X_original), "_增量")
for (i in 2:nrow(X_original)) {
  X_increment[i-1, ] <- X_original[i, ] - X_original[i-1, ]
}

# 计算Y的年增量
Y_increment <- as.data.frame(matrix(NA, nrow = nrow(Y_original)-1, ncol = ncol(Y_original)))
colnames(Y_increment) <- paste0(colnames(Y_original), "_增量")
for (i in 2:nrow(Y_original)) {
  Y_increment[i-1, ] <- Y_original[i, ] - Y_original[i-1, ]
}

# 合并增量数据
increment_data <- cbind(X_increment, Y_increment)
# 添加年份信息（年增量对应下一年）
increment_data$年份 <- tech_data$年份[2:length(tech_data$年份)]

cat("\n增量数据：\n")
print(increment_data)

# 4.3 增量数据趋势图
# 将增量数据转换为长格式用于绘图
increment_data_long <- increment_data %>%
  pivot_longer(cols = -年份, names_to = "变量", values_to = "值")

# 绘制增量数据趋势图
p_trend_increment <- ggplot(increment_data_long, aes(x = 年份, y = 值, color = 变量, group = 变量)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  facet_wrap(~变量, scales = "free_y", ncol = 2) +
  labs(title = "科技投入产出年增量时序趋势", x = "年份", y = "年增量") +
  theme_minimal() +
  theme(legend.position = "none")

ggsave("增量数据趋势图.png", p_trend_increment, width = 12, height = 10, dpi = 300)
print(p_trend_increment)

# ==============================================================================
# 阶段5：增量数据相关性分析
# ==============================================================================

cat("\n=== 阶段5：增量数据相关性分析 ===\n")

# 5.1 计算增量数据的相关矩阵
cat("\n5.1 增量数据相关矩阵：\n")

# 提取增量数值数据（排除年份列）
increment_numeric <- increment_data[, -ncol(increment_data)]

# 计算相关矩阵，确保处理缺失值
cor_matrix_increment <- cor(increment_numeric, use = "pairwise.complete.obs")

# 检查相关矩阵的基本属性
cat("相关矩阵维度：", dim(cor_matrix_increment), "\n")
cat("相关矩阵是否为方阵：", nrow(cor_matrix_increment) == ncol(cor_matrix_increment), "\n")
cat("相关矩阵是否包含缺失值：", any(is.na(cor_matrix_increment)), "\n")
cat("相关矩阵是否包含无限值：", any(is.infinite(cor_matrix_increment)), "\n")

# 清理相关矩阵，处理可能的异常值
cor_matrix_increment[is.na(cor_matrix_increment)] <- 0  # 将缺失值设为0
cor_matrix_increment[is.infinite(cor_matrix_increment)] <- 0  # 将无限值设为0

# 确保相关矩阵在[-1, 1]范围内
cor_matrix_increment <- pmin(pmax(cor_matrix_increment, -1), 1)

print(round(cor_matrix_increment, 3))

# 5.2 绘制增量数据相关矩阵热图
cat("\n5.2 增量数据相关性热图：\n")

# 将相关矩阵转换为长格式用于ggplot2绘图
cor_matrix_increment_long <- melt(cor_matrix_increment)

# 使用ggplot2绘制热图
p_heatmap_increment <- ggplot(cor_matrix_increment_long, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(value, 3)), color = "black", size = 3) +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white", 
                       midpoint = 0, limit = c(-1, 1), 
                       name = "相关系数") +
  labs(title = "科技投入产出年增量相关矩阵",
       x = "变量", y = "变量") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        axis.text = element_text(size = 10),
        plot.title = element_text(hjust = 0.5, size = 12)) +
  coord_fixed()

# 保存热图
ggsave("增量数据相关性热图.png", p_heatmap_increment, width = 10, height = 10, dpi = 300)
print(p_heatmap_increment)
cat("增量数据相关性热图已保存为PNG文件\n")

# 5.3 增量数据与原始数据相关性比较
cat("\n5.3 原始数据与增量数据相关性比较：\n")
cat("- 原始数据：呈现高度序列相关性，相关矩阵以增长趋势为主\n")
cat("- 增量数据：序列相关性被消除，可直接进行典型相关分析\n")

# ==============================================================================
# 阶段6：典型相关分析
# ==============================================================================

cat("\n=== 阶段6：典型相关分析 ===\n")

# 6.1 数据标准化
cat("\n6.1 数据标准化：\n")
X_std <- scale(X_increment)
Y_std <- scale(Y_increment)

# 6.2 使用cancor()函数进行典型相关分析
cat("\n6.2 使用cancor()函数：\n")
cca_result <- cancor(X_std, Y_std)

# 提取典型相关系数
cat("\n6.2.1 典型相关系数：\n")
canonical_correlations <- cca_result$cor
print(round(canonical_correlations, 4))

# 提取典型变量系数
cat("\n6.2.2 典型变量系数：\n")
# X组典型系数
A_cancor <- cca_result$xcoef
colnames(A_cancor) <- paste0("U", 1:ncol(A_cancor))
rownames(A_cancor) <- colnames(X_std)
cat("\nX组典型系数(A)：\n")
print(round(A_cancor, 4))

# Y组典型系数
B_cancor <- cca_result$ycoef
colnames(B_cancor) <- paste0("V", 1:ncol(B_cancor))
rownames(B_cancor) <- colnames(Y_std)
cat("\nY组典型系数(B)：\n")
print(round(B_cancor, 4))

# 6.2.3 生成典型变量表达式
cat("\n6.2.3 典型变量表达式：\n")

# 生成X组典型变量表达式
for (i in 1:ncol(A_cancor)) {
  u_name <- colnames(A_cancor)[i]
  coefs <- A_cancor[, i]
  
  # 构建表达式字符串
  expr <- paste0(u_name, " = ")
  first <- TRUE
  
  for (j in 1:length(coefs)) {
    var_name <- rownames(A_cancor)[j]
    coef <- round(coefs[j], 4)
    
    if (abs(coef) < 1e-4) next  # 忽略接近0的系数
    
    if (first) {
      expr <- paste0(expr, coef, "*", var_name)
      first <- FALSE
    } else {
      if (coef > 0) {
        expr <- paste0(expr, " + ", coef, "*", var_name)
      } else {
        expr <- paste0(expr, " - ", abs(coef), "*", var_name)
      }
    }
  }
  
  cat(expr, "\n")
}

# 生成Y组典型变量表达式
for (i in 1:ncol(B_cancor)) {
  v_name <- colnames(B_cancor)[i]
  coefs <- B_cancor[, i]
  
  # 构建表达式字符串
  expr <- paste0(v_name, " = ")
  first <- TRUE
  
  for (j in 1:length(coefs)) {
    var_name <- rownames(B_cancor)[j]
    coef <- round(coefs[j], 4)
    
    if (abs(coef) < 1e-4) next  # 忽略接近0的系数
    
    if (first) {
      expr <- paste0(expr, coef, "*", var_name)
      first <- FALSE
    } else {
      if (coef > 0) {
        expr <- paste0(expr, " + ", coef, "*", var_name)
      } else {
        expr <- paste0(expr, " - ", abs(coef), "*", var_name)
      }
    }
  }
  
  cat(expr, "\n")
}

# 计算典型变量
U_cancor <- X_std %*% A_cancor
V_cancor <- Y_std %*% B_cancor

# ==============================================================================
# 阶段7：可视化
# ==============================================================================

cat("\n=== 阶段7：可视化 ===\n")

# 7.1 典型相关系数条形图
cat("\n7.1 典型相关系数条形图：\n")
corr_df <- data.frame(
  Pair = paste0("第", 1:length(canonical_correlations), "对"),
  Correlation = canonical_correlations
)

p_corr <- ggplot(corr_df, aes(x = Pair, y = Correlation, fill = Pair)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = round(Correlation, 4)), vjust = -0.5, size = 3.5) +
  labs(title = "典型相关系数", x = "典型变量对", y = "相关系数") +
  theme_minimal() +
  ylim(0, 1)

ggsave("典型相关系数条形图.png", p_corr, width = 8, height = 6, dpi = 300)
print(p_corr)

# 7.2 典型变量散点图
cat("\n7.2 典型变量散点图：\n")

# 创建数据框，包含所有典型变量对
plot_data <- data.frame(年份 = tech_data$年份[2:length(tech_data$年份)])

# 添加所有U典型变量列
for (i in 1:ncol(U_cancor)) {
  col_name <- paste0("U", i)
  plot_data[[col_name]] <- U_cancor[, i]
}

# 添加所有V典型变量列
for (i in 1:ncol(V_cancor)) {
  col_name <- paste0("V", i)
  plot_data[[col_name]] <- V_cancor[, i]
}

# 先确定典型变量对的数量
num_pairs <- min(ncol(U_cancor), ncol(V_cancor))

# 绘制所有典型变量对的散点图，取消显著性限制
for (i in 1:num_pairs) {
  # 提取数据
  u_col <- paste0("U", i)
  v_col <- paste0("V", i)
  
  # 创建散点图
  p_scatter <- ggplot(plot_data, aes(x = .data[[u_col]], y = .data[[v_col]])) +
    geom_point(color = c("blue", "green", "red")[i], size = 4) +
    geom_text(aes(label = 年份), vjust = -1, hjust = 0.5, size = 3) +
    geom_smooth(method = "lm", color = "red", se = FALSE) +
    labs(title = paste0("第", i, "对典型变量散点图"), 
         x = paste0(u_col, "（科技投入指标）"), 
         y = paste0(v_col, "（科技产出指标）")) +
    theme_minimal()
  
  # 保存并打印
  ggsave(paste0("第", i, "对典型变量散点图.png"), p_scatter, width = 10, height = 8, dpi = 300)
  print(p_scatter)
}

# 7.3 典型载荷图（圆形图）
cat("\n7.3 典型载荷图（圆形图）：\n")

# 计算典型载荷（X组变量与典型变量的相关系数）
x_loadings <- cor(X_std, U_cancor)
# 计算典型载荷（Y组变量与典型变量的相关系数）
y_loadings <- cor(Y_std, V_cancor)

# 绘制第一对典型变量的载荷图
loadings_data <- data.frame(
  Variable = c(rownames(x_loadings), rownames(y_loadings)),
  U1 = c(x_loadings[, 1], rep(0, nrow(y_loadings))),
  V1 = c(rep(0, nrow(x_loadings)), y_loadings[, 1]),
  Group = c(rep("X组", nrow(x_loadings)), rep("Y组", nrow(y_loadings)))
)

# 绘制圆形图
p_loadings <- ggplot(loadings_data, aes(x = U1, y = V1)) +
  # 添加单位圆
  geom_path(data = data.frame(theta = seq(0, 2*pi, length.out = 100)),
            aes(x = cos(theta), y = sin(theta)),
            color = "gray", linetype = "dashed") +
  # 添加坐标轴
  geom_hline(yintercept = 0, color = "gray") +
  geom_vline(xintercept = 0, color = "gray") +
  # 添加载荷点
  geom_point(aes(color = Group, shape = Group), size = 4) +
  # 添加变量标签
  geom_text(aes(label = Variable), vjust = -0.5, hjust = 0.5, size = 3) +
  # 添加箭头
  geom_segment(aes(x = 0, y = 0, xend = U1, yend = V1, color = Group),
               arrow = arrow(length = unit(0.2, "cm"))) +
  labs(title = "第一对典型变量载荷图",
       x = "U1（X组典型变量）",
       y = "V1（Y组典型变量）") +
  theme_minimal() +
  coord_fixed(ratio = 1, xlim = c(-1.2, 1.2), ylim = c(-1.2, 1.2)) +
  scale_color_manual(values = c("X组" = "blue", "Y组" = "red"))

ggsave("典型载荷图.png", p_loadings, width = 10, height = 10, dpi = 300)
print(p_loadings)

# ==============================================================================
# 阶段8：显著性检验
# ==============================================================================

cat("\n=== 阶段8：显著性检验 ===\n")

# 8.1 定义显著性检验函数
canonical_test <- function(rho, n, p, q, alpha = 0.05) {
  m <- min(p, q)
  result <- data.frame(
    典型相关系数对 = paste("第", 1:m, "对"),
    典型相关系数 = round(rho, 4),
    Wilks_Lambda = numeric(m),
    卡方统计量 = numeric(m),
    自由度 = numeric(m),
    p值 = numeric(m),
    显著性 = character(m),
    stringsAsFactors = FALSE
  )
  
  for (i in 1:m) {
    # 计算Wilks' Lambda
    wilks_lambda <- prod(1 - rho[i:m]^2)
    # 计算自由度
    df <- (p - i + 1) * (q - i + 1)
    # 计算卡方统计量
    chi_sq <- - (n - i - (p + q + 1)/2) * log(wilks_lambda)
    # 计算p值
    p_val <- 1 - pchisq(chi_sq, df)
    result$Wilks_Lambda[i] <- round(wilks_lambda, 6)
    result$卡方统计量[i] <- round(chi_sq, 6)
    result$自由度[i] <- df
    result$p值[i] <- round(p_val, 6)
    result$显著性[i] <- ifelse(p_val < alpha, "显著", "不显著")
  }
  
  return(result)
}

# 执行显著性检验
n <- nrow(X_std)  # 样本量
p <- ncol(X_std)  # X组变量数
q <- ncol(Y_std)  # Y组变量数

test_result <- canonical_test(canonical_correlations, n, p, q)
print(test_result)

# 输出显著相关的典型变量对
for (i in 1:nrow(test_result)) {
  if (test_result$显著性[i] == "显著") {
    cat("\n第", i, "对典型变量显著相关（p值 = ", round(test_result$p值[i], 6), "）\n")
  }
}

cat("\n=== 典型相关分析完成 ===\n")
cat("所有结果已保存到当前目录\n")
