# 多元统计分析作业：典型相关分析（表4.11数据）

# 步骤1：加载必要的包
library(MASS)
library(CCA)

# 步骤2：输入数据
# 表4.11 25个家庭的成年长子与次子的头长和头宽数据
head_data <- data.frame(
  # 长子头长X1, 长子头宽X2, 次子头长Y1, 次子头宽Y2
  X1 = c(191, 195, 181, 183, 176, 208, 189, 197, 188, 192, 179, 183, 174, 190, 188, 163, 195, 186, 181, 175, 192, 174, 176, 197, 190),
  X2 = c(155, 149, 148, 153, 144, 157, 150, 159, 152, 150, 158, 147, 150, 159, 151, 137, 155, 153, 145, 140, 154, 143, 139, 167, 163),
  Y1 = c(179, 201, 185, 188, 171, 192, 190, 189, 197, 187, 186, 174, 185, 195, 187, 161, 183, 173, 182, 165, 185, 178, 176, 200, 187),
  Y2 = c(145, 152, 149, 149, 142, 152, 149, 152, 159, 151, 148, 147, 152, 157, 158, 130, 158, 148, 146, 137, 152, 147, 143, 158, 150)
)

# 步骤3：数据预处理
# 提取X组和Y组，并转换为数值矩阵
X <- as.matrix(head_data[, 1:2])  # 长子的头长和头宽
Y <- as.matrix(head_data[, 3:4])  # 次子的头长和头宽

cat("\n=== 典型相关分析结果 ===\n")

# ==================== 从协方差矩阵出发 ====================
cat("\n1. 从样本协方差矩阵Σ出发：\n")

# 使用cancor函数进行典型相关分析（从协方差矩阵出发）
# cancor函数默认使用协方差矩阵（当数据未标准化时）
cca_result_cov <- cancor(X, Y)

# 提取典型相关系数
rho_cov <- cca_result_cov$cor
cat("典型相关系数：", round(rho_cov, 4), "\n")

# 提取典型变量系数
A_cov <- as.matrix(cca_result_cov$xcoef)  # X组的典型系数
B_cov <- as.matrix(cca_result_cov$ycoef)  # Y组的典型系数

# 标准化典型系数（使典型变量方差为1）
X_cov_prod <- X %*% A_cov
sd_x_cov <- apply(X_cov_prod, 2, sd)
A_cov_std <- A_cov %*% diag(1/sd_x_cov)

Y_cov_prod <- Y %*% B_cov
sd_y_cov <- apply(Y_cov_prod, 2, sd)
B_cov_std <- B_cov %*% diag(1/sd_y_cov)

cat("\nX组的典型系数：\n")
rownames(A_cov_std) <- c("X1(长子头长)", "X2(长子头宽)")
colnames(A_cov_std) <- c("U1", "U2")
print(round(A_cov_std, 4))

cat("\nY组的典型系数：\n")
rownames(B_cov_std) <- c("Y1(次子头长)", "Y2(次子头宽)")
colnames(B_cov_std) <- c("V1", "V2")
print(round(B_cov_std, 4))

# 生成典型变量表达式
cat("\n典型变量表达式：\n")
for (i in 1:length(rho_cov)) {
  # X组表达式
  u_expr <- paste0("U", i, " = ")
  for (j in 1:nrow(A_cov_std)) {
    coeff <- A_cov_std[j, i]
    var_name <- rownames(A_cov_std)[j]
    if (j == 1) {
      u_expr <- paste0(u_expr, round(coeff, 4), "*", var_name)
    } else {
      if (coeff >= 0) {
        u_expr <- paste0(u_expr, " + ", round(coeff, 4), "*", var_name)
      } else {
        u_expr <- paste0(u_expr, " - ", abs(round(coeff, 4)), "*", var_name)
      }
    }
  }
  cat(u_expr, "\n")
  
  # Y组表达式
  v_expr <- paste0("V", i, " = ")
  for (j in 1:nrow(B_cov_std)) {
    coeff <- B_cov_std[j, i]
    var_name <- rownames(B_cov_std)[j]
    if (j == 1) {
      v_expr <- paste0(v_expr, round(coeff, 4), "*", var_name)
    } else {
      if (coeff >= 0) {
        v_expr <- paste0(v_expr, " + ", round(coeff, 4), "*", var_name)
      } else {
        v_expr <- paste0(v_expr, " - ", abs(round(coeff, 4)), "*", var_name)
      }
    }
  }
  cat(v_expr, "\n\n")
}

# ==================== 从相关系数矩阵出发 ====================
cat("\n2. 从样本相关系数矩阵R出发：\n")

# 对数据进行标准化，使协方差矩阵等于相关系数矩阵
X_std <- as.matrix(scale(X))
Y_std <- as.matrix(scale(Y))

# 使用cancor函数进行典型相关分析（从相关系数矩阵出发）
cca_result_cor <- cancor(X_std, Y_std)

# 提取典型相关系数
rho_cor <- cca_result_cor$cor
cat("典型相关系数：", round(rho_cor, 4), "\n")

# 提取典型变量系数
A_cor <- as.matrix(cca_result_cor$xcoef)  # X组的典型系数
B_cor <- as.matrix(cca_result_cor$ycoef)  # Y组的典型系数

# 标准化典型系数（可选，使典型变量方差为1）
X_cor_prod <- X_std %*% A_cor
sd_x_cor <- apply(X_cor_prod, 2, sd)
A_cor_std <- A_cor %*% diag(1/sd_x_cor)

Y_cor_prod <- Y_std %*% B_cor
sd_y_cor <- apply(Y_cor_prod, 2, sd)
B_cor_std <- B_cor %*% diag(1/sd_y_cor)

cat("\nX组的典型系数：\n")
rownames(A_cor_std) <- c("X1(长子头长)", "X2(长子头宽)")
colnames(A_cor_std) <- c("U1", "U2")
print(round(A_cor_std, 4))

cat("\nY组的典型系数：\n")
rownames(B_cor_std) <- c("Y1(次子头长)", "Y2(次子头宽)")
colnames(B_cor_std) <- c("V1", "V2")
print(round(B_cor_std, 4))

# 生成典型变量表达式
cat("\n典型变量表达式：\n")
for (i in 1:length(rho_cor)) {
  # X组表达式
  u_expr <- paste0("U", i, " = ")
  for (j in 1:nrow(A_cor_std)) {
    coeff <- A_cor_std[j, i]
    var_name <- rownames(A_cor_std)[j]
    if (j == 1) {
      u_expr <- paste0(u_expr, round(coeff, 4), "*", var_name)
    } else {
      if (coeff >= 0) {
        u_expr <- paste0(u_expr, " + ", round(coeff, 4), "*", var_name)
      } else {
        u_expr <- paste0(u_expr, " - ", abs(round(coeff, 4)), "*", var_name)
      }
    }
  }
  cat(u_expr, "\n")
  
  # Y组表达式
  v_expr <- paste0("V", i, " = ")
  for (j in 1:nrow(B_cor_std)) {
    coeff <- B_cor_std[j, i]
    var_name <- rownames(B_cor_std)[j]
    if (j == 1) {
      v_expr <- paste0(v_expr, round(coeff, 4), "*", var_name)
    } else {
      if (coeff >= 0) {
        v_expr <- paste0(v_expr, " + ", round(coeff, 4), "*", var_name)
      } else {
        v_expr <- paste0(v_expr, " - ", abs(round(coeff, 4)), "*", var_name)
      }
    }
  }
  cat(v_expr, "\n\n")
}

# ==================== 显著性检验 ====================
cat("\n3. 显著性检验（α=0.05）：\n")

# 定义显著性检验函数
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
    
    result[i, "Wilks_Lambda"] <- round(wilks_lambda, 6)
    result[i, "卡方统计量"] <- round(chi_sq, 4)
    result[i, "自由度"] <- df
    result[i, "p值"] <- round(p_val, 6)
    result[i, "显著性"] <- ifelse(p_val < alpha, "显著", "不显著")
  }
  
  return(result)
}

# 从协方差矩阵出发的显著性检验
n <- nrow(head_data)
p <- ncol(X)
q <- ncol(Y)

cat("\n3.1 协方差矩阵出发的显著性检验：\n")
test_result_cov <- canonical_test(rho_cov, n, p, q)
print(test_result_cov)

cat("\n3.2 相关系数矩阵出发的显著性检验：\n")
test_result_cor <- canonical_test(rho_cor, n, p, q)
print(test_result_cor)

# ==================== 结果比较 ====================
cat("\n4. 两种情况的结果比较：\n")
cat("\n4.1 相同点：\n")
cat("- 典型相关系数：", round(rho_cov, 4), "和", round(rho_cor, 4), "基本相同\n")
cat("- 显著性检验结果：两种方法下的显著性判断一致\n")
cat("- 典型变量的方向关系：两组典型变量的相关性方向一致\n")

cat("\n4.2 不同点：\n")
cat("- 典型系数数值：由于数据尺度不同，典型系数的具体数值不同\n")
cat("- 典型变量的方差：协方差矩阵出发的典型变量方差不一定为1，相关系数矩阵出发的典型变量方差为1\n")
cat("- 变量重要性：由于标准化，相关系数矩阵下各变量的重要性更易比较\n")
cat("- 解释性：相关系数矩阵下的结果更便于解释，因为变量已标准化\n")

# ==================== 结果解释 ====================
cat("\n5. 结果解释：\n")

# 输出显著相关的典型变量对
for (i in 1:length(rho_cov)) {
  if (test_result_cov$显著性[i] == "显著") {
    cat("\n第", i, "对典型变量显著相关（p值 = ", round(test_result_cov$p值[i], 6), "）：\n")
    cat("- 典型相关系数：", round(rho_cov[i], 4), "\n")
    cat("- 意义：反映了长子与次子头部尺寸之间的综合关系\n")
    
    if (i == 1) {
      cat("- 主要解释：第一对典型变量反映了头部整体大小（头长和头宽的综合）的遗传关系\n")
    } else if (i == 2) {
      cat("- 主要解释：第二对典型变量反映了头部形状（头长和头宽的比例）的遗传关系\n")
    }
  }
}

cat("\n=== 分析完成 ===\n")
