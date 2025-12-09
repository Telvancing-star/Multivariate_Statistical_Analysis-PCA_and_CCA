# 多元统计分析作业4.8：典型相关分析

# 加载必要的包
library(MASS)
library(expm)
# 步骤1：设置相关系数矩阵
# 定义相关系数矩阵R
R <- matrix(c(
  1.00, 0.63, 0.24, 0.06,  # 第一行
  0.63, 1.00, -0.06, 0.07, # 第二行
  0.24, -0.06, 1.00, 0.42, # 第三行
  0.06, 0.07, 0.42, 1.00   # 第四行
), nrow = 4, ncol = 4, byrow = TRUE)

# 变量分组：X组(X1,X2)和Y组(Y1,Y2)
# R11: X组内部相关系数矩阵
R11 <- R[1:2, 1:2]
# R12: X组与Y组之间的相关系数矩阵
R12 <- R[1:2, 3:4]
# R21: Y组与X组之间的相关系数矩阵（R12的转置）
R21 <- t(R12)
# R22: Y组内部相关系数矩阵
R22 <- R[3:4, 3:4]

# 步骤2：进行典型相关分析

# 根据课件中的标准方法，使用奇异值分解(SVD)计算典型相关

# 1. 计算R11的逆平方根矩阵
R11_sqrt_inv <- sqrtm(solve(R11))
# 2. 计算R22的逆平方根矩阵
R22_sqrt_inv <- sqrtm(solve(R22))
# 3. 计算中间矩阵M = R11^{-1/2} * R12 * R22^{-1/2}
M <- R11_sqrt_inv %*% R12 %*% R22_sqrt_inv

# 4. 对M进行奇异值分解(SVD)
svd_result <- svd(M)

# 5. 典型相关系数（奇异值）
canonical_correlations <- svd_result$d

# 6. 计算典型变量系数
# X组的典型系数矩阵A（左奇异向量）
A <- R11_sqrt_inv %*% svd_result$u
# Y组的典型系数矩阵B（右奇异向量）
B <- R22_sqrt_inv %*% svd_result$v

# 7. 按典型相关系数降序排列
order_index <- order(canonical_correlations, decreasing = TRUE)
canonical_correlations <- canonical_correlations[order_index]
A <- A[, order_index]
B <- B[, order_index]

# 步骤3：输出结果
cat("\n(1) 典型相关分析结果：\n")
cat("\n典型相关系数：\n")
print(round(canonical_correlations, 4))

cat("\nX组的典型系数（A）：\n")
rownames(A) <- c("X1", "X2")
colnames(A) <- c("U1", "U2")
print(round(A, 4))

cat("\nY组的典型系数（B）：\n")
rownames(B) <- c("Y1", "Y2")
colnames(B) <- c("V1", "V2")
print(round(B, 4))

cat("\n典型变量表达式：\n")
# 第一对典型变量
cat("U1 = ", round(A[1, 1], 4), "*X1 + ", round(A[2, 1], 4), "*X2\n")
cat("V1 = ", round(B[1, 1], 4), "*Y1 + ", round(B[2, 1], 4), "*Y2\n")

# 第二对典型变量
cat("U2 = ", round(A[1, 2], 4), "*X1 + ", round(A[2, 2], 4), "*X2\n")
cat("V2 = ", round(B[1, 2], 4), "*Y1 + ", round(B[2, 2], 4), "*Y2\n")

# 步骤4：显著性检验
cat("\n(2) 显著性检验（α=0.05）：\n")

# 计算Wilks' Lambda
p <- nrow(R11)  # X组变量数
q <- nrow(R22)  # Y组变量数
m <- min(p, q)  # 典型变量对的数量

# 计算每个典型相关系数对应的Wilks' Lambda
wilks_lambda <- numeric(m)
for (i in 1:m) {
  wilks_lambda[i] <- prod(1 - canonical_correlations[i:m]^2)
}

# 计算卡方统计量和p值
n <- 140  # 样本量
stats <- numeric(m)
p_values <- numeric(m)

for (i in 1:m) {
  # 计算自由度
  df <- (p - i + 1) * (q - i + 1)
  # 计算卡方统计量
  stats[i] <- - (n - i - (p + q + 1)/2) * log(wilks_lambda[i])
  # 计算p值
  p_values[i] <- 1 - pchisq(stats[i], df)
}

# 输出检验结果
result_table <- data.frame(
  典型相关系数对 = paste("第", 1:m, "对"),
  典型相关系数 = round(canonical_correlations, 4),
  Wilks_Lambda = round(wilks_lambda, 6),
  卡方统计量 = round(stats, 4),
  自由度 = (p - (1:m) + 1) * (q - (1:m) + 1),
  p值 = round(p_values, 6),
  显著性 = ifelse(p_values < 0.05, "显著", "不显著")
)

print(result_table)

# 步骤5：结果解释
cat("\n结果解释：\n")
for (i in 1:m) {
  if (p_values[i] < 0.05) {
    cat("\n第", i, "对典型变量显著相关（p值 = ", round(p_values[i], 6), "）：\n")
    cat("U", i, " = ", round(A[1, i], 4), "*X1 + ", round(A[2, i], 4), "*X2\n")
    cat("V", i, " = ", round(B[1, i], 4), "*Y1 + ", round(B[2, i], 4), "*Y2\n")
    
    if (i == 1) {
      cat("意义解释：第一对典型变量反映了阅读能力（X1,X2）与计算能力（Y1,Y2）之间的综合关系。\n")
      cat("U1主要反映了X1（阅读速度）和X2（阅读理解力）的综合；V1主要反映了Y1（计算速度）和Y2（计算正确程度）的综合。\n")
      cat("它们之间的相关系数为", round(canonical_correlations[i], 4), "，表示阅读能力和计算能力之间存在显著的正相关关系。\n")
    } else if (i == 2) {
      cat("意义解释：第二对典型变量反映了阅读能力和计算能力之间的残余关系，或更具体的某个方面的关系。\n")
      # 根据系数具体解释
      x1_coef <- round(A[1, i], 4)
      x2_coef <- round(A[2, i], 4)
      y1_coef <- round(B[1, i], 4)
      y2_coef <- round(B[2, i], 4)
      cat("U2中X1和X2的系数分别为", x1_coef, "和", x2_coef, "，可能反映了阅读速度与理解力的某种平衡；\n")
      cat("V2中Y1和Y2的系数分别为", y1_coef, "和", y2_coef, "，可能反映了计算速度与正确性的某种平衡。\n")
    }
  }
}
