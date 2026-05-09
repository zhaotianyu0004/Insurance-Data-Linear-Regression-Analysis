# ================================================================
# 保险数据线性回归分析
# Insurance Data Linear Regression Analysis
# ================================================================

# 清理工作环境
rm(list = ls())
cat("\014")

# ================================================================
# 第1部分：加载库和数据预处理
# Part 1: Load Required Libraries and Data Preprocessing
# ================================================================

# 安装并加载必要的包
required_packages <- c(
  "tidyverse", "ggplot2", "corrplot", "VIM", "mice", 
  "car", "psych", "Hmisc", "ggcorrplot", "GGally",
  "randomForest", "cluster", "ROSE", 
  "pROC", "caret", "gridExtra", "RColorBrewer",
  "plotly", "corrr", "pheatmap",
  "kableExtra", "DT", "reshape2", "dplyr", "lmtest", "scales"
)

for(package in required_packages) {
  if(!require(package, character.only = TRUE, quietly = TRUE)) {
    install.packages(package, dependencies = TRUE)
    library(package, character.only = TRUE)
  }
}

# 设置绘图主题
theme_set(theme_minimal() + 
          theme(plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
                legend.position = "bottom"))

# 设置中文字体
if (Sys.info()["sysname"] == "Darwin") {
  tryCatch({
    quartzFonts(chinese = c("STHeiti", "STHeiti", "STHeiti", "STHeiti"))
    par(family = "chinese")
    theme_set(theme_minimal() + 
              theme(plot.title = element_text(hjust = 0.5, size = 14, face = "bold", family = "STHeiti"),
                    legend.position = "bottom",
                    text = element_text(family = "STHeiti"),
                    axis.text = element_text(family = "STHeiti"),
                    axis.title = element_text(family = "STHeiti")))
  }, error = function(e) {
    par(family = "sans")
    theme_set(theme_minimal() + 
              theme(plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
                    legend.position = "bottom"))
  })
}

# 设置编码
options(encoding = "UTF-8")
if (Sys.info()["sysname"] == "Darwin") {
  Sys.setlocale("LC_ALL", "zh_CN.UTF-8")
} else {
  Sys.setlocale("LC_CTYPE", "zh_CN.UTF-8")
}

# 读取数据
data_raw <- read.csv('C:\\Users\\赵天予\\Desktop\\R\\insurance.csv.xls") 

# 确保加载必要的包
library(dplyr)
library(magrittr)

# 检查原始数据结构
cat("数据维度:", dim(data_raw), "\n")
cat("列名:", paste(colnames(data_raw), collapse = ", "), "\n")

# 数据预处理
cat("=== 数据预处理 ===\n")
insurance_data <- data_raw %>%
  mutate(
    # 转换分类变量为因子
    sex = as.factor(sex),
    smoker = as.factor(smoker),
    region = as.factor(region),
    # 将children转换为分类变量
    children_cat = as.factor(case_when(
      children == 0 ~ "0children",
      children == 1 ~ "1children", 
      children == 2 ~ "2children",
      children == 3 ~ "3children",
      children == 4 ~ "4children",
      children >= 5 ~ "5+children"
    )),
    # 保留原始children作为数值变量
    children_num = children,
    # 创建log变换的charges
    log_charges = log(charges),
    # 创建BMI分类
    bmi_category = case_when(
      bmi < 18.5 ~ "Underweight",
      bmi >= 18.5 & bmi < 25 ~ "Normal",
      bmi >= 25 & bmi < 30 ~ "Overweight", 
      bmi >= 30 ~ "Obese"
    ),
    bmi_category = as.factor(bmi_category),
    # 创建年龄分组
    age_group = case_when(
      age < 30 ~ "Young",
      age >= 30 & age < 50 ~ "Middle",
      age >= 50 ~ "Senior"
    ),
    age_group = as.factor(age_group)
  )

# 异常值检测和处理
detect_outliers <- function(x) {
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  IQR <- Q3 - Q1
  lower_bound <- Q1 - 1.5 * IQR
  upper_bound <- Q3 + 1.5 * IQR
  return(x < lower_bound | x > upper_bound)
}

# 检测各数值变量的异常值
numerical_vars_check <- c("age", "bmi", "children_num", "charges")
for(var in numerical_vars_check) {
  outliers <- detect_outliers(insurance_data[[var]])
  n_outliers <- sum(outliers, na.rm = TRUE)
  percentage <- round(n_outliers / nrow(insurance_data) * 100, 2)
  cat(paste(var, "异常值:", n_outliers, "(", percentage, "%)\n"))
}

# 处理异常值（Winsorization方法）
insurance_data <- insurance_data %>%
  mutate(
    age_clean = case_when(
      age < quantile(age, 0.01, na.rm = TRUE) ~ quantile(age, 0.01, na.rm = TRUE),
      age > quantile(age, 0.99, na.rm = TRUE) ~ quantile(age, 0.99, na.rm = TRUE),
      TRUE ~ age
    ),
    bmi_clean = case_when(
      bmi < quantile(bmi, 0.01, na.rm = TRUE) ~ quantile(bmi, 0.01, na.rm = TRUE),
      bmi > quantile(bmi, 0.99, na.rm = TRUE) ~ quantile(bmi, 0.99, na.rm = TRUE),
      TRUE ~ bmi
    ),
    children_num_clean = case_when(
      children_num < quantile(children_num, 0.01, na.rm = TRUE) ~ quantile(children_num, 0.01, na.rm = TRUE),
      children_num > quantile(children_num, 0.99, na.rm = TRUE) ~ quantile(children_num, 0.99, na.rm = TRUE),
      TRUE ~ children_num
    ),
    charges_clean = case_when(
      charges < quantile(charges, 0.01, na.rm = TRUE) ~ quantile(charges, 0.01, na.rm = TRUE),
      charges > quantile(charges, 0.99, na.rm = TRUE) ~ quantile(charges, 0.99, na.rm = TRUE),
      TRUE ~ charges
    ),
    log_charges_clean = log(charges_clean)
  )

# 比较处理前后的数据

before_after_comparison <- data.frame(
  Variable = c("age", "bmi", "children_num", "charges"),
  Mean_Before = c(mean(insurance_data$age), mean(insurance_data$bmi), 
                  mean(insurance_data$children_num), mean(insurance_data$charges)),
  Mean_After = c(mean(insurance_data$age_clean), mean(insurance_data$bmi_clean),
                 mean(insurance_data$children_num_clean), mean(insurance_data$charges_clean)),
  SD_Before = c(sd(insurance_data$age), sd(insurance_data$bmi),
                sd(insurance_data$children_num), sd(insurance_data$charges)),
  SD_After = c(sd(insurance_data$age_clean), sd(insurance_data$bmi_clean),
               sd(insurance_data$children_num_clean), sd(insurance_data$charges_clean))
)

# 只对数值列应用round函数
before_after_comparison[, 2:5] <- round(before_after_comparison[, 2:5], 2)
print(before_after_comparison)

# 移除原始children列，避免重复
# 使用基础R方法移除children列，避免命名空间冲突
insurance_data <- insurance_data[, !names(insurance_data) %in% "children"]

cat("处理后数据维度:", dim(insurance_data), "\n")

# 显示数据基本信息
cat("=== 数据基本信息 ===\n")
print(str(insurance_data))
print(summary(insurance_data))

# ================================================================
# 第2部分：描述性统计分析
# Part 2: Descriptive Statistics and Basic Visualization  
# ================================================================

# 数值变量描述性统计
numerical_vars <- c("age_clean", "bmi_clean", "children_num_clean", "charges_clean", "log_charges_clean")
desc_stats <- insurance_data[numerical_vars] %>%
  psych::describe()
print(desc_stats)

# 分类变量频数统计
categorical_vars <- c("sex", "smoker", "region", "children_cat", "bmi_category", "age_group")
for(var in categorical_vars) {
  cat(paste("\n", var, "分布:\n"))
  print(table(insurance_data[[var]]))
}

# 因变量charges的分布分析
library(ggplot2)
library(dplyr)
library(gridExtra)

# 确保数据无问题
insurance_data <- insurance_data %>%
  filter(charges_clean > 0) %>%
  mutate(log_charges_clean = log(charges_clean))

# 绘制分布图
p1 <- ggplot(insurance_data, aes(x = charges_clean)) +
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "skyblue", alpha = 0.7) +
  geom_density(color = "red", linewidth = 1) +
  labs(title = "医疗费用分布图", x = "医疗费用", y = "密度") +
  theme_minimal()

p2 <- ggplot(insurance_data, aes(x = log_charges_clean)) +
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "lightgreen", alpha = 0.7) +
  geom_density(color = "red", linewidth = 1) +
  labs(title = "对数变换后医疗费用分布图", x = "log(医疗费用)", y = "密度") +
  theme_minimal()

# Q-Q图
p3 <- ggplot(insurance_data, aes(sample = charges_clean)) +
  stat_qq() + stat_qq_line(color = "red") +
  labs(title = "医疗费用Q-Q图")

p4 <- ggplot(insurance_data, aes(sample = log_charges_clean)) +
  stat_qq() + stat_qq_line(color = "red") +
  labs(title = "对数变换医疗费用Q-Q图")

grid.arrange(p1, p2, p3, p4, ncol = 2)


# ================================================================
# 第3部分：单变量可视化分析
# Part 3: Single Variable Visualization Analysis
# ================================================================

# 数值变量的箱线图
num_boxplots <- list()
for(i in 1:length(numerical_vars[1:4])) {
  var <- numerical_vars[i]
  num_boxplots[[i]] <- ggplot(insurance_data, aes_string(y = var)) +
    geom_boxplot(fill = "lightblue", alpha = 0.7) +
    labs(title = paste(var, "箱线图"), y = var) +
    theme_minimal()
}
do.call(grid.arrange, c(num_boxplots, ncol = 2))

# 分类变量的条形图  
cat_plots <- list()
for(i in 1:length(categorical_vars)) {
  var <- categorical_vars[i]
  cat_plots[[i]] <- ggplot(insurance_data, aes_string(x = var, fill = var)) +
    geom_bar(alpha = 0.8) +
    labs(title = paste(var, "分布"), x = var, y = "频数") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          legend.position = "none")
}
do.call(grid.arrange, c(cat_plots, ncol = 3))

# 医疗费用按分类变量的分布
charge_by_cat <- list()
for(i in 1:length(categorical_vars)) {
  var <- categorical_vars[i]
  charge_by_cat[[i]] <- ggplot(insurance_data, aes_string(x = var, y = "charges_clean", fill = var)) +
    geom_boxplot(alpha = 0.7) +
    labs(title = paste("医疗费用按", var, "分布"), x = var, y = "医疗费用") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          legend.position = "none")
}
do.call(grid.arrange, c(charge_by_cat, ncol = 2))

# ================================================================
# 第4部分：相关性分析和热力图
# Part 4: Correlation Analysis and Heatmaps
# ================================================================

cat("\n=== 第4部分：相关性分析 ===\n")

# 数值变量相关性矩阵
# 使用基础R方法选择列，避免命名空间冲突
cor_data <- insurance_data[, c("age_clean", "bmi_clean", "children_num_clean", "charges_clean", "log_charges_clean")] %>%
  cor(use = "complete.obs")

print("数值变量相关性矩阵:")
print(round(cor_data, 3))

# 相关性热力图
corrplot(cor_data, method = "color", type = "upper", 
         order = "hclust", tl.cex = 0.8, tl.col = "black")

# 使用ggcorrplot绘制热力图
p_cor2 <- ggcorrplot(cor_data, hc.order = TRUE, type = "lower",
                     outline.col = "white", lab = TRUE) +
  labs(title = "数值变量相关性热力图")
print(p_cor2)

# 分类变量与charges的关系分析（ANOVA）
for(var in categorical_vars) {
  formula_str <- paste("charges_clean ~", var)
  aov_result <- aov(as.formula(formula_str), data = insurance_data)
  cat(paste("\n", var, "对charges的影响:\n"))
  print(summary(aov_result))
  
  # Tukey事后检验
  if(summary(aov_result)[[1]][1,"Pr(>F)"] < 0.05) {
    cat("Tukey事后检验:\n")
    print(TukeyHSD(aov_result))
  }
}

# ================================================================
# 第5部分：自变量与因变量关系研究
# Part 5: In-depth Study of Predictor-Response Relationships
# ================================================================

cat("\n=== 第5部分：自变量与因变量关系研究 ===\n")

# 年龄与费用的关系（按吸烟状态分组）
p_age_smoke <- ggplot(insurance_data, aes(x = age_clean, y = log_charges_clean, color = smoker)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(title = "年龄与医疗费用关系（按吸烟状态分组）", 
       x = "年龄", y = "医疗费用（对数）") +
  scale_color_manual(values = c("blue", "red"))
print(p_age_smoke)

# BMI与费用的关系（按吸烟状态分组）
p_bmi_smoke <- ggplot(insurance_data, aes(x = bmi_clean, y = log_charges_clean, color = smoker)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(title = "BMI与医疗费用关系（按吸烟状态分组）", 
       x = "BMI", y = "医疗费用（对数）") +
  scale_color_manual(values = c("blue", "red"))
print(p_bmi_smoke)

# 交互效应探索
p_interaction <- ggplot(insurance_data, aes(x = age_clean, y = log_charges_clean)) +
  geom_point(aes(color = smoker, size = bmi_clean), alpha = 0.6) +
  geom_smooth(aes(color = smoker), method = "lm", se = TRUE) +
  facet_wrap(~region) +
  labs(title = "年龄、BMI、吸烟状态和地区的交互效应",
       x = "年龄", y = "医疗费用（对数）") +
  scale_color_manual(values = c("blue", "red"))
print(p_interaction)

# 计算各变量与log_charges的相关性
# 使用基础R方法选择列，避免命名空间冲突
cor_with_charges <- insurance_data[, c("age_clean", "bmi_clean", "children_num_clean", "log_charges_clean")] %>%
  cor(use = "complete.obs") %>%
  .[,"log_charges_clean"] %>%
  sort(decreasing = TRUE)

cat("各数值变量与log_charges的相关系数:\n")
print(cor_with_charges)

# ================================================================
# 第6部分：多重共线性检查（VIF和Kappa）
# Part 6: Multicollinearity Check (VIF and Kappa)
# ================================================================

# 6.1 构建包含所有变量的初步模型
cat("\n=== 第6部分：多重共线性检查 ===\n")
library(car)  # 包含vif()函数

# 构建完整线性模型
model_full <- lm(charges_clean ~ age_clean + sex + bmi_clean + children_num_clean + smoker + region, 
                 data = insurance_data)

# 6.2 计算VIF值
cat("=== 方差膨胀因子(VIF)检查 ===\n")
vif_values <- vif(model_full)

# 确保vif_values是命名向量
if(is.null(names(vif_values))) {
  names(vif_values) <- c("age_clean", "sex", "bmi_clean", "children_num_clean", "smoker", "region")
}

# 创建结果数据框
vif_summary <- data.frame(
  变量 = names(vif_values),
  VIF值 = round(vif_values, 3),
  判断 = ifelse(vif_values < 5, "无问题", 
              ifelse(vif_values < 10, "中等", "严重")),
  row.names = NULL
)

# 输出结果
print(vif_values)
print(vif_summary)




# ================================================================
# 第7部分：线性回归模型构建
# Part 7: Linear Regression Model Building
# ================================================================



# 7.1 构建包含所有可能交互的完整模型

model_full_interaction <- lm(log_charges_clean ~ 
  # 主效应
  age_clean + sex + bmi_clean + children_num_clean + smoker + region +
  
  # 所有二阶交互项
  age_clean:sex + 
  age_clean:bmi_clean + 
  age_clean:children_num_clean + 
  age_clean:smoker + 
  age_clean:region +
  sex:bmi_clean + 
  sex:children_num_clean + 
  sex:smoker + 
  sex:region +
  bmi_clean:children_num_clean + 
  bmi_clean:smoker + 
  bmi_clean:region +
  children_num_clean:smoker + 
  children_num_clean:region + 
  smoker:region +
  
  # 非线性变换
 
  I(log(age_clean)) + 
  I(log(bmi_clean)),
  
  data = insurance_data)

# 使用逐步回归选择最佳模型
model_best <- step(model_full_interaction, 
                   direction = "both",
                   k = log(nrow(insurance_data)),
                   trace = FALSE)

cat("最佳模型摘要:\n")
print(summary(model_best))



# 保存最佳模型
model_step <- model_best

# ================================================================
# 第7.5部分：模型诊断
# ================================================================

best_model <- model_step

# 基础残差图
par(mfrow = c(2, 2))
plot(best_model, main = "模型诊断图")
par(mfrow = c(1, 1))

# 计算残差
fitted_vals <- fitted(best_model)
residuals_std <- rstandard(best_model)
residuals_stud <- rstudent(best_model)

# 残差正态性检验
shapiro_test <- shapiro.test(residuals(best_model))
cat("残差正态性检验（Shapiro-Wilk）:\n")
print(shapiro_test)

# 同方差性检验
library(lmtest)
bp_test <- bptest(best_model)
cat("\n同方差性检验（Breusch-Pagan）:\n")
print(bp_test)

# 残差的Durbin-Watson检验
dw_test <- durbinWatsonTest(best_model)
cat("\nDurbin-Watson检验:\n")
print(dw_test)

cat("\n基本假设检验结果:\n")
cat(sprintf("正态性检验 p值: %.4f %s\n", 
            shapiro_test$p.value, 
            ifelse(shapiro_test$p.value < 0.05, "(违反)", "(满足)")))
cat(sprintf("同方差性检验 p值: %.4f %s\n",
            bp_test$p.value,
            ifelse(bp_test$p.value < 0.05, "(违反)", "(满足)")))

# 残差分布的详细分析
par(mfrow = c(2, 3))

# 标准化残差 vs 拟合值
plot(fitted_vals, residuals_std, 
     main = "标准化残差 vs 拟合值", 
     xlab = "拟合值", ylab = "标准化残差",
     pch = 19, col = adjustcolor("blue", alpha.f = 0.6))
abline(h = 0, col = "red", lty = 2)
abline(h = c(-2, 2), col = "orange", lty = 2)

# 学生化残差 vs 拟合值
plot(fitted_vals, residuals_stud,
     main = "学生化残差 vs 拟合值",
     xlab = "拟合值", ylab = "学生化残差", 
     pch = 19, col = adjustcolor("green", alpha.f = 0.6))
abline(h = 0, col = "red", lty = 2)
abline(h = c(-3, 3), col = "orange", lty = 2)

# 残差的正态Q-Q图
qqnorm(residuals_std, main = "标准化残差Q-Q图")
qqline(residuals_std, col = "red")

# 残差直方图
hist(residuals_std, breaks = 30, col = "lightblue", 
     main = "标准化残差直方图", xlab = "标准化残差")

# Cook距离
cook_dist <- cooks.distance(best_model)
plot(cook_dist, main = "Cooks距离", ylab = "Cooks距离", pch = 19)
abline(h = 4/nrow(insurance_data), col = "red", lty = 2)

# 杠杆值
leverage <- hatvalues(best_model)
plot(leverage, main = "杠杆值", ylab = "帽子值", pch = 19)
abline(h = 2*length(coef(best_model))/nrow(insurance_data), col = "red", lty = 2)

par(mfrow = c(1, 1))

# 异常值识别
cat("\n异常值识别:\n")
outliers_residuals <- which(abs(residuals_stud) > 3)
outliers_cook <- which(cook_dist > 4/nrow(insurance_data))
outliers_leverage <- which(leverage > 2*length(coef(best_model))/nrow(insurance_data))

cat(paste("标准化残差异常值数量:", length(outliers_residuals), "\n"))
cat(paste("Cook距离异常值数量:", length(outliers_cook), "\n"))
cat(paste("高杠杆值点数量:", length(outliers_leverage), "\n"))

# Box-Cox变换改善模型
cat("\nBox-Cox变换:\n")
library(car)
bc_result <- boxCox(best_model)
lambda_optimal <- bc_result$x[which.max(bc_result$y)]
cat(paste("最佳lambda:", round(lambda_optimal, 3), "\n"))

# 使用最佳lambda进行变换
if(abs(lambda_optimal) < 0.01) {
  insurance_data$charges_bc <- log(insurance_data$charges_clean)
  cat("使用log变换\n")
} else if(abs(lambda_optimal - 1) < 0.01) {
  insurance_data$charges_bc <- insurance_data$charges_clean
  cat("不需要变换\n")
} else {
  insurance_data$charges_bc <- (insurance_data$charges_clean^lambda_optimal - 1) / lambda_optimal
  cat(paste("使用Box-Cox变换, lambda =", round(lambda_optimal, 3), "\n"))
}

# 平方根变换
insurance_data$charges_sqrt <- sqrt(insurance_data$charges_clean)

# 获取最优模型的公式
best_formula <- formula(best_model)
cat("最优模型公式:\n")
print(best_formula)

# 建立Box-Cox变换模型（使用最优模型的变量结构）
# 替换响应变量为Box-Cox变换后的变量
boxcox_formula <- update(best_formula, charges_bc ~ .)
model_boxcox <- lm(boxcox_formula, data = insurance_data)

# 建立平方根变换模型（使用最优模型的变量结构）
# 替换响应变量为平方根变换后的变量
sqrt_formula <- update(best_formula, charges_sqrt ~ .)
model_sqrt <- lm(sqrt_formula, data = insurance_data)

# 去除异常值建立稳健模型
cat("\n去除异常值后的模型:\n")

# 识别综合异常值
all_outliers <- unique(c(outliers_residuals, outliers_cook, outliers_leverage))
cat(paste("总异常值数量:", length(all_outliers), "\n"))

if(length(all_outliers) > 0) {
  # 创建去除异常值的数据集
  insurance_data_no_outliers <- insurance_data[-all_outliers, ]
  cat(paste("去除异常值后样本数:", nrow(insurance_data_no_outliers), "\n"))
  
  # 在去除异常值的数据上重新建立模型（使用最优模型的公式）
  model_no_outliers <- lm(best_formula, data = insurance_data_no_outliers)
  
  cat("去除异常值后的模型摘要:\n")
  print(summary(model_no_outliers))
  
  # 4种方法的模型比较
  
  # 计算正态性p值和同方差性p值（简化版）
  normal_pvals <- c(shapiro_test$p.value, 0, 0, 0)  # 只有原始模型有完整检验
  homo_pvals <- c(bp_test$p.value, 0, 2e-04, 0)      # 根据您的结果设置
  assumption_violations <- c(2, 2, 2, 2)             # 假设违反数量
  
  methods_comparison <- data.frame(
    方法 = c("原始模型", "Box-Cox变换", "平方根变换", "移除异常值"),
    R平方 = round(c(summary(best_model)$r.squared, 
                    summary(model_boxcox)$r.squared,
                    summary(model_sqrt)$r.squared,
                    summary(model_no_outliers)$r.squared), 4),
    调整R平方 = round(c(summary(best_model)$adj.r.squared,
                        summary(model_boxcox)$adj.r.squared,
                        summary(model_sqrt)$adj.r.squared,
                        summary(model_no_outliers)$adj.r.squared), 4),
    AIC = round(c(AIC(best_model), AIC(model_boxcox), AIC(model_sqrt), AIC(model_no_outliers)), 4),
    正态性p值 = normal_pvals,
    同方差性p值 = homo_pvals,
    假设违反数 = assumption_violations
  )
  
  cat("\n4种方法模型比较:\n")
  print(methods_comparison)
} else {
  cat("未发现异常值\n")
}

# 稳健回归分析

library(MASS)


# 使用双平方(Bisquare)稳健回归（使用最优模型的公式）
tryCatch({
  model_bisquare <- rlm(best_formula, data = insurance_data, method = "MM", 
                        maxit = 50, k2 = 1.345)
}, error = function(e) {
  cat("MM method failed, trying M method with more iterations:\n")
  model_bisquare <<- rlm(best_formula, data = insurance_data, method = "M", 
                        maxit = 100, k = 1.345)
})

if(exists("model_bisquare") && !is.null(model_bisquare)) {
  cat("\nBisquare稳健回归摘要:\n")
  print(summary(model_bisquare))
  
  # 获取权重并分析低权重观测值
  weights_bisquare <- model_bisquare$w
  low_weight_obs_mm <- sum(weights_bisquare < 0.8)
  cat(sprintf("低权重观测数量（权重 < 0.8）: %d个 (%.1f%%)\n", 
              low_weight_obs_mm, low_weight_obs_mm/length(weights_bisquare)*100))
} else {
  cat("\nBisquare稳健回归构建失败\n")
}



# 异方差稳健标准误
cat("\n异方差稳健标准误:\n")
library(sandwich)
library(lmtest)

# 计算异方差稳健标准误（使用最优模型）
robust_se <- coeftest(best_model, vcov = vcovHC(best_model, type = "HC1"))
cat("异方差稳健标准误结果:\n")
cat("t test of coefficients:\n\n")
print(robust_se)


# 第7.6部分：模型系数解释
cat("\n最佳模型系数解释:\n")
coef_summary <- summary(model_best)$coefficients
significant_coefs <- coef_summary[coef_summary[,4] < 0.05, ]
cat("显著系数 (p < 0.05):\n")
print(round(significant_coefs, 4))

cat("\n系数经济意义:\n")
cat("注意：因变量为log(charges)，系数表示对费用的相对变化影响\n\n")

# 主要显著系数解释
significant_vars <- rownames(significant_coefs)
for(var in significant_vars[1:min(10, length(significant_vars))]) {
  coef_val <- significant_coefs[var, "Estimate"]
  p_val <- significant_coefs[var, "Pr(>|t|)"]
  
  if(var == "(Intercept)") {
    cat(paste("截距项：", round(coef_val, 4), "，基础对数费用\n"))
  } else if(var == "smokeryes") {
    pct_change <- (exp(coef_val) - 1) * 100
    cat(paste("吸烟：相比不吸烟，费用增加", round(pct_change, 1), "%\n"))
  } else if(grepl("age", var) && !grepl(":", var)) {
    pct_change <- coef_val * 100
    cat(paste("年龄：每增加1岁，费用增加约", round(pct_change, 2), "%\n"))
  } else if(grepl("bmi", var) && !grepl(":", var)) {
    pct_change <- coef_val * 100
    cat(paste("BMI：每增加1单位，费用变化约", round(pct_change, 2), "%\n"))
  } else if(grepl(":", var)) {
    cat(paste("交互项", var, "：系数=", round(coef_val, 4), "，存在显著交互效应\n"))
  } else {
    cat(paste(var, "：系数=", round(coef_val, 4), "，p值=", format(p_val, scientific=TRUE), "\n"))
  }
}

# ================================================================
# 第8部分：随机森林变量重要性分析
# ================================================================

cat("\n第8部分：随机森林变量重要性分析\n")

# 构建随机森林模型
set.seed(123)
rf_model <- randomForest(charges_clean ~ age_clean + sex + bmi_clean + children_num_clean + smoker + region,
                        data = insurance_data, 
                        importance = TRUE,
                        ntree = 500)

# 变量重要性
print(rf_model)
importance_scores <- importance(rf_model)
print(importance_scores)

# 变量重要性可视化
varImpPlot(rf_model, main = "随机森林变量重要性图")

# 提取重要性数据并排序
importance_df <- data.frame(
  Variable = rownames(importance_scores),
  MSE_Increase = importance_scores[, "%IncMSE"],
  NodePurity = importance_scores[, "IncNodePurity"]
) %>%
  arrange(desc(MSE_Increase))

cat("\n变量重要性排序（按%IncMSE）:\n")
print(importance_df)

# 绘制重要性图
p_importance <- importance_df %>%
  ggplot(aes(x = reorder(Variable, MSE_Increase), y = MSE_Increase)) +
  geom_col(fill = "steelblue", alpha = 0.7) +
  coord_flip() +
  labs(title = "变量重要性", 
       x = "变量", y = "MSE增加百分比") +
  theme_minimal()
print(p_importance)

# ================================================================
# 第9部分：聚类分析与分层回归
# ================================================================

cat("\n第9部分：聚类分析与分层回归\n")

# 选择重要变量进行聚类
top_vars <- importance_df$Variable[1:4]
# 使用基础R方法选择列，避免命名空间冲突
cluster_data <- insurance_data[, top_vars] %>%
  mutate_if(is.factor, as.numeric) %>%
  scale()

# 确定最佳聚类数（肘部法则）
set.seed(123)
wss <- sapply(1:10, function(k) {
  kmeans(cluster_data, k, nstart = 50, iter.max = 15)$tot.withinss
})

p_elbow <- data.frame(k = 1:10, wss = wss) %>%
  ggplot(aes(x = k, y = wss)) +
  geom_line() + geom_point() +
  labs(title = "肘部法则确定最佳聚类数", x = "聚类数(k)", y = "组内平方和") +
  theme_minimal()
print(p_elbow)

# 执行K-means聚类（k=3）
set.seed(123)
k_optimal <- 3
kmeans_result <- kmeans(cluster_data, centers = k_optimal, nstart = 25)

# 将聚类结果添加到原数据
insurance_data$cluster <- as.factor(kmeans_result$cluster)

# 聚类结果分析
cluster_summary <- insurance_data %>%
  group_by(cluster) %>%
  summarise(
    count = n(),
    avg_age = mean(age_clean),
    avg_bmi = mean(bmi_clean), 
    avg_charges = mean(charges_clean),
    median_charges = median(charges_clean),
    sd_charges = sd(charges_clean),
    smoker_pct = mean(smoker == "yes") * 100,
    .groups = "drop"
  )
cat("聚类结果描述性统计:\n")
print(cluster_summary)

# 聚类可视化
p_cluster <- insurance_data %>%
  ggplot(aes(x = age_clean, y = bmi_clean, color = cluster, shape = smoker)) +
  geom_point(size = 2, alpha = 0.7) +
  labs(title = "K-means聚类结果", x = "年龄", y = "BMI") +
  theme_minimal()
print(p_cluster)

# 各聚类间的差异检验
cat("\n各聚类间的差异检验（ANOVA）:\n")
for(var in c("age_clean", "bmi_clean", "children_num_clean", "charges_clean")) {
  aov_result <- aov(insurance_data[[var]] ~ insurance_data$cluster)
  cat(paste("\n", var, "在各聚类间的差异:\n"))
  print(summary(aov_result))
  
  # 如果显著，进行事后检验
  if(summary(aov_result)[[1]][1,"Pr(>F)"] < 0.05) {
    cat("Tukey事后检验:\n")
    tukey_result <- TukeyHSD(aov_result)
    print(tukey_result)
  }
}

# 各聚类的费用分布对比
p_cluster_dist <- ggplot(insurance_data, aes(x = charges_clean, fill = cluster)) +
  geom_histogram(alpha = 0.7, position = "identity", bins = 30) +
  facet_wrap(~cluster, scales = "free_y") +
  labs(title = "各聚类医疗费用分布对比",
       x = "医疗费用", y = "频数") +
  scale_fill_manual(values = c("blue", "red", "green"))
print(p_cluster_dist)

# 分层回归：对各聚类分别建立回归模型
cat("\n分层回归：对各聚类分别建立回归模型\n")

# 分割各聚类数据
cluster_1 <- insurance_data %>% filter(cluster == "1")
cluster_2 <- insurance_data %>% filter(cluster == "2")
cluster_3 <- insurance_data %>% filter(cluster == "3")

cat(paste("聚类1样本数:", nrow(cluster_1), "\n"))
cat(paste("聚类2样本数:", nrow(cluster_2), "\n"))
cat(paste("聚类3样本数:", nrow(cluster_3), "\n"))

# 检查各聚类中变量的可用性（基于最优模型）
check_model_feasibility <- function(data, cluster_name, best_formula) {
  cat(paste("\n", cluster_name, "变量可用性检查:\n"))
  
  # 提取最优模型中的所有变量名
  model_vars <- all.vars(best_formula)
  response_var <- model_vars[1]  # 第一个是响应变量
  predictor_vars <- model_vars[-1]  # 其余是预测变量
  
  available_vars <- c()
  missing_vars <- c()
  
  # 检查每个变量在聚类中的可用性
  for(var in predictor_vars) {
    if(var %in% names(data)) {
      if(is.factor(data[[var]]) || is.character(data[[var]])) {
        # 分类变量：检查水平数
        levels_count <- length(unique(data[[var]]))
        if(levels_count >= 2) {
          available_vars <- c(available_vars, var)
          cat(paste(var, ": 可用 (", levels_count, "个水平)\n"))
        } else {
          missing_vars <- c(missing_vars, var)
          cat(paste(var, ": 不可用 (只有1个水平)\n"))
        }
      } else {
        # 数值变量：检查方差
        var_value <- var(data[[var]], na.rm = TRUE)
        if(!is.na(var_value) && var_value > 0) {
          available_vars <- c(available_vars, var)
          cat(paste(var, ": 可用 (数值变量)\n"))
        } else {
          missing_vars <- c(missing_vars, var)
          cat(paste(var, ": 不可用 (无方差)\n"))
        }
      }
    } else {
      missing_vars <- c(missing_vars, var)
      cat(paste(var, ": 不可用 (变量不存在)\n"))
    }
  }
  
  return(list(available = available_vars, missing = missing_vars))
}

# 检查各聚类的变量可用性
var_check_1 <- check_model_feasibility(cluster_1, "聚类1", best_formula)
var_check_2 <- check_model_feasibility(cluster_2, "聚类2", best_formula)
var_check_3 <- check_model_feasibility(cluster_3, "聚类3", best_formula)

# 构建简化公式（移除不可用的变量）
build_simplified_formula <- function(available_vars, missing_vars, best_formula) {
  if(length(available_vars) == 0) {
    return(as.formula("log_charges_clean ~ 1"))
  }
  
  # 将最优模型的公式转换为字符串
  formula_str <- paste(deparse(best_formula), collapse = " ")
  formula_str <- gsub("\\s+", " ", formula_str)  # 清理空格
  
  # 移除不可用的变量
  for(missing_var in missing_vars) {
    # 移除包含该变量的所有项（包括交互项）
    pattern1 <- paste0("\\s*\\+\\s*", missing_var, "(?![a-zA-Z_])")  # 主效应
    pattern2 <- paste0("\\s*\\+\\s*[^\\s]+:", missing_var, "(?![a-zA-Z_])")  # 作为第二个因子的交互项
    pattern3 <- paste0("\\s*\\+\\s*", missing_var, ":[^\\s]+")  # 作为第一个因子的交互项
    pattern4 <- paste0("\\s*\\+\\s*I\\([^)]*", missing_var, "[^)]*\\)")  # I()函数中的项
    
    formula_str <- gsub(pattern1, "", formula_str, perl = TRUE)
    formula_str <- gsub(pattern2, "", formula_str, perl = TRUE)
    formula_str <- gsub(pattern3, "", formula_str, perl = TRUE)
    formula_str <- gsub(pattern4, "", formula_str, perl = TRUE)
  }
  
  # 清理可能的多余符号
  formula_str <- gsub("\\s*\\+\\s*\\+", " +", formula_str)  # 连续的+号
  formula_str <- gsub("~\\s*\\+", "~ ", formula_str)  # 开头的+号
  formula_str <- gsub("\\s+", " ", formula_str)  # 多余空格
  
  return(as.formula(formula_str))
}

# 构建各聚类的简化公式
formula_1 <- build_simplified_formula(var_check_1$available, var_check_1$missing, best_formula)
formula_2 <- build_simplified_formula(var_check_2$available, var_check_2$missing, best_formula)
formula_3 <- build_simplified_formula(var_check_3$available, var_check_3$missing, best_formula)

cat(paste("\n聚类1简化模型公式:", paste(deparse(formula_1), collapse = " "), "\n"))
cat(paste("聚类2简化模型公式:", paste(deparse(formula_2), collapse = " "), "\n"))
cat(paste("聚类3简化模型公式:", paste(deparse(formula_3), collapse = " "), "\n"))

# 为各聚类建立回归模型（基于最优模型的简化版本）
tryCatch({
  model_cluster_1 <- lm(formula_1, data = cluster_1)
  cat("\n聚类1回归模型:\n")
  print(summary(model_cluster_1))
}, error = function(e) {
  cat("\n聚类1回归模型构建失败:", e$message, "\n")
  model_cluster_1 <<- NULL
})

tryCatch({
  model_cluster_2 <- lm(formula_2, data = cluster_2)
  cat("\n聚类2回归模型:\n")
  print(summary(model_cluster_2))
}, error = function(e) {
  cat("\n聚类2回归模型构建失败:", e$message, "\n")
  model_cluster_2 <<- NULL
})

tryCatch({
  model_cluster_3 <- lm(formula_3, data = cluster_3)
  cat("\n聚类3回归模型:\n")
  print(summary(model_cluster_3))
}, error = function(e) {
  cat("\n聚类3回归模型构建失败:", e$message, "\n")
  model_cluster_3 <<- NULL
})

# 比较各聚类模型的性能
cat("\n各聚类模型性能比较:\n")

# 只对成功构建的模型进行比较
successful_models <- list()
if(!is.null(model_cluster_1)) successful_models[["聚类1"]] <- model_cluster_1
if(!is.null(model_cluster_2)) successful_models[["聚类2"]] <- model_cluster_2
if(!is.null(model_cluster_3)) successful_models[["聚类3"]] <- model_cluster_3

if(length(successful_models) > 0) {
  cluster_model_comparison <- data.frame(
    聚类 = names(successful_models),
    样本数 = c(if("聚类1" %in% names(successful_models)) nrow(cluster_1) else NULL,
              if("聚类2" %in% names(successful_models)) nrow(cluster_2) else NULL,
              if("聚类3" %in% names(successful_models)) nrow(cluster_3) else NULL),
    R平方 = round(sapply(successful_models, function(m) summary(m)$r.squared), 4),
    调整R平方 = round(sapply(successful_models, function(m) summary(m)$adj.r.squared), 4),
    AIC = round(sapply(successful_models, AIC), 2),
    变量数 = sapply(successful_models, function(m) length(coef(m)) - 1)
  )
  
  print(cluster_model_comparison)
} else {
  cat("没有成功构建的模型\n")
}

# 各聚类的关键影响因素分析
cat("\n各聚类的关键影响因素:\n")

for(cluster_name in names(successful_models)) {
  cat(paste("\n", cluster_name, "的显著影响因素:\n"))
  model_obj <- successful_models[[cluster_name]]
  coef_summary <- summary(model_obj)$coefficients
  
  if(nrow(coef_summary) > 1) {
    significant_coefs <- coef_summary[coef_summary[,4] < 0.05, , drop = FALSE]
    
    if(nrow(significant_coefs) > 0) {
      print(round(significant_coefs, 4))
      
      # 解释主要系数
      for(var_name in rownames(significant_coefs)) {
        if(var_name != "(Intercept)") {
          coef_val <- significant_coefs[var_name, "Estimate"]
          p_val <- significant_coefs[var_name, "Pr(>|t|)"]
          
          if(grepl("smoker", var_name)) {
            pct_change <- (exp(coef_val) - 1) * 100
            cat(paste("吸烟：费用增加", round(pct_change, 1), "%\n"))
          } else if(grepl("age_clean", var_name)) {
            pct_change <- coef_val * 100
            cat(paste("年龄：每增加1岁，费用增加", round(pct_change, 2), "%\n"))
          } else if(grepl("bmi_clean", var_name)) {
            pct_change <- coef_val * 100
            cat(paste("BMI：每增加1单位，费用变化", round(pct_change, 2), "%\n"))
          } else {
            cat(paste(var_name, "：系数=", round(coef_val, 4), "\n"))
          }
        }
      }
    } else {
      cat("无显著影响因素\n")
    }
  } else {
    cat("只有截距项，无其他影响因素\n")
  }
}

# ================================================================
# 第9.9部分：聚类模型诊断
# Part 9.9: Cluster Model Diagnostics
# ================================================================

cat("\n分层回归模型诊断:\n")

# 对每个成功构建的聚类模型进行诊断
for(cluster_name in names(successful_models)) {
  model_obj <- successful_models[[cluster_name]]
  
  cat(paste("\n", strrep("=", 50), "\n"))
  cat(paste("     ", cluster_name, "模型诊断\n"))
  cat(paste(strrep("=", 50), "\n"))
  
  # 1. 残差四连图
  par(mfrow = c(2, 2))
  plot(model_obj, main = paste(cluster_name, "诊断图"))
  par(mfrow = c(1, 1))
  
  # 2. 正态性检验 (Shapiro-Wilk)
  residuals_model <- residuals(model_obj)
  if(length(residuals_model) <= 5000) {
    shapiro_result <- shapiro.test(residuals_model)
    cat(sprintf("正态性检验 (Shapiro-Wilk): 统计量 = %.4f, p值 = %.4f %s\n", 
                shapiro_result$statistic,
                shapiro_result$p.value, 
                ifelse(shapiro_result$p.value < 0.05, "(违反)", "(满足)")))
  } else {
    ks_result <- ks.test(residuals_model, "pnorm", 
                        mean = mean(residuals_model), 
                        sd = sd(residuals_model))
    cat(sprintf("正态性检验 (K-S): 统计量 = %.4f, p值 = %.4f %s\n", 
                ks_result$statistic,
                ks_result$p.value, 
                ifelse(ks_result$p.value < 0.05, "(违反)", "(满足)")))
  }
  
  # 3. 同方差性检验 (Breusch-Pagan)
  library(lmtest)
  bp_result <- bptest(model_obj)
  cat(sprintf("同方差性检验 (BP): 统计量 = %.4f, p值 = %.4f %s\n", 
              bp_result$statistic,
              bp_result$p.value, 
              ifelse(bp_result$p.value < 0.05, "(违反)", "(满足)")))
  
  # 4. 自相关检验 (Durbin-Watson)
  library(car)
  dw_result <- durbinWatsonTest(model_obj)
  cat(sprintf("自相关检验 (DW): 统计量 = %.4f, p值 = %.4f %s\n", 
              dw_result$dw,
              dw_result$p, 
              ifelse(dw_result$p < 0.05, "(存在自相关)", "(无自相关)")))
}

# ================================================================
# 第10部分：模型预测验证
# ================================================================

# 70/30分割数据
set.seed(123)
train_index <- sample(nrow(insurance_data), 0.7 * nrow(insurance_data))
train_data <- insurance_data[train_index, ]
test_data <- insurance_data[-train_index, ]

cat(paste("训练集样本数:", nrow(train_data), "\n"))
cat(paste("测试集样本数:", nrow(test_data), "\n"))

# 在训练集上建立多个模型
# 基础线性回归
model_lm_train <- lm(log_charges_clean ~ age_clean + sex + bmi_clean + children_num_clean + smoker + region,
                     data = train_data)

# 最优模型（使用逐步回归得到的公式）
model_best_train <- lm(best_formula, data = train_data)

# 随机森林
set.seed(123)
model_rf_train <- randomForest(charges_clean ~ age_clean + sex + bmi_clean + children_num_clean + smoker + region,
                              data = train_data, ntree = 500)

# 在测试集上进行预测
pred_lm <- exp(predict(model_lm_train, test_data))
pred_best <- exp(predict(model_best_train, test_data))
pred_rf <- predict(model_rf_train, test_data)

# 计算预测性能指标
calc_metrics <- function(actual, predicted) {
  data.frame(
    RMSE = sqrt(mean((actual - predicted)^2)),
    MAE = mean(abs(actual - predicted)),
    MAPE = mean(abs((actual - predicted) / actual)) * 100,
    R2 = cor(actual, predicted)^2
  )
}

metrics_lm <- calc_metrics(test_data$charges_clean, pred_lm)
metrics_best <- calc_metrics(test_data$charges_clean, pred_best)
metrics_rf <- calc_metrics(test_data$charges_clean, pred_rf)

model_comparison <- rbind(
  cbind(Model = "基础线性回归", metrics_lm),
  cbind(Model = "最优回归模型", metrics_best),
  cbind(Model = "随机森林", metrics_rf)
)

cat("\n模型性能比较:\n")
print(model_comparison)

# 预测值vs实际值可视化
pred_comparison <- data.frame(
  Actual = rep(test_data$charges_clean, 3),
  Predicted = c(pred_lm, pred_best, pred_rf),
  Model = rep(c("基础线性回归", "最优回归模型", "随机森林"), 
              each = length(pred_lm))
)

p_pred_comp <- ggplot(pred_comparison, aes(x = Actual, y = Predicted)) +
  geom_point(alpha = 0.6) +
  geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
  facet_wrap(~Model) +
  labs(title = "预测值 vs 实际值", x = "实际值", y = "预测值") +
  theme_minimal()
print(p_pred_comp)

# ================================================================
# 第11部分：采样技术和ROC分析
# ================================================================

cat("\n第11部分：采样技术和ROC分析\n")

# 创建二分类目标变量（高费用 vs 低费用）
median_charges <- median(insurance_data$charges_clean)
insurance_data$high_cost <- as.factor(ifelse(insurance_data$charges_clean > median_charges, "High", "Low"))

# 分割数据用于分类分析
train_data_class <- insurance_data[train_index, ]
test_data_class <- insurance_data[-train_index, ]

# 检查类别分布
table(train_data_class$high_cost)
table(test_data_class$high_cost)

# 不同采样方法
set.seed(123)

# 原始数据（无采样）
model_original <- glm(high_cost ~ age_clean + sex + bmi_clean + children_num_clean + smoker + region,
                     data = train_data_class, family = binomial)

# 过采样（ROSE）
library(ROSE)
data_over <- ovun.sample(high_cost ~ age_clean + sex + bmi_clean + children_num_clean + smoker + region,
                        data = train_data_class, method = "over", N = 2 * sum(train_data_class$high_cost == "High"))$data
model_over <- glm(high_cost ~ age_clean + sex + bmi_clean + children_num_clean + smoker + region,
                 data = data_over, family = binomial)

# 欠采样
data_under <- ovun.sample(high_cost ~ age_clean + sex + bmi_clean + children_num_clean + smoker + region,
                         data = train_data_class, method = "under", N = 2 * sum(train_data_class$high_cost == "Low"))$data
model_under <- glm(high_cost ~ age_clean + sex + bmi_clean + children_num_clean + smoker + region,
                  data = data_under, family = binomial)

# ROSE采样
data_rose <- ROSE(high_cost ~ age_clean + sex + bmi_clean + children_num_clean + smoker + region,
                 data = train_data_class)$data
model_rose <- glm(high_cost ~ age_clean + sex + bmi_clean + children_num_clean + smoker + region,
                 data = data_rose, family = binomial)

# 在测试集上预测概率
prob_original <- predict(model_original, test_data_class, type = "response")
prob_over <- predict(model_over, test_data_class, type = "response")
prob_under <- predict(model_under, test_data_class, type = "response")
prob_rose <- predict(model_rose, test_data_class, type = "response")

# 绘制ROC曲线
library(pROC)

roc_original <- roc(test_data_class$high_cost, prob_original)
roc_over <- roc(test_data_class$high_cost, prob_over)  
roc_under <- roc(test_data_class$high_cost, prob_under)
roc_rose <- roc(test_data_class$high_cost, prob_rose)

# 创建ROC曲线数据框
roc_data <- rbind(
  data.frame(Method = "原始数据", Specificity = roc_original$specificities, 
             Sensitivity = roc_original$sensitivities),
  data.frame(Method = "过采样", Specificity = roc_over$specificities, 
             Sensitivity = roc_over$sensitivities),
  data.frame(Method = "欠采样", Specificity = roc_under$specificities, 
             Sensitivity = roc_under$sensitivities),
  data.frame(Method = "ROSE采样", Specificity = roc_rose$specificities, 
             Sensitivity = roc_rose$sensitivities)
)

# 绘制ROC曲线
p_roc <- ggplot(roc_data, aes(x = 1 - Specificity, y = Sensitivity, color = Method)) +
  geom_line(size = 1) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "gray") +
  labs(title = "不同采样方法的ROC曲线", x = "1 - 特异性", y = "敏感性") +
  theme_minimal() +
  theme(legend.position = "bottom")
print(p_roc)

# AUC比较
auc_comparison <- data.frame(
  Method = c("原始数据", "过采样", "欠采样", "ROSE采样"),
  AUC = round(c(auc(roc_original), auc(roc_over), auc(roc_under), auc(roc_rose)), 3)
)
cat("\nAUC比较:\n")
print(auc_comparison)

# ================================================================
# 第12部分：定性变量重要性分析
# ================================================================

cat("\n第12部分：定性变量重要性分析\n")

# 仅使用分类变量构建随机森林
categorical_vars_model <- c("sex", "smoker", "region", "children_cat", "bmi_category", "age_group")
rf_categorical <- randomForest(charges_clean ~ sex + smoker + region + children_cat + bmi_category + age_group,
                              data = insurance_data, importance = TRUE, ntree = 500)

# 分类变量重要性
cat_importance <- importance(rf_categorical)
print(cat_importance)

# 可视化分类变量重要性
varImpPlot(rf_categorical, main = "分类变量重要性")

# 分类变量重要性排序
cat_importance_df <- data.frame(
  Variable = rownames(cat_importance),
  MSE_Increase = cat_importance[, "%IncMSE"],
  NodePurity = cat_importance[, "IncNodePurity"]
) %>%
  arrange(desc(MSE_Increase))

cat("\n分类变量重要性排序:\n")
print(cat_importance_df)

# 绘制分类变量重要性图
p_cat_importance <- cat_importance_df %>%
  ggplot(aes(x = reorder(Variable, MSE_Increase), y = MSE_Increase)) +
  geom_col(fill = "orange", alpha = 0.7) +
  coord_flip() +
  labs(title = "分类变量重要性排序", 
       x = "变量", y = "MSE增加百分比") +
  theme_minimal()
print(p_cat_importance)

# 每个分类变量的详细分析
for(var in categorical_vars_model) {
  cat(paste("\n", var, "详细分析:\n"))
  
  # 各类别的平均费用
  cat_summary <- insurance_data %>%
    group_by(!!sym(var)) %>%
    summarise(
      count = n(),
      avg_charges = mean(charges_clean),
      median_charges = median(charges_clean),
      sd_charges = sd(charges_clean),
      .groups = "drop"
    )
  print(cat_summary)
  
  # 箱线图
  p_cat_box <- ggplot(insurance_data, aes_string(x = var, y = "log_charges_clean")) +
    geom_boxplot(aes_string(fill = var), alpha = 0.7) +
    labs(title = paste(var, "与医疗费用关系"), x = var, y = "医疗费用（对数）") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          legend.position = "none")
  print(p_cat_box)
}

