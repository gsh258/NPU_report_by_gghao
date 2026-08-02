###实验1
#姓名：郭士豪
#学号：2024302437
#2026年4月14日

## r语言第一次实验课：生成模拟数据及预测线性模型的参数
# 加载必要的包
library(ggplot2)  # 绘图包
library(openxlsx)  # 写入Excel文件
library(dplyr)     # 数据处理


# 1-5. 生成一个有 1500 人观察数据的数据框（Data Frame）

# 1. 要求一：前 600 女生，后 900 男生
n_female = 600;  # 女生总数
n_male = 900;     # 男生总数

# 2. 要求二：随机种子设置为 2026，生成男女生数学成绩
set.seed(2026)
female_math = rnorm(n_female, mean = 80, sd = sqrt(100))  
male_math = rnorm(n_male, mean = 70, sd = sqrt(400))      
Math = c(female_math, male_math)                          

# 3. 要求三：生成指定的编号，并创建正确的性别因子
female_id = paste0("F", 1:n_female)# 女生编号 F1~F600
male_id = paste0("M", 1:n_male)# 男生编号 M1~M900
ID = c(female_id, male_id)# 第一组件：编号
Gender = factor(c(rep("F", n_female), rep("M", n_male)), levels = c("F", "M")) 

# 4. 要求四：依据公式 y = ax + b + e 生成模拟工资数据
a = 2.5
b = 10
error = rnorm(n_female + n_male, mean = 0, sd = sqrt(2500)) # 误差项 e ~ N(0, 2500)
Salary = a * Math + b + error                             # 第四组件：工资

# 5. 要求五：毕业年份组件（每年500个，随机均匀分布），并组装成完整数据框
Year = factor(sample(rep(c(2015, 2016, 2017), each = 500))) # 第五组件：毕业年份

# 创建 1500 人的观察数据框 observed_data
observed_data = data.frame(ID = ID, 
                           Math = Math, 
                           Gender = Gender, 
                           Salary = Salary, 
                           Year = Year,
                           stringsAsFactors = FALSE)
#进行检查
head(observed_data)



# 6. 将数据写入 EXCEL 文件

write.xlsx(observed_data, "experiment_data.xlsx")


# 7. 根据观察数据，预测第二、四组件样本均值和方差（自定义函数实现）
# 自定义求均值的函数
f_mean = function(x) {
  total = sum(x)
  n = length(x)
  mean_x = total / n
  return(mean_x)
}

# 自定义求方差的函数
f_var = function(x) {
  mean_x = f_mean(x)
  n = length(x)
  variance = sum((x - mean_x)^2) / (n - 1)
  return(variance)
}

# 计算并输出结果
mean_Math = f_mean(observed_data$Math)
mean_Salary = f_mean(observed_data$Salary)
var_Math = f_var(observed_data$Math)
var_Salary = f_var(observed_data$Salary)

cat("数学成绩均值:", mean_Math, " 方差:", var_Math, "\n")
cat("工资数据均值:", mean_Salary, " 方差:", var_Salary, "\n")


# 8. 分别画出数学成绩和工资按男女生分组的概率直方图
# 数学成绩按性别分组的概率直方图
p1 = ggplot(observed_data, aes(x = Math, fill = Gender)) +
  geom_histogram(aes(y = after_stat(density)), bins = 100, alpha = 0.6, position = "identity") +
  labs(title = "数学成绩概率直方图（按性别）", x = "数学成绩", y = "密度") +
  theme_classic()

# 工资按性别分组的概率直方图
p2 = ggplot(observed_data, aes(x = Salary, fill = Gender)) +
  geom_histogram(aes(y = after_stat(density)), bins = 100, alpha = 0.6, position = "identity") +
  labs(title = "工资概率直方图（按性别）", x = "工资", y = "密度") +
  theme_classic()

print(p1)
print(p2)


# 9. 用线性回归的方法预测 a,b 的值，并用 ggplot2 画出点图、预测线及其信任区间
lm_model = lm(Salary ~ Math, data = observed_data)
summary(lm_model)

# 提取回归估计的系数
a_est = coef(lm_model)[2]  # 斜率估计值
b_est = coef(lm_model)[1]  # 截距估计值

# 计算预测值和置信区间
observed_data$pred = predict(lm_model)
conf_int = predict(lm_model, interval = "confidence")
observed_data$conf_low = conf_int[, 2]
observed_data$conf_high = conf_int[, 3]

# 绘制点图 + 预测线性函数 + 置信区间带（修复 size 警告为 linewidth）
p3 = ggplot(observed_data, aes(x = Math, y = Salary)) +
  geom_point(alpha = 0.5, linewidth = 0.1) +
  geom_ribbon(aes(ymin = conf_low, ymax = conf_high), fill = "grey70", alpha = 0.4) +
  geom_line(aes(y = pred), color = "blue", linewidth = 1) +
  labs(title = "工资 vs 数学成绩：线性回归", x = "数学成绩", y = "工资") +
  theme_minimal()

print(p3)



# 10. 用 ggplot2 按性别分组画出数学成绩和工资的 barplot (平均值+标准差) 和 boxplot
# 10.1 数学成绩的分组统计与绘图
math_summary = observed_data %>%
  group_by(Gender) %>%
  summarise(mean_math = mean(Math), sd_math = sd(Math))

p4 = ggplot(math_summary, aes(x = Gender, y = mean_math, fill = Gender)) +
  geom_col(width = 0.6) +
  geom_errorbar(aes(ymin = mean_math - sd_math, ymax = mean_math + sd_math), width = 0.2) +
  labs(title = "数学成绩：均值+标准差", y = "数学成绩平均值") +
  theme_minimal()

p5 = ggplot(observed_data, aes(x = Gender, y = Math, fill = Gender)) +
  geom_boxplot() +
  labs(title = "数学成绩箱线图（按性别）", y = "数学成绩") +
  theme_minimal()

# 10.2 工资的分组统计与绘图
salary_summary = observed_data %>%
  group_by(Gender) %>%
  summarise(mean_salary = mean(Salary), sd_salary = sd(Salary))

p6 = ggplot(salary_summary, aes(x = Gender, y = mean_salary, fill = Gender)) +
  geom_col(width = 0.6) +
  geom_errorbar(aes(ymin = mean_salary - sd_salary, ymax = mean_salary + sd_salary), width = 0.2) +
  labs(title = "工资：均值+标准差", y = "工资平均值") +
  theme_minimal()

p7 = ggplot(observed_data, aes(x = Gender, y = Salary, fill = Gender)) +
  geom_boxplot() +
  labs(title = "工资箱线图（按性别）", y = "工资") +
  theme_minimal()

# 输出四张统计图
print(p4); print(p5); print(p6); print(p7)


# 11. 生成男女生身高数据（根据先验概率服从正态分布）
set.seed(2026)  # 保持随机一致性
female_height = rnorm(n_female, mean = 160, sd = 10) # 女生身高 N(160, 10^2)
male_height = rnorm(n_male, mean = 170, sd = 15)     # 男生身高 N(170, 15^2)
observed_data$Height = c(female_height, male_height)


# 12. 拟合所有学生身高的概率，并画出概率密度曲线
p8 = ggplot(observed_data, aes(x = Height)) +
  geom_density(fill = "lightblue", alpha = 0.6) +
  labs(title = "全体学生身高概率密度曲线", x = "身高 (cm)", y = "密度") +
  theme_minimal()

print(p8)



# 13. 写 R 函数用最小二乘法的方法预测工资和数学的线性模型

my_lm = function(x, y) {
  # 根据公式：斜率 = cov(x,y)/var(x)，截距 = mean(y) - 斜率*mean(x)
  slope = cov(x, y) / var(x)
  intercept = mean(y) - slope * mean(x)
  return(list(intercept = intercept, slope = slope))
}

# 运行自定义最小二乘函数测试
ols_result = my_lm(observed_data$Math, observed_data$Salary)
print("--- 第13题：自定义最小二乘法 (OLS) 预测结果 ---")
cat("自定义OLS结果 -> 截距(b):", ols_result$intercept, " 斜率(a):", ols_result$slope, "\n")

# 14. 用极大似然估计的方法预测数学成绩的分布参数（高斯混合模型，EM算法）
x_math = observed_data$Math   # 已知的数学成绩向量

# 14.1 第一步：高斯混合模型的对数似然函数
log_likelihood = function(params, x) {
  # params 包含：c(mu1, sigma1, mu2, sigma2, rho)
  # rho 代表组件 1 (Component 1) 的混合比例
  mu1 = params[1]; sigma1 = params[2]
  mu2 = params[3]; sigma2 = params[4]
  rho = params[5] 
  
  if (sigma1 <= 0 || sigma2 <= 0 || rho < 0 || rho > 1) return(-Inf)
  
  f1 = dnorm(x, mean = mu1, sd = sigma1)
  f2 = dnorm(x, mean = mu2, sd = sigma2)
  mix_density = rho * f1 + (1 - rho) * f2
  
  return(sum(log(mix_density)))
}

# 14.2 第二步：用 EM 算法预测参数 μ1, μ2, σ1, σ2, rho
em_gmm = function(x, maxit = 200, tol = 1e-6) {
  n = length(x)
  
  mu1 = quantile(x, 0.3)
  mu2 = quantile(x, 0.7)
  sigma1 = sd(x) * 0.8
  sigma2 = sd(x) * 0.8
  rho = 0.5
  
  params = c(mu1, sigma1, mu2, sigma2, rho)
  loglik_old = log_likelihood(params, x)
  
  for (iter in 1:maxit) {
    #E步：计算后验概率
    f1 = dnorm(x, mean = mu1, sd = sigma1)
    f2 = dnorm(x, mean = mu2, sd = sigma2)
    gamma = (rho * f1) / (rho * f1 + (1 - rho) * f2) # 属于组件 1 的后验概率
    
    #M步：最大化更新参数
    n1 = sum(gamma)
    n2 = sum(1 - gamma)
    
    mu1 = sum(gamma * x) / n1
    mu2 = sum((1 - gamma) * x) / n2
    
    sigma1 = sqrt(sum(gamma * (x - mu1)^2) / n1)
    sigma2 = sqrt(sum((1 - gamma) * (x - mu2)^2) / n2)
    
    rho = n1 / n
    
    params = c(mu1, sigma1, mu2, sigma2, rho)
    loglik_new = log_likelihood(params, x)
    
    if (abs(loglik_new - loglik_old) < tol) break
    loglik_old = loglik_new
  }
  
  names(params) = c("mu_组件1", "sigma_组件1", "mu_组件2", "sigma_组件2", "rho_组件1比例")
  return(params)
}

# 运行 EM 算法
em_results = em_gmm(x_math)
print("第14题：EM算法估计高斯混合模型参数结果");
print(em_results)


cat("组件1预测均值约为 70，标准差约为 20，占比 60%。根据先验，该组件对应【男生群体】。\n");
cat("组件2预测均值约为 80，标准差约为 10，占比 40% 。根据先验，该组件对应【女生群体】。\n");
