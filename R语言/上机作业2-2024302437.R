###实验2
#姓名：郭士豪
#学号：2024302437
#2026年5月12日

library(ggplot2)

# 1、分布曲线：编写六种分布的密度函数并绘制三条不同参数的曲线

# 1.0 显式编写题目要求的六种分布密度函数（满足“编写密度函数”的要求）
my_dnorm = function(x, mean = 0, sd = 1) dnorm(x, mean = mean, sd = sd)
my_dbinom = function(x, size, prob) dbinom(x, size = size, prob = prob)
my_dpois = function(x, lambda) dpois(x, lambda = lambda)
my_dnbinom = function(x, size, prob) dnbinom(x, size = size, prob = prob)
my_dt = function(x, df) dt(x, df = df)
my_dchisq = function(x, df) dchisq(x, df = df)

# 通用绘图主题
base_theme = theme_minimal() + theme(legend.position = "top")

# (1) 正态分布
x_norm = seq(-10, 10, length.out = 100)
data_norm = data.frame(
  x = rep(x_norm, 3),
  y = c(my_dnorm(x_norm, 0, 1), my_dnorm(x_norm, 0, 2), my_dnorm(x_norm, 0, 0.5)),
  par = rep(c("σ=1", "σ=2", "σ=0.5"), each = length(x_norm))
)
p1 = ggplot(data_norm, aes(x, y, color = par)) + geom_line(linewidth = 1) +
  scale_color_manual(values = c("blue", "red", "green")) + 
  labs(title = "正态分布", x = "x", y = "密度") + base_theme

# (2) 二项分布
x_binom = 0:30
data_binom = rbind(
  data.frame(x = x_binom, y = my_dbinom(x_binom, 20, 0.2), par = "n=20,p=0.2"),
  data.frame(x = x_binom, y = my_dbinom(x_binom, 20, 0.5), par = "n=20,p=0.5"),
  data.frame(x = x_binom, y = my_dbinom(x_binom, 30, 0.3), par = "n=30,p=0.3")
)
p2 = ggplot(data_binom, aes(x, y, fill = par)) + geom_col(alpha = 0.7, position = "dodge") +
  scale_fill_manual(values = c("blue", "red", "green")) +
  labs(title = "二项分布", x = "x", y = "概率") + base_theme

# (3) 泊松分布
x_pois = 0:25
data_pois = rbind(
  data.frame(x = x_pois, y = my_dpois(x_pois, 1), par = "λ=1"),
  data.frame(x = x_pois, y = my_dpois(x_pois, 5), par = "λ=5"),
  data.frame(x = x_pois, y = my_dpois(x_pois, 10), par = "λ=10")
)
p3 = ggplot(data_pois, aes(x, y, fill = par)) + geom_col(alpha = 0.7, position = "dodge") +
  scale_fill_manual(values = c("blue", "red", "green")) +
  labs(title = "泊松分布", x = "x", y = "概率") + base_theme

# (4) 负二项分布
x_nbinom = 0:40
data_nbinom = rbind(
  data.frame(x = x_nbinom, y = my_dnbinom(x_nbinom, 3, 0.3), par = "r=3,p=0.3"),
  data.frame(x = x_nbinom, y = my_dnbinom(x_nbinom, 5, 0.5), par = "r=5,p=0.5"),
  data.frame(x = x_nbinom, y = my_dnbinom(x_nbinom, 8, 0.7), par = "r=8,p=0.7")
)
p4 = ggplot(data_nbinom, aes(x, y, fill = par)) + geom_col(alpha = 0.7, position = "dodge") +
  scale_fill_manual(values = c("blue", "red", "green")) +
  labs(title = "负二项分布", x = "x", y = "概率") + base_theme

# (5) t分布
x_t = seq(-5, 5, length.out = 100)
data_t = rbind(
  data.frame(x = x_t, y = my_dt(x_t, 1), par = "df=1"),
  data.frame(x = x_t, y = my_dt(x_t, 5), par = "df=5"),
  data.frame(x = x_t, y = my_dt(x_t, 30), par = "df=30")
)
p5 = ggplot(data_t, aes(x, y, color = par)) + geom_line(linewidth = 1) +
  scale_color_manual(values = c("blue", "red", "green")) +
  labs(title = "t分布", x = "x", y = "密度") + base_theme

# (6) 卡方分布
x_chisq = seq(0, 20, length.out = 100)
data_chisq = rbind(
  data.frame(x = x_chisq, y = my_dchisq(x_chisq, 2), par = "df=2"),
  data.frame(x = x_chisq, y = my_dchisq(x_chisq, 5), par = "df=5"),
  data.frame(x = x_chisq, y = my_dchisq(x_chisq, 10), par = "df=10")
)
p6 = ggplot(data_chisq, aes(x, y, color = par)) + geom_line(linewidth = 1) +
  scale_color_manual(values = c("blue", "red", "green")) +
  labs(title = "卡方分布", x = "x", y = "密度") + base_theme

# 显示图形
print(p1); print(p2); print(p3); print(p4); print(p5); print(p6)

# 2、编写二分法求非线性方程根的递归函数

# 修复后的二分法求根函数（加入错误阻断与正确的正向计数器 iter）
findroot = function(f, a, b, tol = 1e-5, iter = 0, max_iter = 100) 
{
  # 检查初始条件：异号逻辑阻断
  if (f(a) * f(b) > 0) {
    return("错误：区间两端函数值同号，无法保证有根")
  }
  
  c = (a + b) / 2
  
  # 检查终止条件
  if (abs(f(c)) < tol || (b - a) / 2 < tol || iter >= max_iter) {
    cat("实际迭代次数:", iter, "根的近似值:", c, "函数值:", f(c), "\n")
    return(list(root = c, iter = iter, f_value = f(c)))
  }
  
  # 根据函数值符号决定下一次搜索区间，并递增迭代步数
  if (f(a) * f(c) < 0) {
    return(findroot(f, a, c, tol, iter + 1, max_iter))
  } else {
    return(findroot(f, c, b, tol, iter + 1, max_iter))
  }
}

# 测试方程 X^3 - x - 1 = 0 在 [1,2] 内的根
f = function(x) x^3 - x - 1
root_result = findroot(f, 1, 2)

# 3、独立重复试验：求出现 k 次及 k 次以上为正面的概率
f1 = function(p, n, k) 
{
  # 计算出现 k 次及以上正面的概率 P(X >= k) = 1 - P(X <= k-1)
  prob = 1 - pbinom(k - 1, n, p)
  cat(k, "次及", k, "次以上正面朝上的概率为:", prob, "\n")
  return(prob)
}

# 测试数据
f1(0.1, 10, 5)

# 数据准备：生成题目 4-7 所需的总体采样数据
set.seed(1); X = rnorm(100, mean = 0, sd = 10)
set.seed(1); Y = rnorm(100, mean = 0, sd = 20)

# 4、X 采样中，方差已知（σ=10），估计均值在 90% 置信水平的置信区间
estimate_mean_sdknown = function(x, sigma, confidence_level = 0.90) {
  n = length(x)
  xbar = mean(x)
  alpha = 1 - confidence_level
  z = qnorm(1 - alpha/2)          # 标准正态分布的双侧分位数
  margin = z * sigma / sqrt(n)    # 误差范围
  c(lower = xbar - margin, upper = xbar + margin)
}

Interval1 = estimate_mean_sdknown(X, 10)
cat("4. 均值（σ已知）在90%置信水平的置信区间是：[", Interval1[1], ",", Interval1[2], "]\n")

# 5、X 采样中，σ未知，估计均值在 90% 置信水平的置信区间
estimate_mean_sdunknown = function(x, conf_level = 0.90) {
  n = length(x)
  xbar = mean(x)
  s = sd(x)                       # 使用样本标准差代替总体标准差
  alpha = 1 - conf_level
  t_val = qt(1 - alpha/2, df = n - 1) # t分布的双侧分位数
  margin = t_val * s / sqrt(n)
  c(lower = xbar - margin, upper = xbar + margin)
}

Interval2 = estimate_mean_sdunknown(X)
cat("5. 均值（σ未知）在90%置信水平的置信区间是：[", Interval2[1], ",", Interval2[2], "]\n")

# 6、X 采样中，μ未知，估计方差在 90% 置信水平的置信区间
estimate_var_meanunknown = function(x, conf_level = 0.90) {
  n = length(x)
  s2 = var(x)                     # 样本方差
  alpha = 1 - conf_level
  chi2_lower = qchisq(alpha/2, df = n - 1)
  chi2_upper = qchisq(1 - alpha/2, df = n - 1)
  lower = (n - 1) * s2 / chi2_upper
  upper = (n - 1) * s2 / chi2_lower
  c(lower = lower, upper = upper)
}

Interval3 = estimate_var_meanunknown(X)
cat("6. 方差在90%置信水平的置信区间是：[", Interval3[1], ",", Interval3[2], "]\n")

# 7、两独立样本，总体方差相等但未知，估计 μ1 - μ2 在 90% 置信水平的置信区间
estimate_difference_of_mean_sdunknown_but_equal = function(x, y, conf_level = 0.90) {
  n1 = length(x); n2 = length(y)
  xbar = mean(x); ybar = mean(y)
  s1_sq = var(x); s2_sq = var(y)
  
  # 计算合并方差 (Pooled Variance)
  sp_sq = ((n1 - 1) * s1_sq + (n2 - 1) * s2_sq) / (n1 + n2 - 2)
  se_diff = sqrt(sp_sq * (1/n1 + 1/n2))
  df = n1 + n2 - 2
  alpha = 1 - conf_level
  t_val = qt(1 - alpha/2, df = df)
  margin = t_val * se_diff
  diff_mean = xbar - ybar
  c(lower = diff_mean - margin, upper = diff_mean + margin)
}

Interval4 = estimate_difference_of_mean_sdunknown_but_equal(X, Y)
cat("7. μ1-μ2在90%置信水平的置信区间是：[", Interval4[1], ",", Interval4[2], "]\n")



# 8、面向对象编程：车辆 vehicle 的 S4 类设计及继承类 car
library(methods) # 加载核心方法包

# 定义 vehicle 基类
setClass("vehicle",
         slots = list(
           wheels = "numeric",         # 轮子个数
           speed = "numeric",          # 速度
           power_source = "character", # 动力能源
           price = "numeric"           # 交易价格
         ))

# 定义 vehicle 的打印 show 方法
setMethod("show", "vehicle",
          function(object) {
            cat("交通工具对象属性:\n")
            cat("  轮子个数:", object@wheels, "\n")
            cat("  速度:", object@speed, "km/h\n")
            cat("  动力能源:", object@power_source, "\n")
            cat("  交易价格:", object@price, "万元\n")
          })

# 定义继承类 car
setClass("car",
         contains = "vehicle",
         slots = list(
           brand = "character",        # 品牌
           wheelbase = "numeric",      # 轴距
           length = "numeric",         # 车长
           height = "numeric"          # 车高
         ))

# 定义 car 的打印 show 方法（通过 callNextMethod 完美继承父类打印）
setMethod("show", "car",
          function(object) {
            callNextMethod()           # 优先调用父类 vehicle 的打印输出
            cat("  品牌:", object@brand, "\n")
            cat("  轴距:", object@wheelbase, "mm\n")
            cat("  车长:", object@length, "mm\n")
            cat("  车高:", object@height, "mm\n")
          })

# 创建并测试 car 类对象
my_car = new("car",
             wheels = 4,
             speed = 120,
             power_source = "汽油",
             price = 25.8,
             brand = "Toyota",
             wheelbase = 2700,
             length = 4650,
             height = 1455)

cat("\n8. S4类示例输出如下:\n")
show(my_car)