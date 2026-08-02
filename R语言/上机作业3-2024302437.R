###实验3
#姓名：郭士豪
#学号：2024302437
#2026年5月15日

library(ggplot2)
library(corrplot)
library(RColorBrewer)

# 1、变量相关性分析：任务一：数据读入与初步探索
house = read.csv("house.csv", header = TRUE)
head(house)
str(house)

#处理缺失值
house_na = sapply(house, function(x) sum(is.na(x)))
if (any(house_na > 0)) {
  house = na.omit(house)
}

mean_price = mean(house$price); sd_price = sd(house$price); median_price = median(house$price)

mean_area = mean(house$area); sd_area = sd(house$area); median_area = median(house$area)

mean_bedrooms = mean(house$bedrooms); sd_bedrooms = sd(house$bedrooms); median_bedrooms = median(house$bedrooms)

mean_age = mean(house$age); sd_age = sd(house$age); median_age = median(house$age)

stats_df = data.frame(
  变量 = c("price", "area", "bedrooms", "age"),
  均值 = c(mean_price, mean_area, mean_bedrooms, mean_age),
  标准差 = c(sd_price, sd_area, sd_bedrooms, sd_age),
  中位数 = c(median_price, median_area, median_bedrooms, median_age)
)
cat("price，area，bedrooms，age的统计量:\n")
print(stats_df)

floor = as.data.frame(table(house$floor, useNA = "ifany"))
subway = as.data.frame(table(house$subway, useNA = "ifany"))
names(floor) = c("楼高", "频数")
names(subway) = c("是否有地铁", "频数")
cat("\nfloor，subway的统计量:\n")
print(floor)
print(subway)

# 1、变量相关性分析：任务二：数据可视化
p1 = ggplot(house, aes(x = price)) +
  geom_histogram(aes(y = after_stat(density)), bins = 50, fill = "skyblue", color = "black", alpha = 0.7) +
  geom_density(color = "red", linewidth = 1) +
  labs(title = "房价分布的直方图和密度曲线", x = "价格", y = "密度") +
  theme_minimal()
print(p1)


p2 = ggplot(house, aes(x = area, y = price)) +
  geom_point(alpha = 0.5, color = "blue") +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(title = "房价与面积的关系", x = "面积（㎡）", y = "价格") +
  theme_minimal()
print(p2)

house$floor = factor(house$floor, levels = c("低", "中", "高"), ordered = TRUE)
p3 = ggplot(house, aes(x = floor, y = price, fill = floor)) +
  geom_boxplot() +
  labs(title = "不同楼层的房价分布", x = "楼层", y = "价格") +
  theme_minimal() +
  theme(legend.position = "none")
print(p3)


house$subway = factor(house$subway, levels = c("否", "是"))
p4 = ggplot(house, aes(x = subway, y = price, fill = subway)) +
  geom_violin(trim = FALSE, alpha = 0.7) +
  geom_boxplot(width = 0.1, fill = "white") + 
  labs(title = "是否近地铁的房价分布", x = "靠近地铁", y = "价格") +
  scale_x_discrete(labels = c("否", "是")) +
  theme_minimal() +
  theme(legend.position = "none")
print(p4)


numeric_cols = house[, c("price", "area", "bedrooms", "age")]
cor_matrix = cor(numeric_cols, use = "complete.obs")
my_pal = colorRampPalette(c("#3A86FF", "#FFFFFF", "#FF9E3A"))(100)
corrplot(cor_matrix, method = "color", type = "upper", tl.col = "black", tl.srt = 45, 
         addCoef.col = "gray30", number.cex = 0.8, title = "数值变量相关系数热图", mar = c(0,0,1,0),
         col = my_pal, col.lim = c(-1,1), bg = "white")


# 1、变量相关性分析：任务三：线性回归建模
house$floor = factor(house$floor, levels = c("低", "中", "高"), ordered = FALSE)
model = lm(price ~ area + bedrooms + age + floor + subway, data = house)
summary(model)


cat("1. 系数含义: 截距为低楼层非地铁房基准价(40.08)；面积每增1㎡房价增2.38；每多1居室增11.11；房龄每增1年降1.06；中/高楼层较底楼层分别溢价8.21和27.83；地铁房溢价20.86。\n")
cat("2. 显著性: 所有自变量的P值均远小于0.05，在0.05水平下全部极其显著。\n")
cat("3. 调整R²: 值为0.961，说明自变量联合解释了房价96.1%的变异，模型拟合极好。\n")

# 1、变量相关性分析：任务四：模型诊断与改进
par(mfrow = c(2, 2))
plot(model)
par(mfrow = c(1, 1))

cooksd = cooks.distance(model)
influential_points = which(cooksd > (4 / nrow(house)))
cat(sprintf("\n使用 Cook's 距离检测到强影响点个数为: %d 个。\n", length(influential_points)))
cat("\n总结: 对房价影响最大的正向因素是房屋面积t_value=36.814，最大的负向因素是房龄t_value=-8.980。\n")

# 2、用户停留时间分析：混合指数分布建模
p_true = 0.3; lambda1_true = 0.5; lambda2_true = 0.05

data = read.csv("visiting_time.csv")
x_data = as.numeric(data$x)
x_data = x_data[!is.na(x_data) & x_data >= 0]

log_likelihood = function(theta, x) {
  p = theta[1]; lambda1 = theta[2]; lambda2 = theta[3]
  if (p <= 0 || p >= 1 || lambda1 <= 0 || lambda2 <= 0) return(-1e10)
  pdf = p * lambda1 * exp(-lambda1 * x) + (1 - p) * lambda2 * exp(-lambda2 * x)
  pdf = pmax(pdf, .Machine$double.eps)
  return(sum(log(pdf)))
}

neg_log_lik = function(theta, x) { -log_likelihood(theta, x) }

init_theta = c(p = 0.5, lambda1 = 0.3, lambda2 = 0.1)
lower = c(0.001, 0.001, 0.001); upper = c(0.999, Inf, Inf)

result = optim(par = init_theta, fn = neg_log_lik, x = x_data, method = "L-BFGS-B", lower = lower, upper = upper)
p_est = result$par[1]; 
lambda1_est = result$par[2]; 
lambda2_est = result$par[3];

cat("\n参数估计对照\n")
cat(sprintf("p       : 真实 = %.3f , 估计 = %.3f\n", p_true, p_est))
cat(sprintf("lambda1 : 真实 = %.3f , 估计 = %.3f (均值=%.2f秒)\n", lambda1_true, lambda1_est, 1/lambda1_est))
cat(sprintf("lambda2 : 真实 = %.3f , 估计 = %.3f (均值=%.2f秒)\n", lambda2_true, lambda2_est, 1/lambda2_est))

hist(x_data, breaks = 50, probability = TRUE, col = "lightblue", main = "混合指数分布拟合效果", xlab = "停留时间 (秒)", ylab = "密度")
curve(p_est * lambda1_est * exp(-lambda1_est * x) + (1 - p_est) * lambda2_est * exp(-lambda2_est * x), add = TRUE, col = "red", lwd = 2, n = 200)
curve(p_true * lambda1_true * exp(-lambda1_true * x) + (1 - p_true) * lambda2_true * exp(-lambda2_true * x), add = TRUE, col = "darkgreen", lwd = 2, lty = 2, n = 200)
legend("topright", legend = c("拟合密度", "真实密度"), col = c("red", "darkgreen"), lty = c(1, 2), lwd = 2, bty = "n")