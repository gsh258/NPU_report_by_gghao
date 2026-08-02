###上机作业
#姓名：郭士豪
#学号：2024302437
#2026年5月27日

library(ggplot2)

# 上机作业：依据中心极限定理，产生模拟数据，连续10000次抽取同一个卡方分布的300个样本，画出10000个平均值的密度曲线图。

# 1. 初始化设置
set.seed(42)
sim_times = 10000  # 迭代10000次以产生10000个平均值
sample_size = 300  # 每次抽取的样本量
df_value = 4       # 设定卡方分布的自由度（可任意指定，这里取4）

# 2. 连续抽取并计算平均值
sample_means = numeric(sim_times)
for (i in 1:sim_times) {
  sample_means[i] = mean(rchisq(sample_size, df = df_value))
}

# 3. 数据整理为数据框
plot_data = data.frame(means = sample_means)

# 4. 绘制密度曲线图
p = ggplot(plot_data, aes(x = means)) +
  geom_histogram(aes(y = after_stat(density)), bins = 50, fill = "lightblue", color = "black", alpha = 0.6) +
  geom_density(color = "red", linewidth = 1) +
  stat_function(fun = dnorm, args = list(mean = df_value, sd = sqrt(2 * df_value / sample_size)), 
                color = "darkgreen", linewidth = 1, linetype = "dashed") +
  labs(title = "卡方分布样本均值的中心极限定理模拟",
       x = "样本平均值",
       y = "密度") +
  theme_minimal()

#打印输出
print(p)
