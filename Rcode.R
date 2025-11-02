
rm(list = ls())
mytheme <- theme_bw() +
  theme(
    axis.text = element_text(size = 14, colour = "black"),
    axis.title = element_text(size = 16, colour = "black"),
    text = element_text(size = 16, colour = "black"),
    legend.title = element_blank(),
    legend.box.background = element_blank(),
    strip.background = element_blank(), strip.placement = "in",
    strip.text = element_text(size = 16),
    legend.background = element_rect(fill = "transparent", color = NA)
    #legend.position = c(0.80, 0.85)
  ) 

## read csv
df <- read.csv("E:\\Rdata\\咸鱼\\植物标准样地列表.csv", head = T, fileEncoding = "GBK")
names(df)
str(df)

df$入侵物种名称
unique(df$入侵物种名称)

df$海拔



ggplot(df, aes(x = 经度, y = 纬度)) +
  geom_point(colour = "red", size = 2.5) +
  scale_colour_gradientn(colours = terrain.colors(15)) +
  ylab("Y coordinate (m)") +
  xlab("X coordinate (m)") +
  mytheme


#define group
library(dplyr)

df <- df %>%
  mutate(海拔组 = case_when(
    海拔 < 150 ~ "低海拔组",
    海拔 >= 150 & 海拔 <= 250 ~ "中海拔组",
    海拔 > 250 ~ "高海拔组"
  ))

df


## 统计分析

model1 <- lm(样方盖度比平均值~海拔, data = df)
summary(model1)  

shapiro.test(residuals(model1))


####数据符合正态分布  因此  用pearson的方法
cor.test(df$样方盖度比平均值, df$海拔, method = "pearson")  
  
cor.test(df$样方盖度比平均值, df$海拔, method = "spearman")  

library(ggplot2)

ggplot(df, aes(x = 海拔, y = 样方盖度比平均值)) +
  geom_point(size = 2, color = "blue") +        
  geom_smooth(method = "lm", se = TRUE, color = "red", fill = "red", alpha = 0.16) +  # 线性趋势线
  mytheme +
  labs(x = "海拔 (m)",
       y = "样方盖度比平均值") +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold")
  )

## 每个物种在不同海拔出现的频次如何？
freq_table <- df %>%
  group_by(入侵物种名称, 海拔组) %>%
  summarise(出现频次 = n()) %>%
  arrange(入侵物种名称, 海拔组)

freq_table


table_by_alt <- table(df$入侵物种名称, df$海拔组)
table_by_alt


chisq.test(table_by_alt)

##发现物种分布与海拔组不独立（即：不同海拔的物种组成显著不同）

df <- df %>%
  mutate(简化生境类型 = case_when(
    生境类型 %in% c("旱地", "水田", "水浇地") ~ "农业生境",
    生境类型 %in% c("坑塘", "坑塘,其他水域") ~ "水体生境",
    生境类型 %in% c("农村道路") ~ "道路生境",
    TRUE ~ "其他"
  ))


table(df$简化生境类型)

df$简化生境类型 <- factor(df$简化生境类型,
                    levels = c("农业生境", "水体生境", "道路生境", "其他"),
                    ordered = TRUE)

ggplot(df, aes(x = 简化生境类型, y = 样方盖度比平均值)) + geom_boxplot() + mytheme


model2 <- lm(样方盖度比平均值 ~ 简化生境类型 * 海拔组, data = df)
anova(model2)


library(viridis)

ggplot(df, aes(x = 海拔组, 
                 y = 入侵物种名称, 
                 fill = 样方盖度比平均值)) +
  geom_tile(color = "white", linewidth = 0.3) +  # 添加白色分隔线
  scale_fill_viridis_c(option = "D", direction = 1,
                       name = "相对盖度") +
  theme_minimal(base_size = 12) +
  labs(x = "",
       y = "入侵物种",
       title = "") +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank(),
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5)
  )
