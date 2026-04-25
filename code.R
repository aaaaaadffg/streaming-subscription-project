rm(list = ls())

setwd("~/Documents/我的文章/项目/art/project")

library(readxl)
library(dplyr)
library(ggplot2)
library(writexl)
library(broom)

# Read the data
file_path <- "357422740_按文本_大学生视频流媒体服务持续订阅意向调研_197_195.xlsx"

raw <- read_excel(file_path)

# Select variables and rename them
dat <- raw %>%
  transmute(
    student = `1、您目前是否为在校大学生？`,
    used_streaming = `2、您过去12个月内是否使用过视频流媒体服务？`,
    paid_subscription_12m = `3、您过去12个月内是否曾付费订阅过至少一种视频流媒体会员服务？`,
    gender = `4、您的性别是？`,
    study_stage = `5、您目前所处的学习阶段是？`,
    weekly_use_time = `6、您平均每周使用视频流媒体平台的时长大约是？`,
    current_subscription = `7、您目前是否正在付费订阅某个视频流媒体会员？`,
    platform = `8、您目前或过去订阅时间最长的视频流媒体平台是？`,
    
    cq1 = `9、该视频流媒体平台提供的内容整体质量较高。`,
    cq2 = `10、该平台上的影视/视频内容能够满足我的观看需求。`,
    cq3 = `11、该平台提供的内容更新频率让我满意。`,
    cq4 = `12、与其他平台相比，该平台的独家内容更具吸引力。`,
    
    sc1 = `13、我认为该平台的界面操作简单易懂。`,
    sc2 = `14、我可以很方便地在该平台上找到自己想看的内容。`,
    sc3 = `15、该平台在不同设备上的使用体验较为流畅。`,
    sc4 = `16、整体而言，使用该平台观看视频是方便的。`,
    
    pf1 = `17、该平台提供的内容和服务与其价格是相匹配的。`,
    pf2 = `18、该平台定价公平，收费规则（如自动续费、超前点映）清晰透明，不存在“价格陷阱”或误导性收费`,
    pf3 = `19、与其他平台相比，我觉得该平台的价格是合理的`,
    
    recommend = `20、我愿意向身边的朋友推荐该平台的会员订阅服务`,
    continue_intention = `21、如果条件允许，我愿意在当前订阅到期后继续续费。`
  )

# Recode the ordinal variable and Likert-scale variables
dat2 <- dat %>%
  mutate(
    weekly_use_time = factor(
      weekly_use_time,
      levels = c("少于2小时", "2–5小时", "6–10小时", "11–15小时", "15小时以上"),
      ordered = TRUE
    ),
    cq1 = as.numeric(cq1),
    cq2 = as.numeric(cq2),
    cq3 = as.numeric(cq3),
    cq4 = as.numeric(cq4),
    sc1 = as.numeric(sc1),
    sc2 = as.numeric(sc2),
    sc3 = as.numeric(sc3),
    sc4 = as.numeric(sc4),
    pf1 = as.numeric(pf1),
    pf2 = as.numeric(pf2),
    pf3 = as.numeric(pf3),
    recommend = as.numeric(recommend),
    continue_intention = as.numeric(continue_intention)
  )

# Keep the final analysis sample
data_use <- dat2 %>%
  filter(student == "是") %>%
  filter(used_streaming == "是") %>%
  filter(!is.na(continue_intention))

# Create core scale variables
data_score <- data_use %>%
  mutate(
    content_quality = (cq1 + cq2 + cq3 + cq4) / 4,
    system_convenience = (sc1 + sc2 + sc3 + sc4) / 4,
    price_fairness = (pf1 + pf2 + pf3) / 3
  )

# Reliability and validity check

library(psych)

# Select scale items
scale_items <- data_score %>%
  select(
    cq1, cq2, cq3, cq4,
    sc1, sc2, sc3, sc4,
    pf1, pf2, pf3
  )

# Reliability check: Cronbach's alpha
alpha_content <- psych::alpha(data_score %>% select(cq1, cq2, cq3, cq4))
alpha_system <- psych::alpha(data_score %>% select(sc1, sc2, sc3, sc4))
alpha_price <- psych::alpha(data_score %>% select(pf1, pf2, pf3))
alpha_all <- psych::alpha(scale_items)

reliability_table <- data.frame(
  Scale = c(
    "Content quality",
    "System convenience",
    "Price fairness",
    "All scale items"
  ),
  Items = c(4, 4, 3, 11),
  Cronbach_alpha = c(
    alpha_content$total$raw_alpha,
    alpha_system$total$raw_alpha,
    alpha_price$total$raw_alpha,
    alpha_all$total$raw_alpha
  )
)

reliability_table$Cronbach_alpha <- round(reliability_table$Cronbach_alpha, 3)

print(reliability_table)

# Validity check: KMO and Bartlett's test
kmo_result <- KMO(scale_items)

bartlett_result <- cortest.bartlett(
  cor(scale_items, use = "pairwise.complete.obs"),
  n = nrow(scale_items)
)

validity_table <- data.frame(
  Test = c("KMO", "Bartlett's test of sphericity"),
  Statistic = c(
    kmo_result$MSA,
    bartlett_result$chisq
  ),
  df = c(
    NA,
    bartlett_result$df
  ),
  p_value = c(
    NA,
    bartlett_result$p.value
  )
)

validity_table$Statistic <- round(validity_table$Statistic, 3)
validity_table$p_value <- round(validity_table$p_value, 4)

print(validity_table)

# Descriptive statistics for the four core variables
core_summary <- data.frame(
  Variable = c(
    "Content quality",
    "System convenience",
    "Price fairness",
    "Continued subscription intention"
  ),
  N = c(
    sum(!is.na(data_score$content_quality)),
    sum(!is.na(data_score$system_convenience)),
    sum(!is.na(data_score$price_fairness)),
    sum(!is.na(data_score$continue_intention))
  ),
  Mean = c(
    mean(data_score$content_quality, na.rm = TRUE),
    mean(data_score$system_convenience, na.rm = TRUE),
    mean(data_score$price_fairness, na.rm = TRUE),
    mean(data_score$continue_intention, na.rm = TRUE)
  ),
  Median = c(
    median(data_score$content_quality, na.rm = TRUE),
    median(data_score$system_convenience, na.rm = TRUE),
    median(data_score$price_fairness, na.rm = TRUE),
    median(data_score$continue_intention, na.rm = TRUE)
  ),
  SD = c(
    sd(data_score$content_quality, na.rm = TRUE),
    sd(data_score$system_convenience, na.rm = TRUE),
    sd(data_score$price_fairness, na.rm = TRUE),
    sd(data_score$continue_intention, na.rm = TRUE)
  )
)

core_summary$Mean <- round(core_summary$Mean, 2)
core_summary$Median <- round(core_summary$Median, 2)
core_summary$SD <- round(core_summary$SD, 2)

print(core_summary)

# Distribution plot of continued subscription intention
p_continue <- ggplot(data_score, aes(x = continue_intention)) +
  geom_bar() +
  labs(
    title = "Distribution of continued subscription intention",
    x = "Continued subscription intention",
    y = "Count"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(size = 24, face = "bold"),
    axis.title = element_text(size = 23),
    axis.text = element_text(size = 21)
  )

ggsave("figure_continue_intention_distribution.png", p_continue, width = 7, height = 5, dpi = 300)

# Spearman correlation analysis
cor_content <- cor.test(data_score$content_quality, data_score$continue_intention, method = "spearman")
cor_system <- cor.test(data_score$system_convenience, data_score$continue_intention, method = "spearman")
cor_price <- cor.test(data_score$price_fairness, data_score$continue_intention, method = "spearman")

spearman_table <- data.frame(
  Variable = c("Content quality", "System convenience", "Price fairness"),
  Spearman_rho = c(
    cor_content$estimate,
    cor_system$estimate,
    cor_price$estimate
  ),
  P_value = c(
    cor_content$p.value,
    cor_system$p.value,
    cor_price$p.value
  )
)

spearman_table$Spearman_rho <- round(spearman_table$Spearman_rho, 3)
spearman_table$P_value <- round(spearman_table$P_value, 4)

print(spearman_table)

# Spearman correlation heatmap
cor_data <- data_score %>%
  select(content_quality, system_convenience, price_fairness, continue_intention)

cor_matrix <- cor(cor_data, method = "spearman", use = "complete.obs")

cor_plot_data <- as.data.frame(as.table(cor_matrix))

names(cor_plot_data) <- c("Variable_1", "Variable_2", "Correlation")

p_cor <- ggplot(cor_plot_data, aes(x = Variable_1, y = Variable_2, fill = Correlation)) +
  geom_tile() +
  geom_text(aes(label = round(Correlation, 2)), size = 13) +
  labs(
    title = "Spearman correlation heatmap",
    x = "",
    y = "",
    fill = "rho"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(size = 34, face = "bold"),
    axis.title = element_text(size = 31),
    axis.text = element_text(size = 29),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 29),
    axis.text.y = element_text(size = 29),
    legend.title = element_text(size = 29),
    legend.text = element_text(size = 28)
  )

ggsave("figure_spearman_correlation_heatmap.png", p_cor, width = 7, height = 6, dpi = 300)

# Single-predictor linear models
model1 <- lm(continue_intention ~ content_quality, data = data_score)
model2 <- lm(continue_intention ~ system_convenience, data = data_score)
model3 <- lm(continue_intention ~ price_fairness, data = data_score)

model1_table <- tidy(model1) %>%
  mutate(Model = "Model 1: Content quality")

model2_table <- tidy(model2) %>%
  mutate(Model = "Model 2: System convenience")

model3_table <- tidy(model3) %>%
  mutate(Model = "Model 3: Price fairness")

single_model_table <- bind_rows(model1_table, model2_table, model3_table) %>%
  select(Model, term, estimate, std.error, statistic, p.value)

single_model_table <- single_model_table %>%
  mutate(
    estimate = round(estimate, 3),
    std.error = round(std.error, 3),
    statistic = round(statistic, 3),
    p.value = round(p.value, 4)
  )

print(single_model_table)

# Model fit information for single-predictor linear models
single_model_fit <- data.frame(
  Model = c(
    "Model 1: Content quality",
    "Model 2: System convenience",
    "Model 3: Price fairness"
  ),
  R_squared = c(
    summary(model1)$r.squared,
    summary(model2)$r.squared,
    summary(model3)$r.squared
  ),
  Adjusted_R_squared = c(
    summary(model1)$adj.r.squared,
    summary(model2)$adj.r.squared,
    summary(model3)$adj.r.squared
  )
)

single_model_fit <- single_model_fit %>%
  mutate(
    R_squared = round(R_squared, 3),
    Adjusted_R_squared = round(Adjusted_R_squared, 3)
  )

print(single_model_fit)

# Multiple linear model
model_full <- lm(
  continue_intention ~ content_quality + system_convenience + price_fairness,
  data = data_score
)

full_model_table <- tidy(model_full) %>%
  select(term, estimate, std.error, statistic, p.value)

full_model_table <- full_model_table %>%
  mutate(
    estimate = round(estimate, 3),
    std.error = round(std.error, 3),
    statistic = round(statistic, 3),
    p.value = round(p.value, 4)
  )

print(full_model_table)

# Model fit information for the multiple linear model
full_model_fit <- data.frame(
  Model = "Full model",
  R_squared = summary(model_full)$r.squared,
  Adjusted_R_squared = summary(model_full)$adj.r.squared
)

full_model_fit <- full_model_fit %>%
  mutate(
    R_squared = round(R_squared, 3),
    Adjusted_R_squared = round(Adjusted_R_squared, 3)
  )

print(full_model_fit)

# Export formal analysis tables
write_xlsx(
  list(
    core_summary = core_summary,
    reliability_table = reliability_table,
    validity_table = validity_table,
    spearman_table = spearman_table,
    single_model_table = single_model_table,
    single_model_fit = single_model_fit,
    full_model_table = full_model_table,
    full_model_fit = full_model_fit
  ),
  "formal_analysis_results.xlsx"
)

# Save the cleaned formal analysis data
write_xlsx(
  data_score,
  "formal_analysis_data.xlsx"
)