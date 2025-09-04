########
library(haven)
setwd("C:/Users/24644/Desktop/WQ/2013-2014")
data1=read_xpt("BPQ_H.xpt")
data2=read_xpt("TRIGLY_H.xpt")
df_merged<- merge(data1, data2, by = "SEQN", all = TRUE)
DF1=merge(df_merged, DF1, by = "SEQN", all = TRUE)
#
setwd("C:/Users/24644/Desktop/WQ/2015-2016")
data1=read_xpt("BPQ_I.xpt")
data2=read_xpt("TRIGLY_I.xpt")
df_merged<- merge(data1, data2, by = "SEQN", all = TRUE)
DF2=merge(df_merged, DF2, by = "SEQN", all = TRUE)
#
setwd("C:/Users/24644/Desktop/WQ/2017-2018")
data1=read_xpt("BPQ_J.xpt")
data2=read_xpt("TRIGLY_J.xpt")
df_merged<- merge(data1, data2, by = "SEQN", all = TRUE)
DF3=merge(df_merged, DF3, by = "SEQN", all = TRUE)
library(dplyr)
DF1$DXAEXSTS=as.numeric(DF1$DXAEXSTS)
DF2$DXAEXSTS=as.numeric(DF2$DXAEXSTS)
DF3$DXAEXSTS=as.numeric(DF3$DXAEXSTS)
DF4$DXAEXSTS=as.numeric(DF4$DXAEXSTS)

str(DF1$DXAEXSTS)
str(DF2$DXAEXSTS)
str(DF3$DXAEXSTS)
str(DF4$DXAEXSTS)
df1=DF4
df2=DF1
df3=DF2
df4=DF3
rm(DF1)
rm(DF2)
rm(DF3)
rm(DF4)
# 
df1_clean <- df1 %>%
  filter(RIDAGEYR >= 18 & DXAEXSTS == 1)
summary(df1_clean[c("RIDAGEYR", "DXAEXSTS")])
df2_clean <- df2 %>%
  filter(RIDAGEYR >= 18 & DXAEXSTS == 1)
summary(df2_clean[c("RIDAGEYR", "DXAEXSTS")])
df3_clean <- df3 %>%
  filter(RIDAGEYR >= 18 & DXAEXSTS == 1)
summary(df3_clean[c("RIDAGEYR", "DXAEXSTS")])
df4_clean <- df4 %>%
  filter(RIDAGEYR >= 18 & DXAEXSTS == 1)
summary(df4_clean[c("RIDAGEYR", "DXAEXSTS")])
rm(df1)
rm(df2)
rm(df3)
rm(df4)
##
unique(df3_clean$KIQ022)
df1_clean <- df1_clean %>%
  filter(!(MCQ160L == 1 | MCQ160C == 1 | MCQ160F== 1 | MCQ160D==1 | MCQ220==1 ))
summary(df1_clean[c("MCQ160L", "MCQ160C")])
df2_clean <- df2_clean %>%
  filter(!(MCQ160L == 1 | MCQ160C == 1 | MCQ160F== 1 | MCQ160D==1 | MCQ220==1| KIQ022==1 ))
summary(df2_clean[c("MCQ160L", "MCQ160C")])
df3_clean <- df3_clean %>%
  filter(!(MCQ160L == 1 | MCQ160C == 1 | MCQ160F== 1 | MCQ160D==1 | MCQ220==1| KIQ022==1 ))
df4_clean <- df4_clean %>%
  filter(!(MCQ160L == 1 | MCQ160C == 1 | MCQ160F== 1 | MCQ160D==1 | MCQ220==1| KIQ022==1 ))

unique(df2_clean$RXDDRGID)
df2_clean <- df2_clean %>%
  filter(!(RXDDRGID %in% c("d00558", "d00577", "d04273", "c00098", "a55820", "d00655", "c00103")))
df3_clean <- df3_clean %>%
  filter(!(RXDDRGID %in% c("d00558", "d00577", "d04273", "c00098", "a55820", "d00655", "c00103")))
df4_clean <- df4_clean %>%
  filter(!(RXDDRGID %in% c("d00558", "d00577", "d04273", "c00098", "a55820", "d00655", "c00103")))
setwd("C:/Users/24644/Desktop/WQ")
var=read.csv("编码.csv")
df1_clean$WTSAF2YR=df1_clean$WTSAF2YR.x
# 检查数据集中是否包含了分析所需的全部变量
missing_ids1 <- var$ID[!var$ID %in% colnames(df1_clean)]
missing_ids2 <- var$ID[!var$ID %in% colnames(df2_clean)]
missing_ids3 <- var$ID[!var$ID %in% colnames(df3_clean)]
missing_ids4 <- var$ID[!var$ID %in% colnames(df4_clean)]
# 输出不存在的 变量
print(missing_ids1)
print(missing_ids2)
print(missing_ids3)
print(missing_ids4)

valid_columns1 <- var$ID[var$ID %in% colnames(df1_clean)]
valid_columns2 <- var$ID[var$ID %in% colnames(df2_clean)]
valid_columns3 <- var$ID[var$ID %in% colnames(df3_clean)]
valid_columns4 <- var$ID[var$ID %in% colnames(df4_clean)]
# 只保留 var 中存在的列
df1_filtered <- df1_clean[, valid_columns1, drop = FALSE]
df2_filtered <- df2_clean[, valid_columns2, drop = FALSE]
df3_filtered <- df3_clean[, valid_columns3, drop = FALSE]
df4_filtered <- df4_clean[, valid_columns4, drop = FALSE]
rm(df1_clean)
rm(df2_clean)
rm(df3_clean)
rm(df4_clean)

# 查看缺失值情况
missing_data1 <- colSums(is.na(df1_filtered))
missing_data2 <- colSums(is.na(df2_filtered))
missing_data3 <- colSums(is.na(df3_filtered))
missing_data4 <- colSums(is.na(df4_filtered))
#查看各个变量缺失
print(missing_data1)
print(missing_data2)
print(missing_data3)
print(missing_data4)
#只保留没有缺失的个案
df1_final <- na.omit(df1_filtered)
df2_final <- na.omit(df2_filtered)
df3_final <- na.omit(df3_filtered)
df4_final <- na.omit(df4_filtered)
rm(df1_filtered)
rm(df2_filtered)
rm(df3_filtered)
rm(df4_filtered)

#将这些不存在的变量赋值为NA
df3_final$MGDCGSZ= NA

df4_final$LBDGLTSI=NA
df4_final$MGDCGSZ=NA

df4_final$WTSOG2YR=NA
#第一次重新计算权重，因为要进行合并
df1_final[, c("WTINT2YR", "WTMEC2YR","WTSAF2YR")] <- df1_final[, c("WTINT2YR", "WTMEC2YR","WTSAF2YR")] / 4 #合并4个周期
df2_final[, c("WTINT2YR", "WTMEC2YR","WTSAF2YR")] <- df2_final[, c("WTINT2YR", "WTMEC2YR","WTSAF2YR")] / 4 #合并4个周期
df3_final[, c("WTINT2YR", "WTMEC2YR","WTSAF2YR")] <- df3_final[, c("WTINT2YR", "WTMEC2YR","WTSAF2YR")] / 4 #合并4个周期
df4_final[, c("WTINT2YR", "WTMEC2YR","WTSAF2YR")] <- df4_final[, c("WTINT2YR", "WTMEC2YR","WTSAF2YR")] / 4 #合并4个周期
#合并数据
df <- rbind(df1_final, df2_final, df3_final, df4_final)
setwd("E:/Desktop/WQ/DATA")
write.csv(df,"WQ合并后数据更新.csv")
df=read.csv("WQ合并后数据更新.csv")
df$DM <- ifelse(df$LBDGLUSI > 6.1 | df$LBDGLTSI > 7.8 | df$DIQ010 == 1 | df$DIQ160 == 1, 1, 0)
summary(df$DM)
df_final <- df[!is.na(df$DM), ]
df_final$Y=((df_final$LBXIN)*df_final$LBDGLUSI)/22.5
table(df_final$Y)
table(df_final$RIAGENDR)
table(df_final$DM, df_final$RIAGENDR)
# 转换为字符型→数值型（避免因子水平问题）
df_final$BPQ020 <- as.numeric(as.character(df_final$BPQ020))
df_final$BPQ020[df_final$BPQ020 == 9] <- 2
# 若需转回因子型
df_final$BPQ020 <- as.factor(df_final$BPQ020)
str(df_final$BPQ020)

table(smoMatched$DM,smoMatched$DXXTRFAT)
# 2. 卡方检验
chisq.test(table(smoMatched$DM, smoMatched$))

# 3. 如果期望频数 <5，用 Fisher 精确检验
fisher.test(table(df_final$DM, df_final$SEX))

# 检查 AGE 在 DM=0 和 DM=1 组的正态性
norm_test_DM0 <- shapiro.test(df_final$LBDGLUSI[df_final$DM == 0])
norm_test_DM1 <- shapiro.test(df_final$LBDGLUSI[df_final$DM == 1])

# 输出检验结果
print(paste("DM=0 组正态性 p 值:", norm_test_DM0$p.value))
print(paste("DM=1 组正态性 p 值:", norm_test_DM1$p.value))
library(dplyr)

# 计算统计量
stats <- smoMatched %>%
  group_by(DM) %>%
  summarise(
    N = n(),
    Mean = ifelse(shapiro.test(Y)$p.value > 0.05, mean(Y, na.rm = TRUE), NA),
    SD = ifelse(shapiro.test(Y)$p.value > 0.05, sd(Y, na.rm = TRUE), NA),
    Median = median(Y, na.rm = TRUE),
    Q1 = quantile(Y, 0.25, na.rm = TRUE),
    Q3 = quantile(Y, 0.75, na.rm = TRUE)
  ) %>%
  mutate(
    Normal_Stats = ifelse(!is.na(Mean), sprintf("%.1f ± %.1f", Mean, SD),
                          sprintf("%.1f (%.1f, %.1f)", Median, Q1, Q3))
  )
test_result <- t.test(Y ~ DM, data = df_final)
test_result

t_test_result_weighted <- svyttest(Y~ DM, design = design)
t_test_result_weighted
####升级T检验###
t_test_result_weighted <- svyttest(LBDLDL ~ DM, design = design)
print(t_test_result_weighted)
design_DM0 <- subset(design, DM == 0)
# 计算在 DM = 0 子组中的加权四分位数（P25, P50, P75）
weighted_quantiles_DM0 <- svyquantile(~LBDLDL, design = design_DM0, c(0.25, 0.5, 0.75))
# 打印加权四分位数结果
print(weighted_quantiles_DM0)
design_DM1 <- subset(design, DM == 1)
# 计算在 DM = 1 子组中的加权四分位数（P25, P50, P75）
weighted_quantiles_DM1 <- svyquantile(~LBDLDL, design = design_DM1, c(0.25, 0.5, 0.75))
# 打印加权四分位数结果
print(weighted_quantiles_DM1)
#
translation_map <- c(
  "DXXLAFAT" = "Left Arm Fat",
  "DXDLALE" = "Left Arm Lean Body Mass",
  "DXDLAPF" = "Left Arm Fat Percentage",
  "DXXLLFAT" = "Left Leg Fat",
  "DXDLLLE" = "Left Leg Lean Body Mass",
  "DXDLLPF" = "Left Leg Fat Percentage",
  "DXXRAFAT" = "Right Arm Fat",
  "DXDRALE" = "Right Arm Lean Body Mass",
  "DXDRAPF" = "Right Arm Fat Percentage",
  "DXXRLFAT" = "Right Leg Fat",
  "DXDRLLE" = "Right Leg Lean Body Mass",
  "DXDRLPF" = "Right Leg Fat Percentage",
  "DXXTRFAT" = "Trunk Fat",
  "DXDTRLE" = "Trunk Lean Body Mass",
  "DXDTRPF" = "Trunk Fat Percentage",
  "DXDSTFAT" = "Total Fat Without Head",
  "DXDSTLE" = "Total Lean Body Mass Without Head",
  "DXDTOFAT" = "Total Fat",
  "DXDTOA" = "Total Area",
  "DXDTOLE" = "Total Lean Body Mass",
  "DXDTOTOT" = "Total Lean Body Mass + Fat",
  "DXXSATA" = "Subcutaneous Fat Area",
  "DXXSATM" = "Subcutaneous Fat Mass",
  "DXXSATV" = "Subcutaneous Fat Volume",
  "DXXTATA" = "Abdominal Fat Area",
  "DXXTATM" = "Abdominal Fat Mass",
  "DXXTATV" = "Abdominal Fat Volume",
  "DXXVFATA" = "Visceral Fat Area",
  "DXXVFATM" = "Visceral Fat Mass",
  "DXXVFATV" = "Visceral Fat Volume"
)
variables_to_analyze <- names(translation_map)

# 创建一个空的结果列表来存储每个变量的结果
result_list <- list()

# 遍历每个变量并执行分析
for (var in variables_to_analyze) {
  
  # 1. 使用 svyby 计算不同 DM 组的加权四分位数（中位数、P25、P75）
  weighted_quantiles_by_DM <- svyby(as.formula(paste("~", var)), by = ~DM, design = design, FUN = svyquantile, c(0.25, 0.5, 0.75))
  
  # 2. 提取加权四分位数的结果
  quantile_results <- data.frame(
    DM = weighted_quantiles_by_DM$DM,
    Q1 = round(weighted_quantiles_by_DM[, 2], 2),  # P25
    Median = round(weighted_quantiles_by_DM[, 3], 2),  # 中位数 (P50)
    Q3 = round(weighted_quantiles_by_DM[, 4], 2)  # P75
  )
  
  # 3. 执行加权T检验
  t_test_result_weighted <- svyttest(as.formula(paste(var, "~ DM")), design = design)
  
  # 4. 提取t值和p值
  t_value <- round(t_test_result_weighted$statistic, 2)
  p_value <- round(t_test_result_weighted$p.value, 4)
  
  # 5. 格式化四分位数间距（中位数 (P25, P75)）
  quantile_range <- paste(quantile_results$Median[1], "(", quantile_results$Q1[1], ",", quantile_results$Q3[1], ")", sep = "")
  
  # 6. 汇总结果到一个数据框
  result <- data.frame(
    Variable = var,
    DM_Group_0_Quantiles = paste(quantile_results$Median[1], "(", quantile_results$Q1[1], ",", quantile_results$Q3[1], ")", sep = ""),
    DM_Group_1_Quantiles = paste(quantile_results$Median[2], "(", quantile_results$Q1[2], ",", quantile_results$Q3[2], ")", sep = ""),
    t_statistic = t_value,
    p_value = p_value
  )
  
  # 7. 将结果添加到结果列表
  result_list[[var]] <- result
}

# 汇总所有结果到一个数据框
final_result_df <- do.call(rbind, result_list)

# 替换生成结果数据框中的列名为有实际含义的英文名
final_result_df$Variable <- translation_map[final_result_df$Variable]
##加权x方检验#
chi_square_result <- svychisq(~DM + BPQ020, design = design)
print(chi_square_result)
table(smoMatched$DM,smoMatched$BPQ020)
setwd("E:/Desktop/WQ")
write.csv(final_result_df,"匹配后变量加权T检验.csv")
table(smoMatched$DM)
#########记得除1000
smoMatched$AFM=(smoMatched$N1+smoMatched$N4)/1000  
smoMatched$AFM
smoMatched$N1=(smoMatched$N1)/1000
smoMatched$N2=(smoMatched$N2)/1000
smoMatched$N4=(smoMatched$N4)/1000
smoMatched$N5=(smoMatched$N5)/1000
smoMatched$ALM=(smoMatched$ALM)/1000
smoMatched$ALMI=(smoMatched$ALMI)/1000
smoMatched$DXXTRFAT=(smoMatched$DXXTRFAT)/1000
smoMatched$DXDTRLE=(smoMatched$DXDTRLE)/1000
smoMatched$DXXSATM=(smoMatched$DXXSATM)/1000
smoMatched$DXXTATM=(smoMatched$DXXTATM)/1000
smoMatched$DXXVFATM=(smoMatched$DXXVFATM)/1000

translation_map <- c(
  "DXDTRLE" = "Trunk Lean Body Mass",
  "ALM" = "ALM",
  "ALMI" = "ALMI",
  "N2" = "Upper limb Lean mass",
  "N5" = "Lower limb Lean mass",
  "DXXTRFAT" = "Trunk Fat",
  "DXXSATM" = "Subcutaneous Fat Mass",
  "DXXTATM" = "Abdominal Fat Mass",
  "DXXVFATM" = "Visceral Fat Mass",
  "AFM" = "AFM",
  "N1" = "Upper limb Fat",
  "N4" = "Lower limb Fat"
)
variables_to_analyze <- names(translation_map)





design_Male=subset(design, RIAGENDR == 1)
design_Female=subset(design, RIAGENDR == 2)


# 假设 translation_map 和 designs 已经定义好
variables_to_analyze <- names(translation_map)
designs <- list(
  "Total" = design
)
# 创建空的结果列表
result_list <- list()

# 分析数据集并执行回归
for (var in variables_to_analyze) {
  # 为每个变量创建回归公式
  formula1 <- as.formula(paste("LBXGH ~BMXWT + BMXWAIST + BMXHT+BPQ020+LBDLDL+LBXTR +", var))
  
  # 遍历不同的设计对象
  for (group in names(designs)) {
    des <- designs[[group]]  # 获取相应的设计对象
    
    # 拟合加权广义线性回归模型
    model1 <- svyglm(formula1, design = des)
    
    # 获取回归的详细统计信息
    summary_model <- summary(model1)
    coefficients <- summary_model$coefficients
    
    # 查找自变量系数的位置
    # `var` 的系数在系数矩阵中找到对应的列名，避免硬编码行号
    coefficient <- coefficients[var, "Estimate"]  # 自变量的系数
    std_error <- coefficients[var, "Std. Error"]  # 自变量的标准误
    p_value <- coefficients[var, "Pr(>|t|)"]  # 自变量的 p 值
    
    # 将结果保存到数据框中
    result <- data.frame(
      Variable = var,
      Group = group,
      Coefficients = coefficient,
      StdError = std_error,
      P_value = round(p_value, 7)  # 获取自变量的 p 值
    )
    
    # 将每个变量和群体的结果添加到结果列表
    result_list[[paste(var, group, sep = "_")]] <- result
  }
}

# 汇总所有回归结果到一个数据框
final_result_df <- do.call(rbind, result_list)
final_result_df$Variable <- translation_map[final_result_df$Variable]
setwd("E:/Desktop/WQ/4.16结果")
write.csv(final_result_df,"4.20糖化血红蛋白回归结果model3.csv")

########RCS#######
library(rms)
library(ggplot2)

# 设置 datadist

dd <- datadist(smoMatched)
options(datadist = "dd")

# 拟合模型
model_rms <- lrm(DM ~ rcs(N4, 4) + BMXWT + BMXWAIST + BMXHT + BPQ020 + LBDLDL + LBXTR, 
                 data = smoMatched)
model_rms
# 获取非线性检验P值
anova_results <- anova(model_rms)
print(anova_results)
# 预测 N2 的影响
pred <- Predict(model_rms, N4 = seq(min(smoMatched$N2), max(smoMatched$N2)), fun = plogis)


# 使用之前的预测数据 pred
plot <- ggplot(pred, aes(x = N4, y = yhat)) +
  
  # 1. 主预测线（更粗、更显眼的颜色）
  geom_line(color = "#2c7bb6", linewidth = 1.5, alpha = 0.9) +  
  
  # 2. 置信区间（更柔和的颜色和透明度）
  geom_ribbon(aes(ymin = lower, ymax = upper), 
              fill = "#abd9e9", alpha = 0.3) +  
  
  # 3. 坐标轴和标题（更专业的标签）
  labs(
    x = "Lower limb fat mass (Kg)",  # 替换为实际单位
    y = "Predicted Probability of Type 2 Diabetes"
  ) +
  
  # 4. 主题优化（简洁+网格线控制）
  theme_minimal(base_size = 12) +  # 基础字体大小
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),  # 标题加粗居中
    plot.subtitle = element_text(hjust = 0.5, color = "gray40"),  # 副标题样式
    axis.title = element_text(face = "bold"),  # 坐标轴标题加粗
    panel.grid.major = element_line(color = "gray90"),  # 主网格线浅灰色
    panel.grid.minor = element_blank()  # 隐藏次网格线
  ) +
  
  # 5. 坐标轴范围（可选，避免空白过多）
  coord_cartesian(ylim = c(0, 1)) +  # 概率范围固定在0-1
  
  # 6. 添加参考线（例如：概率=0.5的阈值）
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "red", alpha = 0.5)

# 显示图形
print(plot)
library(forestplot)
setwd("E:/Desktop/WQ/4.16结果")
DATA=read.csv("画森林图用3.csv")
#DATA=DATA[-(1:13), ]

# 1. 准备数据（保持所有行，但标记要跳过的行）
table_data <- data.frame(
  Variables = DATA$Variables,
  OR = formatC(DATA$OR, format = "f", digits = 2),
  CI = paste0("(", 
              formatC(DATA$Lower.CI, format = "f", digits = 2), 
              ", ", 
              formatC(DATA$Upper.CI, format = "f", digits = 2), 
              ")"),
  P_value = formatC(DATA$P, format = "f", digits = 2),
  Subgroup=formatC(DATA$Subgroup),
  # 标记要跳过的行（第1行和第7行不绘制OR/CI）
  ToPlot = !(1:nrow(DATA) %in% c(1,12)
  ))

ToPlot
# 2. 对非标题行添加缩进（跳过第1行和第7行）

table_data$Variables <- ifelse(
  table_data$ToPlot, 
  paste0("    ", table_data$Variables),  # 缩进4字符
  table_data$Variables                   # 不缩进
)

# 4. 创建表格数据（包含所有行）
header <- c("Variables", "OR (95% CI)", "P-value", "Subgroup")
forestplot_data <- rbind(header, cbind(
  table_data$Variables,
  paste0(table_data$OR, " ", table_data$CI),
  table_data$P_value,
  table_data$Subgroup  # You need to include this to match the header
))
# 5. 准备绘图数据（跳过第1行和第7行的OR/CI）
plot_mean <- ifelse(table_data$ToPlot, DATA$OR, NA)
plot_lower <- ifelse(table_data$ToPlot, DATA$Lower.CI, NA)
plot_upper <- ifelse(table_data$ToPlot, DATA$Upper.CI, NA)

# 6. 绘制森林图

library(forestplot)
library(grid)  # 用于控制菱形块大小

# 绘制森林图
forestplot(
  labeltext = forestplot_data,         # 包括标题的表格数据
  mean = c(NA, DATA$OR),              # 添加 NA 对应标题行
  lower = c(NA, DATA$Lower.CI),       # 添加 NA 对应标题行
  upper = c(NA, DATA$Upper.CI),       # 添加 NA 对应标题行
  zero = 1,                           # 基准线（HR = 1）
  boxsize = 0.3,                     # 调整方框大小
  col = fpColors(box = "#377EB8", line = "#377EB8", zero = "#E41A1C"),  # 优化颜色
  align = c("l", "l", "l"),           # 左对齐
  xlab = "Odds Ratio (OR)",           # X轴标签
  hrzl_lines = list(
    "1" = gpar(lty = 1, lwd = 2),     # 第一行下方添加实线
    "2" = gpar(lty = 2, columns = c(1:4)),  # 第二行虚线
    "26" = gpar(lwd = 2, lty = 1, columns = c(1:4))  # 最后一行实线
  ),
  fn.ci_norm = "fpDrawDiamondCI",     # 显示置信区间为菱形
  lty.ci = 1,                         # 设置置信区间为实线
  lwd.ci = 1.2,                       # 调整置信区间线的粗细
  ci.vertices = TRUE,                 # 显示置信区间两端的顶点
  ci.vertices.height = 0.10,          # 调整顶点高度
  lineheight = unit(6, 'mm'),         # 行高
  line.margin = unit(5, 'mm'),        # 左侧表格与置信区间之间的间距
  colgap = unit(6, 'mm'),             # 表格列间距
  xlog = FALSE,                       # 如果使用对数刻度则设为TRUE
  clip = c(0.95, 1.10),               # 设置x轴显示范围
  xticks = seq(0.10, 2, by = 0.1),    # 自定义x轴刻度
  
  # 增加菱形块的大小
  diamond_size = 50              # 调整菱形块的大小（可以根据需要增大或减小）
  
)
g
library(grid)
library(forestploter)
install.packages("forestploter")
g <- edit_plot(g, row = 3, gp = gpar(col = "red", fontface = "italic"))
grid.text("Adjusted for height, weight, waist circumference, hypertension, triglycerides and LDL-C ", 
          x = unit(0.35, "npc"),          # 设置文本的x轴位置（npc单位，0.5是居中）
          y = unit(0.14, "npc"),         # 设置文本的y轴位置（在底部附近）
          gp = gpar(fontsize = 8))      # 设置字体大小
# 添加标题，调整间距
grid.text(
  "Forest Plot of Significant Proteins",
  x = 0.5, y = 0.84, gp = gpar(fontsize = 16, fontfamily = "TT Times New Roman", fontface = "bold")
)


#####中介分析###
library(mediation)
# 模型 1: 躯干脂肪对胰岛素抵抗的影响
mediator_model <- lm(Y ~ N4+ BMXWT + BMXWAIST + BMXHT++BPQ020+LBDLDL+LBXTR, data = smoMatched)
# 模型 2: 躯干脂肪和胰岛素抵抗对糖尿病发病的影响（逻辑回归）
outcome_model <- glm(DM ~ N4 + Y+ BMXWT + BMXWAIST + BMXHT+BPQ020+LBDLDL+LBXTR, family = binomial(), data = smoMatched)
set.seed(123)
summary(outcome_model)
mediation_result <- mediate(mediator_model, outcome_model, treat = "N4", mediator = "Y", boot = TRUE, sims = 500)
# 显示结果
options(digits = 7)
summary(mediation_result,digits = 7)
mediation_df <- data.frame(
  Effect_Type = c("Total", "ACME", "ADE", "PROP"),
  Estimate = c(mediation_result$tau.coef, mediation_result$d.avg, mediation_result$z.avg, mediation_result$n.avg),
  Lower_CI = c(mediation_result$tau.ci[1], mediation_result$d.avg.ci[1], mediation_result$z.avg.ci[1], mediation_result$n.avg.ci[1]),
  Upper_CI = c(mediation_result$tau.ci[2], mediation_result$d.avg.ci[2], mediation_result$z.avg.ci[2], mediation_result$n.avg.ci[2]),
  P_Value = c(mediation_result$tau.p, mediation_result$d.p, mediation_result$z.p, mediation_result$n.p)
)

# 输出结果
print(mediation_df)

table(smoMatched$DM)


