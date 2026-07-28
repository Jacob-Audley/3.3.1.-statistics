library(ggplot2)
library(dplyr)
library(tidyr)

ccc <- function(x, y) {
  2 * cov(x, y) / (var(x) + var(y) + (mean(x) - mean(y))^2)
}

data <- data.frame(
  Image = 1:4,
  Automated = c(18, 24, 31, 32),
  Manual1 = c(18, 24, 31, 34),
  Manual2 = c(21, 23, 33, 34)
)

data$Manual_Average <- rowMeans(data[, c("Manual1", "Manual2")])

data_summary <- data.frame(
  Image = data$Image,
  Automated_Count = data$Automated,
  Manual_Estimate_1 = data$Manual1,
  Manual_Estimate_2 = data$Manual2,
  Average_Manual_Count = data$Manual_Average
)

data_summary

bar_data <- data %>%
  pivot_longer(cols = c(Automated, Manual_Average),
               names_to = "Group",
               values_to = "Count")

bar_data

ggplot(bar_data, aes(x = factor(Image), y = Count, fill = Group)) +
  geom_col(position = "dodge") +
  scale_fill_discrete(
    labels = c(
      expression(C[A]),
      expression(C[bar(M)])
    )
  ) +
  labs(
    title = expression(C[A]~"compared with"~C[bar(M)]),
    x = "Image",
    y = "Colonies",
    fill = "Group"
  ) +
  theme_classic()

scatter_data <- data.frame(
  Image = data$Image,
  Average_Manual_Count = data$Manual_Average,
  Automated_Count = data$Automated
)

scatter_data

ggplot(scatter_data, aes(x = Average_Manual_Count, y = Automated_Count)) +
  geom_point(size = 3) +
  geom_abline(aes(intercept = 0, slope = 1, linetype = "Perfect agreement: y = x")) +
  labs(
    title = expression(C[A]~"vs."~C[bar(M)]),
    x = expression(C[bar(M)]~"(colonies)"),
    y = expression(C[A]~"(colonies)"),
    linetype = "Reference line"
  ) +
  theme_classic()

data$Auto_Manual_Difference <- data$Automated - data$Manual_Average
data$Relative_Auto_Manual_Difference <- (data$Auto_Manual_Difference / data$Manual_Average) * 100

automated_manual_results <- data.frame(
  Image = data$Image,
  Automated_Count = data$Automated,
  Average_Manual_Count = data$Manual_Average,
  Automated_Minus_Manual = data$Auto_Manual_Difference,
  Relative_Difference_Percent = data$Relative_Auto_Manual_Difference
)

automated_manual_results

relative_diff <- data$Relative_Auto_Manual_Difference

mean_relative <- mean(relative_diff)
sd_relative <- sd(relative_diff)
n <- length(relative_diff)
t_value <- qt(0.975, df = n - 1)
ci_relative <- t_value * sd_relative / sqrt(n)

mean_relative_ci_lower <- mean_relative - ci_relative
mean_relative_ci_upper <- mean_relative + ci_relative

loa_lower <- mean_relative - 1.96 * sd_relative
loa_upper <- mean_relative + 1.96 * sd_relative

loa_se_relative <- sd_relative * sqrt(1 / n + (1.96^2) / (2 * (n - 1)))

loa_lower_ci_lower <- loa_lower - t_value * loa_se_relative
loa_lower_ci_upper <- loa_lower + t_value * loa_se_relative
loa_upper_ci_lower <- loa_upper - t_value * loa_se_relative
loa_upper_ci_upper <- loa_upper + t_value * loa_se_relative

median_relative <- median(relative_diff)
rmse_relative <- sqrt(mean(relative_diff^2))
iqr_relative <- IQR(relative_diff)

ccc_auto <- ccc(data$Automated,
                data$Manual_Average)

automated_manual_statistics <- data.frame(
  Mean_Percent = mean_relative,
  CI_95_Percent = ci_relative,
  Mean_CI_Lower_Percent = mean_relative_ci_lower,
  Mean_CI_Upper_Percent = mean_relative_ci_upper,
  Median_Percent = median_relative,
  SD_Percent = sd_relative,
  IQR_Percent = iqr_relative,
  RMSE_Percent = rmse_relative,
  Lower_Limit_of_Agreement = loa_lower,
  Upper_Limit_of_Agreement = loa_upper,
  Lower_LoA_CI_Lower_Percent = loa_lower_ci_lower,
  Lower_LoA_CI_Upper_Percent = loa_lower_ci_upper,
  Upper_LoA_CI_Lower_Percent = loa_upper_ci_lower,
  Upper_LoA_CI_Upper_Percent = loa_upper_ci_upper,
  CCC = ccc_auto
)

automated_manual_statistics

bland_altman <- data.frame(
  Mean = (data$Automated + data$Manual_Average) / 2,
  Difference = relative_diff
)

bland_altman

automated_bland_altman_lines <- data.frame(
  label = factor(
    c(
      paste0("Mean bias: y = ", round(mean_relative, 1), "%"),
      paste0("Lower LoA: y = ", round(loa_lower, 1), "%"),
      paste0("Upper LoA: y = ", round(loa_upper, 1), "%"),
      paste0("Lower 95% CI of mean bias: y = ", round(mean_relative_ci_lower, 1), "%"),
      paste0("Upper 95% CI of mean bias: y = ", round(mean_relative_ci_upper, 1), "%"),
      paste0("Lower 95% CI of lower LoA: y = ", round(loa_lower_ci_lower, 1), "%"),
      paste0("Upper 95% CI of lower LoA: y = ", round(loa_lower_ci_upper, 1), "%"),
      paste0("Lower 95% CI of upper LoA: y = ", round(loa_upper_ci_lower, 1), "%"),
      paste0("Upper 95% CI of upper LoA: y = ", round(loa_upper_ci_upper, 1), "%")
    ),
    levels = c(
      paste0("Mean bias: y = ", round(mean_relative, 1), "%"),
      paste0("Lower LoA: y = ", round(loa_lower, 1), "%"),
      paste0("Upper LoA: y = ", round(loa_upper, 1), "%"),
      paste0("Lower 95% CI of mean bias: y = ", round(mean_relative_ci_lower, 1), "%"),
      paste0("Upper 95% CI of mean bias: y = ", round(mean_relative_ci_upper, 1), "%"),
      paste0("Lower 95% CI of lower LoA: y = ", round(loa_lower_ci_lower, 1), "%"),
      paste0("Upper 95% CI of lower LoA: y = ", round(loa_lower_ci_upper, 1), "%"),
      paste0("Lower 95% CI of upper LoA: y = ", round(loa_upper_ci_lower, 1), "%"),
      paste0("Upper 95% CI of upper LoA: y = ", round(loa_upper_ci_upper, 1), "%")
    )
  ),
  y = c(
    mean_relative,
    loa_lower,
    loa_upper,
    mean_relative_ci_lower,
    mean_relative_ci_upper,
    loa_lower_ci_lower,
    loa_lower_ci_upper,
    loa_upper_ci_lower,
    loa_upper_ci_upper
  ),
  linetype = c(
    "solid",
    "dotted",
    "dotted",
    "dotted",
    "dotted",
    "dotted",
    "dotted",
    "dotted",
    "dotted"
  ),
  linewidth = c(
    0.9,
    0.8,
    0.8,
    0.5,
    0.5,
    0.3,
    0.3,
    0.3,
    0.3
  )
)

ggplot(bland_altman, aes(x = Mean, y = Difference)) +
  geom_point(size = 3) +
  geom_hline(
    data = automated_bland_altman_lines,
    aes(yintercept = y, linetype = label, linewidth = label),
    color = "black"
  ) +
  scale_linetype_manual(
    name = "Statistics",
    values = setNames(automated_bland_altman_lines$linetype, automated_bland_altman_lines$label)
  ) +
  scale_linewidth_manual(
    name = "Statistics",
    values = setNames(automated_bland_altman_lines$linewidth, automated_bland_altman_lines$label)
  ) +
  labs(
    title = expression("Bland-Altman plot of" ~ C[paste((A - bar(M)), ",rel")]),
    x = expression((C[A] + C[bar(M)])/2~"(colonies)"),
    y = expression(C[paste((A - bar(M)), ",rel")]~"(%)"),
    linetype = "Statistics",
    linewidth = "Statistics"
  ) +
  theme_classic()

qq_auto <- qqnorm(relative_diff, plot.it = FALSE)

qq_auto_df <- data.frame(
  Theoretical_Quantiles = qq_auto$x,
  Sample_Quantiles = qq_auto$y
)

qq_auto_df

qq_auto_x <- qnorm(c(0.25, 0.75))
qq_auto_y <- quantile(relative_diff, c(0.25, 0.75))

qq_auto_slope <- diff(qq_auto_y) / diff(qq_auto_x)
qq_auto_intercept <- qq_auto_y[1] - qq_auto_slope * qq_auto_x[1]

qq_auto_formula <- paste0(
  "Normal line: y = ",
  round(qq_auto_slope, 3),
  "x + ",
  round(qq_auto_intercept, 3),
  "\nr = ",
  round(cor(qq_auto_df$Theoretical_Quantiles,
            qq_auto_df$Sample_Quantiles), 3)
)

ggplot(qq_auto_df, aes(x = Theoretical_Quantiles,
                       y = Sample_Quantiles)) +
  geom_point(size = 3) +
  geom_abline(
    aes(
      intercept = qq_auto_intercept,
      slope = qq_auto_slope,
      linetype = qq_auto_formula
    )
  ) +
  labs(
    title = expression("Q–Q plot of" ~ C[paste((A - bar(M)), ",rel")]),
    x = "Theoretical quantiles",
    y = "Sample quantiles",
    linetype = "Normal reference line"
  ) +
  theme_classic()

manual_diff_signed <- data$Manual1 - data$Manual2

relative_manual_diff_signed <- (manual_diff_signed / data$Manual_Average) * 100

manual_data <- data.frame(
  Image = data$Image,
  Manual_Estimate_1 = data$Manual1,
  Manual_Estimate_2 = data$Manual2,
  Signed_Difference = manual_diff_signed,
  Relative_Signed_Difference_Percent = relative_manual_diff_signed
)

manual_data

manual_bar <- data %>%
  pivot_longer(cols = c(Manual1, Manual2),
               names_to = "Group",
               values_to = "Count")

manual_bar

ggplot(manual_bar, aes(x = factor(Image), y = Count, fill = Group)) +
  geom_col(position = "dodge") +
  scale_fill_discrete(
    labels = c(
      expression(C[M*","*I]),
      expression(C[M*","*II])
    )
  ) +
  labs(
    title = expression(C[M*","*I] ~ "compared with" ~ C[M*","*II]),
    x = "Image",
    y = "Colonies",
    fill = "Group"
  ) +
  theme_classic()

mean_manual <- mean(relative_manual_diff_signed)
sd_manual <- sd(relative_manual_diff_signed)

loa_manual_lower <- mean_manual - 1.96 * sd_manual
loa_manual_upper <- mean_manual + 1.96 * sd_manual

ci_manual <- qt(0.975, df = length(relative_manual_diff_signed) - 1) *
  sd_manual / sqrt(length(relative_manual_diff_signed))

mean_manual <- mean(relative_manual_diff_signed)
sd_manual <- sd(relative_manual_diff_signed)
n_manual <- length(relative_manual_diff_signed)
t_value_manual <- qt(0.975, df = n_manual - 1)
ci_manual <- t_value_manual * sd_manual / sqrt(n_manual)

mean_manual_ci_lower <- mean_manual - ci_manual
mean_manual_ci_upper <- mean_manual + ci_manual

loa_manual_lower <- mean_manual - 1.96 * sd_manual
loa_manual_upper <- mean_manual + 1.96 * sd_manual

loa_manual_se <- sd_manual * sqrt(1 / n_manual + (1.96^2) / (2 * (n_manual - 1)))

loa_manual_lower_ci_lower <- loa_manual_lower - t_value_manual * loa_manual_se
loa_manual_lower_ci_upper <- loa_manual_lower + t_value_manual * loa_manual_se
loa_manual_upper_ci_lower <- loa_manual_upper - t_value_manual * loa_manual_se
loa_manual_upper_ci_upper <- loa_manual_upper + t_value_manual * loa_manual_se

median_manual <- median(relative_manual_diff_signed)

rmse_manual <- sqrt(mean(relative_manual_diff_signed^2))
iqr_manual <- IQR(relative_manual_diff_signed)

ccc_manual <- ccc(data$Manual1, data$Manual2)

manual_statistics <- data.frame(
  Mean_Percent = mean_manual,
  CI_95_Percent = ci_manual,
  Mean_CI_Lower_Percent = mean_manual_ci_lower,
  Mean_CI_Upper_Percent = mean_manual_ci_upper,
  Median_Percent = median_manual,
  SD_Percent = sd_manual,
  IQR_Percent = iqr_manual,
  RMSE_Percent = rmse_manual,
  Lower_Limit_of_Agreement = loa_manual_lower,
  Upper_Limit_of_Agreement = loa_manual_upper,
  Lower_LoA_CI_Lower_Percent = loa_manual_lower_ci_lower,
  Lower_LoA_CI_Upper_Percent = loa_manual_lower_ci_upper,
  Upper_LoA_CI_Lower_Percent = loa_manual_upper_ci_lower,
  Upper_LoA_CI_Upper_Percent = loa_manual_upper_ci_upper,
  CCC = ccc_manual
)

manual_statistics

qq_manual <- qqnorm(relative_manual_diff_signed, plot.it = FALSE)

qq_manual_df <- data.frame(
  Theoretical_Quantiles = qq_manual$x,
  Sample_Quantiles = qq_manual$y
)

qq_manual_df

qq_manual_x <- qnorm(c(0.25, 0.75))
qq_manual_y <- quantile(relative_manual_diff_signed, c(0.25, 0.75))

qq_manual_slope <- diff(qq_manual_y) / diff(qq_manual_x)
qq_manual_intercept <- qq_manual_y[1] - qq_manual_slope * qq_manual_x[1]

qq_manual_formula <- paste0(
  "Normal line: y = ",
  round(qq_manual_slope, 3),
  "x + ",
  round(qq_manual_intercept, 3),
  "\nr = ",
  round(cor(qq_manual_df$Theoretical_Quantiles,
            qq_manual_df$Sample_Quantiles), 3)
)

ggplot(qq_manual_df, aes(x = Theoretical_Quantiles,
                         y = Sample_Quantiles)) +
  geom_point(size = 3) +
  geom_abline(
    aes(
      intercept = qq_manual_intercept,
      slope = qq_manual_slope,
      linetype = qq_manual_formula
    )
  ) +
  labs(
    title = expression("Q–Q plot of" ~ C[paste(((M*","*I) - (M*","*II)), ",rel")]),
    x = "Theoretical quantiles",
    y = "Sample quantiles",
    linetype = "Normal reference line"
  ) +
  theme_classic()

manual_bland_altman <- data.frame(
  Mean = (data$Manual1 + data$Manual2) / 2,
  Difference = relative_manual_diff_signed
)

manual_bland_altman

manual_bland_altman_lines <- data.frame(
  label = factor(
    c(
      paste0("Mean bias: y = ", round(mean_manual, 1), "%"),
      paste0("Lower LoA: y = ", round(loa_manual_lower, 1), "%"),
      paste0("Upper LoA: y = ", round(loa_manual_upper, 1), "%"),
      paste0("Lower 95% CI of mean bias: y = ", round(mean_manual_ci_lower, 1), "%"),
      paste0("Upper 95% CI of mean bias: y = ", round(mean_manual_ci_upper, 1), "%"),
      paste0("Lower 95% CI of lower LoA: y = ", round(loa_manual_lower_ci_lower, 1), "%"),
      paste0("Upper 95% CI of lower LoA: y = ", round(loa_manual_lower_ci_upper, 1), "%"),
      paste0("Lower 95% CI of upper LoA: y = ", round(loa_manual_upper_ci_lower, 1), "%"),
      paste0("Upper 95% CI of upper LoA: y = ", round(loa_manual_upper_ci_upper, 1), "%")
    ),
    levels = c(
      paste0("Mean bias: y = ", round(mean_manual, 1), "%"),
      paste0("Lower LoA: y = ", round(loa_manual_lower, 1), "%"),
      paste0("Upper LoA: y = ", round(loa_manual_upper, 1), "%"),
      paste0("Lower 95% CI of mean bias: y = ", round(mean_manual_ci_lower, 1), "%"),
      paste0("Upper 95% CI of mean bias: y = ", round(mean_manual_ci_upper, 1), "%"),
      paste0("Lower 95% CI of lower LoA: y = ", round(loa_manual_lower_ci_lower, 1), "%"),
      paste0("Upper 95% CI of lower LoA: y = ", round(loa_manual_lower_ci_upper, 1), "%"),
      paste0("Lower 95% CI of upper LoA: y = ", round(loa_manual_upper_ci_lower, 1), "%"),
      paste0("Upper 95% CI of upper LoA: y = ", round(loa_manual_upper_ci_upper, 1), "%")
    )
  ),
  y = c(
    mean_manual,
    loa_manual_lower,
    loa_manual_upper,
    mean_manual_ci_lower,
    mean_manual_ci_upper,
    loa_manual_lower_ci_lower,
    loa_manual_lower_ci_upper,
    loa_manual_upper_ci_lower,
    loa_manual_upper_ci_upper
  ),
  linetype = c(
    "solid",
    "dotted",
    "dotted",
    "dotted",
    "dotted",
    "dotted",
    "dotted",
    "dotted",
    "dotted"
  ),
  linewidth = c(
    0.9,
    0.8,
    0.8,
    0.5,
    0.5,
    0.3,
    0.3,
    0.3,
    0.3
  )
)

ggplot(manual_bland_altman, aes(x = Mean, y = Difference)) +
  geom_point(size = 3) +
  geom_hline(
    data = manual_bland_altman_lines,
    aes(yintercept = y, linetype = label, linewidth = label),
    color = "black"
  ) +
  scale_linetype_manual(
    name = "Statistics",
    values = setNames(manual_bland_altman_lines$linetype, manual_bland_altman_lines$label)
  ) +
  scale_linewidth_manual(
    name = "Statistics",
    values = setNames(manual_bland_altman_lines$linewidth, manual_bland_altman_lines$label)
  ) +
  labs(
    title = expression("Bland-Altman plot of" ~ C[paste(((M*","*I) - (M*","*II)), ",rel")]),
    x = expression((C[M*","*I] + C[M*","*II])/2~"(colonies)"),
    y = expression(C[paste(((M*","*I) - (M*","*II)), ",rel")]~"(%)"),
    linetype = "Statistics",
    linewidth = "Statistics"
  ) +
  theme_classic()