# STA 2312: Regression Modelling I

# Load required packages
library(tidyverse)
library(GGally)      # Publication-grade scatter plot matrix
library(ggcorrplot)  # Publication-grade correlation heatmap
library(car)         # Brown-Forsythe test & VIF (multicollinearity)
library(patchwork)   # Combine multiple ggplots into one clean panel
library(broom)       # Tidy model outputs & diagnostics
library(sandwich)
# theme
theme_set(theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 13),
      plot.subtitle = element_text(color = "grey30", size = 10),
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold")
    )
)

# Import & inspect data
grocery <- read.csv("grocery (2).csv")

# Create a labeled factor copy only for plotting
grocery_plot <- grocery %>%
  mutate(Holiday_status = factor(X3, levels = c(0, 1), labels = c("Non-Holiday (0)", "Holiday (1)")))

# data quality check : missing values, dimensions and summary
glimpse(grocery)
colSums(is.na(grocery))
summary(grocery)


# (a) Scatter Plot Matrix & Correlation Matrix

# 1a. Scatter Plot Matrix : colored by Holiday X3
p_matrix <- ggpairs(grocery_plot,
  columns = c("Y", "X1", "X2"),
  columnLabels = c("Labor Hours (Y)", "Cases Shipped (X1)", "Indirect Cost % (X2)"),
  mapping = aes(color = Holiday_status, alpha = 0.7),
  lower = list(continuous = wrap("smooth", method = "lm", se = FALSE)),
  diag  = list(continuous = wrap("densityDiag", alpha = 0.5)),
  upper = list(continuous = wrap("cor", size = 3.5)),
  legend = 1) +
  scale_color_manual(values = c("#2C3E50", "#E74C3C")) +
  scale_fill_manual(values = c("#2C3E50", "#E74C3C")) +
  labs(title = "Scatter Plot Matrix: Grocery Retailer Productivity Data",
    subtitle = "Stratified by Holiday status (red = holiday week, n = 52 weeks)" ) +
    theme(legend.position = "bottom")
print(p_matrix)

# 2a. Correlation Matrix Heatmap
cor_mat <- cor(grocery)
round(cor_mat, 4)

p_cor <- ggcorrplot(cor_mat,
  method = "square",
  type = "lower",
  lab = TRUE,
  lab_size = 4,
  colors = c("#2980B9", "white", "#C0392B"),
  title = "Pearson Correlation Matrix",
  ggtheme = theme_minimal(base_size = 12)
)
print(p_cor)


# (b) Fit Multiple Linear Regression Model

model <- lm(Y ~ X1 + X2 + X3, data = grocery)
summary(model)

# Tidy parameter table with 95% CIs
tidy(model, conf.int = TRUE)

# Multicollinearity (VIF)
vif(model)


# (c) Residuals & Box Plot of Residuals

# attach .fitted, .resid, .std.resid and .cooksd
diag_df <- augment(model, data = grocery) %>%
  mutate(Holiday_status = factor(X3, levels = c(0, 1), labels = c("Non-Holiday (0)", "Holiday (1)")))
p_box <- ggplot(diag_df, aes(x = "", y = .resid)) +
  geom_boxplot(fill = "#3498DB", alpha = 0.45, width = 0.4, outlier.color = "#E74C3C", outlier.size = 2.5) +
  geom_jitter(width = 0.08, alpha = 0.5, color = "#2C3E50", size = 1.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#E74C3C", linewidth = 0.8) +
  labs(title = "Distribution of MLR Residuals",
    subtitle = "Checking symmetry, median centering at zero, and potential outliers",
    x = NULL,
    y = "Residuals (Y - Ŷ)") +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
print(p_box)


# (d) Residual Diagnostic Plots & Normal Q-Q Plot

# Helper function to keep plots visually consistent
make_resid_plot <- function(df, x_var, x_lab, title_lab, add_smooth = TRUE) {
  p <- ggplot(df, aes(x = {{ x_var }}, y = .resid)) +
    geom_point(aes(color = Holiday_status), alpha = 0.8, size = 2.2) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "#E74C3C", linewidth = 0.8) +
    scale_color_manual(values = c("#2C3E50", "#E74C3C")) +
    labs(title = title_lab, x = x_lab, y = "Residuals", color = "Week Type")
  
  if (add_smooth) {
    p <- p + geom_smooth(method = "loess", se = FALSE, color = "#2980B9", linewidth = 0.8)
  }
  return(p)
}

p_res_fit <- make_resid_plot(diag_df, .fitted, "Fitted Values (Ŷ)", "Residuals vs. Fitted Values")
p_res_x1  <- make_resid_plot(diag_df, X1, "Cases Shipped (X1)", "Residuals vs. X1")
p_res_x2  <- make_resid_plot(diag_df, X2, "Indirect Cost % (X2)", "Residuals vs. X2")

# a boxplot + jitter 
p_res_x3 <- ggplot(diag_df, aes(x = Holiday_status, y = .resid, fill = Holiday_status)) +
  geom_boxplot(alpha = 0.4, width = 0.45, outlier.shape = NA) +
  geom_jitter(width = 0.1, alpha = 0.75, size = 2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#E74C3C", linewidth = 0.8) +
  scale_fill_manual(values = c("#2C3E50", "#E74C3C")) +
  labs(title = "Residuals vs. Holiday (X3)", x = "Holiday Status", y = "Residuals") +
  theme(legend.position = "none")

# Combine all 4 into a single 2x2 figure with shared legend
p_diag_grid <- (p_res_fit | p_res_x1) / (p_res_x2 | p_res_x3) +
  plot_layout(guides = "collect") +
  plot_annotation(
    title = "MLR Residual Diagnostics Panel",
    subtitle = "Blue curve = LOESS smoother; horizontal dashed line = zero residual"
  ) & theme(legend.position = "bottom")

print(p_diag_grid)

# Normal Probability Plot (Q-Q Plot)
p_qq <- ggplot(diag_df, aes(sample = .resid)) +
  stat_qq(color = "#2C3E50", size = 2.2, alpha = 0.8) +
  stat_qq_line(color = "#E74C3C", linewidth = 0.9, linetype = "dashed") +
  labs(title = "Normal Q-Q Plot of Residuals",
    subtitle = "Points closely tracking the red dashed line support normality",
    x = "Theoretical Quantiles",
    y = "Sample Quantiles (Residuals)")

print(p_qq)


# (e) Brown-Forsythe Test for Constant Error Variance (alpha = 0.01)

diag_df <- diag_df %>%
  mutate(bf_group = factor(
      if_else(rank(.fitted, ties.method = "first") <= 26, "Group 1 (Low Ŷ)", "Group 2 (High Ŷ)")
    )
  )

# Confirm balanced group sizes (26 and 26)
table(diag_df$bf_group)

# Brown-Forsythe = Levene's test centered at the median
bf_test <- leveneTest(.resid ~ bf_group, data = diag_df, center = median)
print(bf_test)


# (f) Overall Regression Significance (Global F-test, alpha = 0.05)
f_stat <- summary(model)$fstatistic
p_val_global <- pf(f_stat[1], f_stat[2], f_stat[3], lower.tail = FALSE)
cat(sprintf("Global F = %.4f (df1 = %d, df2 = %d), p-value = %.4e\n",
            f_stat[1], f_stat[2], f_stat[3], p_val_global))


# (g) Bonferroni Joint Confidence Intervals (95% family confidence for X1, X3)
# g = 2 parameters -> each CI uses 1 - alpha/g = 1 - 0.05/2 = 0.975
bonf_ci <- confint(model, parm = c("X1", "X3"), level = 0.975)
print(bonf_ci)

# Robust (HC3) standard errors
se <- sqrt(diag(vcovHC(model, type = "HC3")))

# Bonferroni 95% joint intervals
B <- qt(1 - 0.05/4, df.residual(model))
robust_ci <- cbind(lower = coef(model) - B * se,
                   upper = coef(model) + B * se)
robust_ci[c("X1", "X3"), ]

# (h) Coefficient of Multiple Determination (R^2 & Adjusted R^2)
cat(sprintf("Multiple R^2  = %.4f\nAdjusted R^2  = %.4f\n",
            summary(model)$r.squared, summary(model)$adj.r.squared))

# saving plots
ggsave("residual_diagnostics.png", p_diag_grid, width = 10, height = 7, dpi = 300, bg = "white")
ggsave("scatter_plot_matrix.png", p_matrix, width = 10, height = 7.5, dpi = 300, bg = "white")
ggsave("correlation_heatmap.png", p_cor,    width = 6.5, height = 5.5, dpi = 300, bg = "white")
ggsave("residual_boxplot.png",    p_box,    width = 6,   height = 5,   dpi = 300, bg = "white")
ggsave("normal_qq_plot.png",      p_qq,     width = 6.5, height = 5,   dpi = 300, bg = "white")
