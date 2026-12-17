# Weekly labour hours: multiple regression in R

**Objective:** Assess how cases shipped, indirect cost % and holiday weeks relate to labour hours.

**Data:** 52 weeks, one distribution centre (Kutner et al.; not included).

**Methods:** OLS, residual diagnostics, Brown-Forsythe test, Bonferroni intervals, HC3 errors.

**Results:** R² = 0.69. Holiday weeks averaged about 624 more hours, adjusted for the other predictors. Error variance was not constant.

**Limitations:** Observational, one centre, only 6 holiday weeks.

**To run:** Save the data as `grocery.csv`, then run `analysis.R`.

## Plots

### Scatter Plot Matrix
![Scatter Plot Matrix](Scatter_plot_matrix.png)

### Correlation Heatmap
![Correlation Heatmap](correlation_heatmap.png)

### Residual Diagnostics
![Diagnostics](residual_diagnostics.png)

### Normal Q-Q Plot
![Normal Q-Q Plot](normal_qq_plot.png)

### Residual Boxplot
![Residual Boxplot](residual_boxplot.png)
