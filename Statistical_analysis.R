# ============================================================
# GLOBAL SETUP
# ============================================================
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(tidyr)
  library(ggplot2)
  library(grid)   # for unit() used in PCA biplot arrows
})

# Save all plots to the current working directory
outdir <- getwd()

# Helper to save ggplot objects
save_gg <- function(p, filename, width = 8, height = 6, dpi = 300) {
  ggsave(filename = file.path(outdir, filename), plot = p,
         width = width, height = height, dpi = dpi, bg = "white")
}

# Helper to save base-R plotting code as PNG
save_base <- function(filename, code, width = 8, height = 6, res = 300, units = "in") {
  png(filename = file.path(outdir, filename), width = width, height = height,
      units = units, res = res, bg = "white")
  on.exit(dev.off(), add = TRUE)
  code()
}

# ============================================================
# TASK 1 — LOAD, CLEAN, SUMMARY, BASELINE VISUALS
# ============================================================

# 1) Load
df <- read.csv("advertising.csv", stringsAsFactors = FALSE)

# 2) Clean names: trim, replace spaces by _, Title Case
names(df) <- names(df) |>
  str_trim() |>
  str_replace_all(" +", " ") |>
  str_replace_all(" ", "_") |>
  str_to_title()

# 3) Structure & summary to console
print(names(df))
str(df)
summary(df)

# 4) Ensure numeric types (robust if any stray characters exist)
df$Tv        <- as.numeric(df$Tv)
df$Radio     <- as.numeric(df$Radio)
df$Newspaper <- as.numeric(df$Newspaper)
df$Sales     <- as.numeric(df$Sales)

print(sapply(df, class))

# 5) Missing values -> Option A: drop rows with any NA
df_clean <- df %>% tidyr::drop_na()

# 6) Remove duplicate rows (if any)
df_clean <- df_clean %>% distinct()

# 7) Outlier flags via IQR (flag only, do NOT remove)
flag_outliers <- function(x) {
  Q1  <- quantile(x, 0.25, na.rm = TRUE)
  Q3  <- quantile(x, 0.75, na.rm = TRUE)
  IQR <- Q3 - Q1
  lower <- Q1 - 1.5 * IQR
  upper <- Q3 + 1.5 * IQR
  x < lower | x > upper
}

df_clean <- df_clean %>%
  mutate(
    Out_TV        = flag_outliers(Tv),
    Out_Radio     = flag_outliers(Radio),
    Out_Newspaper = flag_outliers(Newspaper),
    Out_Sales     = flag_outliers(Sales)
  )

print(colSums(df_clean[, grepl("^Out_", names(df_clean))]))

# 8) Save cleaned data
write.csv(df_clean, "advertising_cleaned.csv", row.names = FALSE)

# 9) Summary statistics (mean, sd, min, q1, median, q3, max) and save
nums <- df_clean %>% dplyr::select(where(is.numeric))
summary_tbl <- nums %>%
  summarise(across(
    everything(),
    list(
      mean   = ~ mean(.x, na.rm = TRUE),
      sd     = ~ sd(.x, na.rm = TRUE),
      min    = ~ min(.x, na.rm = TRUE),
      q1     = ~ quantile(.x, 0.25, na.rm = TRUE),
      median = ~ median(.x, na.rm = TRUE),
      q3     = ~ quantile(.x, 0.75, na.rm = TRUE),
      max    = ~ max(.x, na.rm = TRUE)
    )
  )) %>%
  pivot_longer(everything(),
               names_to = c("variable", "stat"),
               names_sep = "_",
               values_to = "value") %>%
  pivot_wider(names_from = stat, values_from = value) %>%
  arrange(variable) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))

print(summary_tbl)
write.csv(summary_tbl, "summary_statistics.csv", row.names = FALSE)

# 10) Visualisations for Task 1
df_long <- nums %>%
  pivot_longer(everything(), names_to = "variable", values_to = "value")

p_hist <- ggplot(df_long, aes(x = value)) +
  geom_histogram(bins = 30, color = "white", fill = "#1f77b4", alpha = 0.9) +
  geom_density(aes(y = after_stat(count)), color = "#d62728", linewidth = 0.9) +
  facet_wrap(~ variable, scales = "free", ncol = 2) +
  labs(title = "Distributions (Histogram + Density) by Variable",
       x = "Value", y = "Count") +
  theme_minimal(base_size = 12)
save_gg(p_hist, "01_Task1_histograms_density.png")

p_box <- ggplot(df_long, aes(x = variable, y = value)) +
  geom_boxplot(fill = "#ffbf00", outlier.color = "#d62728", alpha = 0.9) +
  coord_flip() +
  labs(title = "Boxplots by Variable", x = "", y = "Value") +
  theme_minimal(base_size = 12)
save_gg(p_box, "02_Task1_boxplots.png")

# ============================================================
# TASK 2 — CORRELATIONS & BASIC SCATTERPLOTS
# ============================================================

df_clean <- read.csv("advertising_cleaned.csv", stringsAsFactors = FALSE)
vars  <- c("Tv", "Radio", "Newspaper", "Sales")
preds <- c("Tv", "Radio", "Newspaper")

# 1) Pearson correlation matrix and p-value matrix
cm <- cor(df_clean[, vars], use = "pairwise.complete.obs", method = "pearson")
print(round(cm, 3))

pval_mat <- function(dat) {
  v <- colnames(dat); n <- length(v)
  P <- matrix(NA_real_, n, n); colnames(P) <- rownames(P) <- v
  diag(P) <- 1
  for (i in 1:(n-1)) for (j in (i+1):n) {
    ct <- cor.test(dat[[i]], dat[[j]], method = "pearson")
    P[i,j] <- P[j,i] <- ct$p.value
  }
  P
}
print(round(pval_mat(df_clean[, vars]), 4))

# 2) Pairwise scatterplot matrix (base R) — save
save_base("03_Task2_pairs_matrix.png", function() {
  pairs(df_clean[, vars], main = "Pairwise Scatterplots", pch = 19, col = "#1f77b430")
})

# 3) Sales vs each predictor with regression line (base R) — save 3 files
for (v in preds) {
  fn <- sprintf("04_Task2_sales_vs_%s.png", tolower(v))
  save_base(fn, function() {
    plot(df_clean[[v]], df_clean$Sales,
         pch = 19, col = "#1f77b430",
         xlab = v, ylab = "Sales",
         main = paste("Sales vs", v))
    abline(lm(df_clean$Sales ~ df_clean[[v]]), col = "red", lwd = 2)
  })
}

# ============================================================
# TASK 3 — SIMPLE LINEAR REGRESSION (Sales ~ Tv)
# ============================================================

fit <- lm(Sales ~ Tv, data = df_clean)
print(summary(fit))

# Coeff table
coef_tab_simple <- data.frame(
  Term      = rownames(summary(fit)$coefficients),
  Estimate  = summary(fit)$coefficients[, "Estimate"],
  Std_Error = summary(fit)$coefficients[, "Std. Error"],
  t_value   = summary(fit)$coefficients[, "t value"],
  p_value   = summary(fit)$coefficients[, "Pr(>|t|)"],
  row.names = NULL
)
print(coef_tab_simple)

# 95% CI & key metrics
print(confint(fit))
model_metrics_simple <- list(R2 = summary(fit)$r.squared,
                             R2_adj = summary(fit)$adj.r.squared,
                             Residual_SE = summary(fit)$sigma)
print(model_metrics_simple)

# RMSE
rmse_simple <- sqrt(mean(resid(fit)^2)); print(rmse_simple)

# Diagnostics — base plots (3 files)
save_base("05_Task3_residuals_vs_tv.png", function() {
  plot(df_clean$Tv, resid(fit),
       pch = 19, col = "#1f77b440",
       xlab = "TV Advertising Spend", ylab = "Residuals",
       main = "Residuals vs TV (Linearity Check)")
  abline(h = 0, col = "red", lwd = 2)
})
save_base("06_Task3_residuals_hist.png", function() {
  hist(resid(fit), breaks = 20, col = "lightblue",
       main = "Histogram of Residuals", xlab = "Residuals")
})
save_base("07_Task3_residuals_qqplot.png", function() {
  qqnorm(resid(fit), pch = 19, col = "#1f77b440",
         main = "Normal Q–Q Plot of Residuals (Simple Regression)")
  qqline(resid(fit), col = "red", lwd = 2)
})

# Scatter + fitted line — base and ggplot
save_base("08_Task3_sales_vs_tv_base.png", function() {
  plot(df_clean$Tv, df_clean$Sales, pch = 19, col = "#1f77b440",
       xlab = "TV Advertising Spend", ylab = "Sales",
       main = "Sales vs TV with Fitted Regression Line")
  abline(fit, col = "red", lwd = 2)
})

p_tv <- ggplot(df_clean, aes(x = Tv, y = Sales)) +
  geom_point(alpha = 0.4, colour = "#1f77b4") +
  geom_smooth(method = "lm", se = TRUE, colour = "red", linewidth = 1) +
  labs(title = "Sales vs TV Advertising with 95% Confidence Band",
       x = "TV Advertising Spend", y = "Sales") +
  theme_minimal(base_size = 12)
save_gg(p_tv, "09_Task3_sales_vs_tv_gg.png")

# Influence diagnostics (printed); keep objects for Task 6
cooks_d  <- cooks.distance(fit)
hat_vals <- hatvalues(fit)
stud_res <- rstudent(fit)
n <- nrow(df_clean); p <- length(coef(fit))
cook_thr <- 4 / n; lev_thr <- 3 * p / n
print(which(cooks_d > cook_thr))
print(which(hat_vals > lev_thr))
print(which(abs(stud_res) > 3))

# ============================================================
# TASK 4 — MULTIPLE LINEAR REGRESSION (Sales ~ Tv + Radio + Newspaper)
# ============================================================

fit_m <- lm(Sales ~ Tv + Radio + Newspaper, data = df_clean)
print(summary(fit_m))

model_table <- data.frame(
  Term      = rownames(summary(fit_m)$coefficients),
  Estimate  = summary(fit_m)$coefficients[, "Estimate"],
  Std_Error = summary(fit_m)$coefficients[, "Std. Error"],
  t_value   = summary(fit_m)$coefficients[, "t value"],
  p_value   = summary(fit_m)$coefficients[, "Pr(>|t|)"],
  row.names = NULL
)
print(model_table)

# Newspaper-only (for comparison)
fit_news <- lm(Sales ~ Newspaper, data = df_clean)
print(summary(fit_news))

performance <- data.frame(
  Model  = c("Multiple Regression", "Newspaper Only"),
  R2     = c(summary(fit_m)$r.squared, summary(fit_news)$r.squared),
  Adj_R2 = c(summary(fit_m)$adj.r.squared, summary(fit_news)$adj.r.squared)
)
print(performance)

# Actual vs Fitted (ggplot)
p_avf <- ggplot(data.frame(Fitted = fitted(fit_m), Actual = df_clean$Sales),
                aes(x = Fitted, y = Actual)) +
  geom_point(alpha = 0.4, colour = "#1f77b4") +
  geom_smooth(method = "lm", se = FALSE, colour = "red", linewidth = 1) +
  labs(title = "Actual Sales vs Fitted Sales (Multiple Regression)",
       x = "Fitted Sales", y = "Actual Sales") +
  theme_minimal(base_size = 12)
save_gg(p_avf, "10_Task4_actual_vs_fitted_multiple.png")

# Added-variable (partial regression) plots — save 3 files
partial_reg_plot <- function(model, variable) {
  rY <- resid(lm(model$model$Sales ~ ., data = model$model[, !(names(model$model) %in% variable)]))
  rX <- resid(lm(model$model[[variable]] ~ ., data = model$model[, !(names(model$model) %in% c("Sales", variable))]))
  ggplot(data.frame(rX = rX, rY = rY), aes(x = rX, y = rY)) +
    geom_point(alpha = 0.4, colour = "#1f77b4") +
    geom_smooth(method = "lm", se = FALSE, colour = "red") +
    labs(title = paste("Added-Variable Plot for", variable),
         x = paste(variable, "(Residualised)"), y = "Sales (Residualised)") +
    theme_minimal(base_size = 12)
}
save_gg(partial_reg_plot(fit_m, "Tv"),        "11_Task4_avp_Tv.png")
save_gg(partial_reg_plot(fit_m, "Radio"),     "12_Task4_avp_Radio.png")
save_gg(partial_reg_plot(fit_m, "Newspaper"), "13_Task4_avp_Newspaper.png")

# ============================================================
# TASK 5 — DIAGNOSTICS FOR MULTIPLE REGRESSION
# ============================================================

save_base("14_Task5_residuals_vs_fitted_multiple.png", function() {
  plot(fitted(fit_m), resid(fit_m),
       pch = 19, col = "#1f77b440",
       xlab = "Fitted Values", ylab = "Residuals",
       main = "Residuals vs Fitted (Multiple Regression)")
  abline(h = 0, col = "red", lwd = 2)
  lines(lowess(fitted(fit_m), resid(fit_m)), col = "orange", lwd = 2)
})
save_base("15_Task5_qqplot_multiple.png", function() {
  qqnorm(resid(fit_m), pch = 19, col = "#1f77b440",
         main = "Normal Q–Q Plot of Residuals")
  qqline(resid(fit_m), col = "red", lwd = 2)
})

stud_res_m <- rstudent(fit_m)
lev_m      <- hatvalues(fit_m)
cook_m     <- cooks.distance(fit_m)
n_m <- nrow(df_clean); p_m <- length(coef(fit_m))
lev_thr3 <- 3 * p_m / n_m; cook_thr_m <- 4 / n_m
print(which(abs(stud_res_m) > 3))
print(which(lev_m > lev_thr3))
print(which(cook_m > cook_thr_m))
print(head(order(cook_m, decreasing = TRUE), 10))

# ============================================================
# TASK 6 — MODEL COMPARISON (Simple vs Multiple)
# ============================================================

fit_simple <- lm(Sales ~ Tv, data = df_clean) # already fit as 'fit', but keep explicit
df_compare <- data.frame(
  Actual            = df_clean$Sales,
  Fitted_Simple     = fitted(fit_simple),
  Fitted_Multiple   = fitted(fit_m),
  Residuals_Simple  = resid(fit_simple),
  Residuals_Multiple= resid(fit_m)
)

# R^2 bar chart
performance_plot <- data.frame(
  Model = c("Simple (TV Only)", "Multiple (TV + Radio + Newspaper)"),
  R2    = c(summary(fit_simple)$r.squared, summary(fit_m)$r.squared)
)
p_r2 <- ggplot(performance_plot, aes(x = Model, y = R2, fill = Model)) +
  geom_col(alpha = 0.85) +
  scale_fill_manual(values = c("#1f77b4", "#2ca02c")) +
  labs(title = "R² Comparison: Simple vs Multiple Regression",
       x = "Model", y = "R² Value") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none")
save_gg(p_r2, "16_Task6_R2_comparison.png")

# Actual vs Fitted — simple & multiple
p_avf_simple <- ggplot(df_compare, aes(x = Fitted_Simple, y = Actual)) +
  geom_point(alpha = 0.4, colour = "#1f77b4") +
  geom_smooth(method = "lm", se = FALSE, colour = "red") +
  labs(title = "Actual vs Fitted – Simple Regression (TV Only)",
       x = "Fitted Values (Simple Model)", y = "Actual Sales") +
  theme_minimal()
save_gg(p_avf_simple, "17_Task6_actual_vs_fitted_simple.png")

p_avf_multi <- ggplot(df_compare, aes(x = Fitted_Multiple, y = Actual)) +
  geom_point(alpha = 0.4, colour = "#2ca02c") +
  geom_smooth(method = "lm", se = FALSE, colour = "red") +
  labs(title = "Actual vs Fitted – Multiple Regression",
       x = "Fitted Values (Multiple Model)", y = "Actual Sales") +
  theme_minimal()
save_gg(p_avf_multi, "18_Task6_actual_vs_fitted_multiple.png")

# Residual histograms
p_resid_simple <- ggplot(df_compare, aes(x = Residuals_Simple)) +
  geom_histogram(binwidth = 0.5, fill = "#1f77b4", alpha = 0.7) +
  labs(title = "Residual Distribution – Simple Regression", x = "Residuals", y = "Count") +
  theme_minimal()
save_gg(p_resid_simple, "19_Task6_residuals_hist_simple.png")

p_resid_multi <- ggplot(df_compare, aes(x = Residuals_Multiple)) +
  geom_histogram(binwidth = 0.5, fill = "#2ca02c", alpha = 0.7) +
  labs(title = "Residual Distribution – Multiple Regression", x = "Residuals", y = "Count") +
  theme_minimal()
save_gg(p_resid_multi, "20_Task6_residuals_hist_multiple.png")

# ============================================================
# TASK 7 — ANOVA & T-TESTS
# ============================================================

num_vars <- c("Tv", "Radio", "Newspaper")
dv <- "Sales"

# 7.1 Split Sales into two groups
median_sales <- median(df_clean[[dv]], na.rm = TRUE)
df_clean$Sales_split2 <- factor(ifelse(df_clean[[dv]] <= median_sales, "Low", "High"),
                                levels = c("Low", "High"))

run_two_group_tests <- function(x, group_factor) {
  d <- data.frame(x = x, g = group_factor) |> na.omit()
  shapiro_p <- by(d$x, d$g, function(z) if (length(z) >= 3) shapiro.test(z)$p.value else NA_real_)
  var_p     <- if (length(unique(d$g)) == 2) var.test(x ~ g, data = d)$p.value else NA_real_
  normal_ok <- all(!is.na(shapiro_p)) && all(shapiro_p > 0.05)
  var_equal <- !is.na(var_p) && var_p > 0.05
  
  if (normal_ok && var_equal) {
    tt <- t.test(x ~ g, data = d, var.equal = TRUE); test_used <- "Student t-test (equal variances)"
  } else if (normal_ok) {
    tt <- t.test(x ~ g, data = d, var.equal = FALSE); test_used <- "Welch t-test (unequal variances)"
  } else {
    tt <- wilcox.test(x ~ g, data = d, exact = FALSE, conf.int = TRUE); test_used <- "Wilcoxon rank-sum test"
  }
  
  list(test_used = test_used, shapiro_p = unclass(shapiro_p), var_eq_p = var_p,
       stat = unname(tt$statistic), p_value = tt$p.value,
       ci = if (!is.null(tt$conf.int)) tt$conf.int else c(NA, NA))
}

two_group_results <- do.call(rbind, lapply(num_vars, function(v) {
  out <- run_two_group_tests(df_clean[[v]], df_clean$Sales_split2)
  data.frame(
    Variable       = v,
    Test           = out$test_used,
    Shapiro_Low_p  = ifelse(length(out$shapiro_p) >= 1, out$shapiro_p[[1]], NA),
    Shapiro_High_p = ifelse(length(out$shapiro_p) >= 2, out$shapiro_p[[2]], NA),
    VarEq_F_p      = out$var_eq_p,
    Stat           = out$stat,
    P_value        = out$p_value,
    CI_low         = out$ci[1],
    CI_high        = out$ci[2]
  )
}))
print(two_group_results)

# Boxplots by Sales_split2
df2_long <- reshape(
  df_clean[, c("Sales_split2", num_vars)],
  varying = num_vars, v.names = "Value", timevar = "Variable",
  times = num_vars, direction = "long"
)
df2_long$Variable <- factor(df2_long$Variable, levels = num_vars)
p_split2 <- ggplot(df2_long, aes(x = Sales_split2, y = Value, fill = Sales_split2)) +
  geom_boxplot(alpha = 0.8, outlier.alpha = 0.4) +
  facet_wrap(~ Variable, scales = "free_y") +
  scale_fill_manual(values = c("Low" = "#9ecae1", "High" = "#3182bd")) +
  labs(title = "Predictor Distributions by Sales_split2 (Low vs High)", x = "Sales group", y = "Value") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none")
save_gg(p_split2, "21_Task7_split2_boxplots.png")

# 7.2 Split into four groups (quartiles)
qtiles <- quantile(df_clean[[dv]], probs = c(0, .25, .50, .75, 1), na.rm = TRUE)
labels4 <- c("Low", "Medium", "High", "Extreme")
df_clean$Sales_split4 <- cut(df_clean[[dv]], breaks = unique(qtiles), include.lowest = TRUE, labels = labels4)

run_k_group_tests <- function(x, group_factor) {
  d <- data.frame(x = x, g = droplevels(group_factor)) |> na.omit()
  shapiro_p <- by(d$x, d$g, function(z) if (length(z) >= 3) shapiro.test(z)$p.value else NA_real_)
  bart_p    <- if (length(unique(d$g)) > 1) bartlett.test(x ~ g, data = d)$p.value else NA_real_
  normal_ok <- all(!is.na(shapiro_p)) && all(shapiro_p > 0.05)
  hom_var   <- !is.na(bart_p) && bart_p > 0.05
  
  if (normal_ok && hom_var) {
    fit <- aov(x ~ g, data = d); p <- summary(fit)[[1]][["Pr(>F)"]][1]; test_used <- "One-way ANOVA"; model <- fit
  } else {
    kw <- kruskal.test(x ~ g, data = d); p <- kw$p.value; test_used <- "Kruskal–Wallis"; model <- NULL
  }
  list(test_used = test_used, shapiro_p = unclass(shapiro_p), bartlett_p = bart_p, p_value = p, model = model)
}

k_group_results <- do.call(rbind, lapply(num_vars, function(v) {
  out <- run_k_group_tests(df_clean[[v]], df_clean$Sales_split4)
  data.frame(Variable = v, Test = out$test_used,
             Shapiro_p_min = suppressWarnings(min(as.numeric(out$shapiro_p), na.rm = TRUE)),
             Bartlett_p    = out$bartlett_p, P_value = out$p_value)
}))
print(k_group_results)

df4_long <- reshape(
  df_clean[, c("Sales_split4", num_vars)],
  varying = num_vars, v.names = "Value", timevar = "Variable",
  times = num_vars, direction = "long"
)
df4_long$Variable <- factor(df4_long$Variable, levels = num_vars)
p_split4 <- ggplot(df4_long, aes(x = Sales_split4, y = Value, fill = Sales_split4)) +
  geom_boxplot(alpha = 0.85, outlier.alpha = 0.4) +
  facet_wrap(~ Variable, scales = "free_y") +
  scale_fill_manual(values = c("Low"="#c6dbef","Medium"="#9ecae1","High"="#6baed6","Extreme"="#3182bd")) +
  labs(title = "Predictor Distributions by Sales_split4 (Quartiles)", x = "Sales group (quartiles)", y = "Value") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none")
save_gg(p_split4, "22_Task7_split4_boxplots.png")

# 7.3 Post‑hoc tests (print to console)
run_posthoc <- function(variable) {
  x <- df_clean[[variable]]
  used <- k_group_results$Test[k_group_results$Variable == variable]
  if (used == "One-way ANOVA") {
    fit <- aov(x ~ df_clean$Sales_split4); return(list(Variable = variable, Method = "Tukey HSD (ANOVA)", Result = TukeyHSD(fit)))
  } else {
    return(list(Variable = variable, Method = "Pairwise Wilcoxon (Holm-adjusted)",
                Result = pairwise.wilcox.test(x, df_clean$Sales_split4, p.adjust.method = "holm", exact = FALSE)))
  }
}
ph_list <- lapply(num_vars, run_posthoc)
for (i in seq_along(ph_list)) {
  cat("\n-----------------------------\n")
  cat("Post-hoc for:", ph_list[[i]]$Variable, "\n")
  cat("Method:", ph_list[[i]]$Method, "\n")
  print(ph_list[[i]]$Result)
}

# ============================================================
# TASK 8 — PCA & HIERARCHICAL CLUSTERING
# ============================================================

df_num <- df_clean[, c("Tv", "Radio", "Newspaper", "Sales")]
pca_model <- prcomp(df_num, scale. = TRUE)

# Scree plot (base)
save_base("23_Task8_pca_scree.png", function() {
  var_explained <- pca_model$sdev^2 / sum(pca_model$sdev^2)
  plot(var_explained, type = "b", pch = 19, col = "blue",
       xlab = "Principal Component", ylab = "Variance Explained", main = "PCA Scree Plot")
  lines(cumsum(var_explained), type = "b", col = "red", pch = 19)
  legend("topright", legend = c("Individual Variance", "Cumulative Variance"),
         col = c("blue", "red"), pch = 19)
})

# PCA biplot (clean ggplot)
scores   <- as.data.frame(pca_model$x[, 1:2]); names(scores) <- c("PC1","PC2")
loadings <- as.data.frame(pca_model$rotation[, 1:2]); names(loadings) <- c("PC1","PC2")
arrow_scale <- 3
loadings_scaled <- transform(loadings, PC1 = PC1 * arrow_scale, PC2 = PC2 * arrow_scale)

p_biplot <- ggplot(scores, aes(PC1, PC2)) +
  geom_point(alpha = 0.4, colour = "grey30") +
  geom_segment(data = loadings_scaled,
               aes(x = 0, y = 0, xend = PC1, yend = PC2),
               arrow = arrow(length = unit(0.2, "cm")),
               colour = "red", linewidth = 1.2) +
  geom_text(data = transform(loadings_scaled, var = row.names(loadings_scaled)),
            aes(x = PC1, y = PC2, label = var), colour = "red", size = 5, vjust = -0.8) +
  labs(taitle = "PCA Biplot (Clean — No Observation Labels)") +
  theme_minimal()
save_gg(p_biplot, "24_Task8_pca_biplot.png")

# Hierarchical clustering — dendrogram (base) without labels
save_base("25_Task8_hclust_dendrogram.png", function() {
  dist_matrix <- dist(scale(df_num))
  hc <- hclust(dist_matrix, method = "ward.D2")
  plot(hc, labels = FALSE, main = "Hierarchical Clustering Dendrogram",
       xlab = "Observations", ylab = "Height")
  rect.hclust(hc, k = 3, border = "red")
})

# ============================ END ============================
cat("\nAll figures saved to:", outdir, "\n")                                                                                           