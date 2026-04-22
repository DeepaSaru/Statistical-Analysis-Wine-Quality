# ==============================================================================
#                               PROJECT INFORMATION
# ------------------------------------------------------------------------------
# Title        : Wine Quality Analysis, Statistical Modelling, and Regression
# Author       : Deepa Ramu
# Student ID   : @00801743
# Course/Module: Applied Statistics and Data Visualization
# Description  :
#   This R script performs comprehensive analysis of red and white wine datasets,
#   including data cleaning, exploratory data analysis (EDA), data transformation,
#   statistical hypothesis testing, and predictive modelling. Models implemented
#   include linear regression, multiple regression, ordinal logistic regression,
#   random forest, and XGBoost. Insights from EDA and statistical tests guide
#   feature selection and model interpretation. Final model comparisons are
#   provided to identify the best-performing approach.
# ==============================================================================


# ==============================================================================
#                            TABLE OF CONTENTS
# ------------------------------------------------------------------------------
# 1. Load Libraries 
# 2. Data Import (Red & White) & Exploratory Data Analysis (EDA)
#       - 2.1 Data Import
#       - 2.2 Initial Data Examination (Dimensions,Structure....)
#       - 2.3 Duplicate Detection and Removal
#       - 2.4 Overview of Wine Quality Distribution
#       - 2.5 Scatterplots – Relationship Between Chemical Attributes and Quality
#       - 2.6 Distribution Analysis – Histograms & Density Curves
#       - 2.7 Boxplots – Outlier Detection
#       - 2.8 Yeo–Johnson Transformation: Skewness Correction
#       - 2.9 Density Plots: Pre vs. Post Yeo–Johnson
#       - 3.0 Box Plots: Pre vs. Post Yeo–Johnson
#       - 3.1 Correlation Heatmaps (Spearman)
#       - 3.2 Feature Insights for Later Modelling
#       - 3.3 Summary of EDA Insights
# 3. Statistical Tests (Hypothesis Testing)
#       - 3.1 Test 1 – Spearman Rank Correlation
#       - 3.2 Test 2 – Correlation Significance (Spearman cor.test)
#       - 3.3 Test 3 – Kruskal–Wallis Test (Non-parametric ANOVA)
#       - 3.4 Test 4 – One-way ANOVA / Welch’s ANOVA (Alcohol ~ Quality)
#       - 3.5 Summary of Hypothesis Testing
# 4. Regression Problems
#       - 4.1 Model 1 — Simple Linear Regression (SLR)
#       - 4.2 Model 2 — Multiple Linear Regression (MLR)
#       - 4.3 Model 3 — Ordinal Logistic Regression (OLR)
#.      - 4.4 Model 4 — Random Forest Regression (RF)
#       - 4.5 Model 5 — XGBoost Regression (XGB)
#       - 4.6 Model Comparison Summary
# 5. Model Comparision
# ==============================================================================


# ==============================================================================
# 1. Install & Load Required Packages
# ==============================================================================

# ---- List of all packages used in the script ---
packages <- c(
  "tidyverse", "magrittr",     # Data wrangling + pipes
  "ggplot2", "gridExtra",      # Visualisation
  "corrplot", "ggcorrplot",    
  "bestNormalize",             # Transformation
  "MASS", "car",               # Statistical modelling
  "randomForest", "caret",     # Machine learning
  "xgboost",                   # XGBoost backend
  "knitr"                      # Tables
)

# --- Install missing packages automatically ---
installed <- packages %in% installed.packages()
if (any(!installed)) {
  install.packages(packages[!installed])
}

# --- Load all packages ---
lapply(packages, library, character.only = TRUE)

COL_RED    <- "#B2182B"   # Red Wine
COL_WHITE  <- "#2166AC"   # White Wine

# ==============================================================================
# 2. Data Import (Red & White) & Exploratory Data Analysis (EDA)
# ==============================================================================

# --- Load Red Wine Dataset ---
red <- read.csv("winequality-red.csv", header = TRUE)

# --- Load White Wine Dataset ---
white <- read.csv("winequality-white.csv", header = TRUE)

# --- Dimensions ---
dim(red)
dim(white)

# --- Structure Overview ---
str(red)
str(white)

# --- Summary Statistics ---
summary(red)
summary(white)

# --- Missing Values ---
colSums(is.na(red))
colSums(is.na(white))

# --- BEFORE removing duplicates ---
dup_red_before   <- sum(duplicated(red))
dup_white_before <- sum(duplicated(white))

cat(paste0("Red Wine – Duplicate Rows (Before): ", dup_red_before, "\n"))
cat(paste0("White Wine – Duplicate Rows (Before): ", dup_white_before, "\n"))

# --- REMOVE duplicates ---
red   <- red[!duplicated(red), ]
white <- white[!duplicated(white), ]

# --- AFTER removing duplicates ---
dup_red_after   <- sum(duplicated(red))
dup_white_after <- sum(duplicated(white))

cat("\nAfter Removing Duplicates:\n")
cat(paste0("Red Wine – Duplicate Rows (After): ", dup_red_after, "\n"))
cat(paste0("White Wine – Duplicate Rows (After): ", dup_white_after, "\n"))

# --- DependentVariable - Quality Distribution ---
table(red$quality)
table(white$quality)

#===============================================================================
# --- Frequency of Each Quality Score in Red vs White Wine ---
#===============================================================================

# Combine red and white wine quality counts into one dataset
red %>%
  count(quality) %>%
  mutate(type = "Red") %>%
  bind_rows(
    white %>%
      count(quality) %>%
      mutate(type = "White")
  ) %>%
  
  # Start bar plot: quality on x-axis, counts on y-axis, grouped by wine type
  ggplot(aes(x = factor(quality), y = n, fill = type)) +
  
  # Create side-by-side bars
  geom_bar(stat = "identity", position = "dodge") +
  
  # Add counts above bars
  geom_text(
    aes(label = n),
    position = position_dodge(width = 0.9),
    vjust = -0.4,
    size = 3.5
  ) +
  
  # Apply custom colour palette
  scale_fill_manual(
    values = c(
      "Red"   = COL_RED,    # "#B2182B"
      "White" = COL_WHITE   # "#2166AC"
    )
  ) +
  
  # Clean minimalist theme and labels
  theme_minimal(base_size = 14) +
  labs(
    title = "Red vs White Wine – Quality Distribution",
    x = "Quality Score",
    y = "Count",
    fill = "Wine Type"
  )

# ==============================================================================
# ---Scatterplots: Assessing Linear Relationship Between Variables and Quality ---
# ==============================================================================

plot_scatter_vs_quality <- function(data, wine_name) {
  
  # Select colour palette based on wine type
  point_col <- ifelse(wine_name == "Red", COL_RED, COL_WHITE)
  line_col  <- ifelse(wine_name == "Red", COL_RED, COL_WHITE)
  
  data %>%
    # Convert all variables (except quality) into long format for faceting
    pivot_longer(cols = -quality, names_to = "variable", values_to = "value") %>%
    
    # Build scatterplot: each variable against quality
    ggplot(aes(x = value, y = quality)) +
    
    # Plot raw data points
    geom_point(alpha = 0.35, color = point_col, size = 1.2) +
    # Add linear regression line for trend interpretation
    geom_smooth(method = "lm", se = FALSE, color = line_col, linewidth = 0.8) +
    
    # Create separate panels for each variable
    facet_wrap(~ variable, scales = "free", ncol = 3) +
    
    theme_minimal(base_size = 14) +
    
    # Titles and axis labels
    labs(
      title = paste("Scatterplots of Variables vs Quality –", wine_name, "Wine"),
      subtitle = "Linear Trend Added for Visual Interpretation",
      x = "Value",
      y = "Quality"
    )
}

# Generate scatterplots for red and white wines
plot_scatter_vs_quality(red, "Red")
plot_scatter_vs_quality(white, "White")

# ==============================================================================
# --- Histogram + Density Plots ---
# ==============================================================================

plot_hist_density <- function(data, wine_name) {
  
  # Choose fill and line colours based on wine type
  fill_col    <- ifelse(wine_name == "Red", COL_RED,  COL_WHITE)
  density_col <- ifelse(wine_name == "Red", COL_RED,  COL_WHITE)
  
  data %>%
    # Pivot all variables into long format for faceted plotting
    pivot_longer(
      cols = everything(),
      names_to = "var",
      values_to = "value"
    ) %>%
    
    # Start histogram–density plot
    ggplot(aes(value)) +
    
    # Histogram showing distribution (scaled to density)
    geom_histogram(
      aes(y = after_stat(density)),
      bins = 30,
      fill = fill_col,
      color = "black",
      alpha = 0.7
    ) +
    
    # Density curve overlay for smooth distribution shape
    geom_density(
      color = density_col,
      linewidth = 1
    ) +
    
    # Create a separate panel for each variable
    facet_wrap(~ var, scales = "free", ncol = 4) +
    
    theme_minimal(base_size = 14) +
    
    # Titles and axis labels
    labs(
      title = paste(wine_name, "Wine – Histograms with Density Curves"),
      x = "Value",
      y = "Density"
    )
}

# Generate plots for red and white wines
plot_hist_density(red, "Red")
plot_hist_density(white, "White")

# ==============================================================================
# --- Boxplots (Outlier Visualisation) ---
# ==============================================================================

plot_boxplots <- function(data, wine_name) {
  
  # Select only numeric variables for scaling and boxplots
  data_num <- data[, sapply(data, is.numeric)]
  # Alternative tidyverse version:
  # data_num <- data %>% select(where(is.numeric))
  
  # Standardise all numeric variables using Z-scores
  data_scaled <- scale(data_num)
  data_scaled <- as.data.frame(data_scaled)
  
  data_scaled %>%
    # Convert to long format so each variable becomes a separate boxplot
    pivot_longer(
      cols = everything(),
      names_to = "var",
      values_to = "value"
    ) %>%
    
    # Build boxplot (variables reordered by median for readability)
    ggplot(aes(x = reorder(var, value, FUN = median), y = value)) +
    
    geom_boxplot(
      fill = "grey85",                  # neutral fill for low cognitive load
      color = "black",
      outlier.color = COL_RED,          # consistent colour for outliers
      outlier.size = 1.8,
      alpha = 0.8
    ) +
    
    coord_flip() +                       # flip axes for easier variable names
    theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(size = 18, face = "bold", hjust = 0.5),
      axis.title = element_text(size = 14, face = "bold"),
      axis.text = element_text(size = 12),
      panel.grid.major.y = element_blank()  # cleaner background
    ) +
    
    # Titles and axis labels
    labs(
      title = paste(wine_name, "Wine – Scaled Boxplots (Z-score)"),
      x = "Variables",
      y = "Scaled Values (Z-score)"
    )
}

# Generate plots for red and white wines
plot_boxplots(red, "Red")
plot_boxplots(white, "White")

#===============================================================================
#  Yeo–Johnson Transformation
#  => Normalises all numeric variables
#  => Corrects skewness and safely handles zeros & negative values
#===============================================================================

#-------------------------------------------------------------------------------
# Function: Apply Yeo–Johnson transformation to all numeric variables
# (except the 'quality' variable)
#-------------------------------------------------------------------------------

yeojohnson_df <- function(df) {
  df %>%
    mutate(across(
      # Select all numeric columns except 'quality'
      where(is.numeric) & !matches("quality"),
      
      # Apply the bestNormalize Yeo–Johnson transformation
      ~ bestNormalize(.x, allow_lam_equiv = TRUE)$x.t
    ))
}

#------------------------------------------------------------------------------
# Apply transformation separately to red and white wine datasets
#------------------------------------------------------------------------------

wine_red_transformed   <- yeojohnson_df(red)
wine_white_transformed <- yeojohnson_df(white)

#------------------------------------------------------------------------------
# Compare variable distributions BEFORE and AFTER transformation
#------------------------------------------------------------------------------

# Alcohol (red wine)
summary(red$alcohol)                   # original values
summary(wine_red_transformed$alcohol)  # transformed values

# Density (white wine)
summary(white$density)                      # original values
summary(wine_white_transformed$density)     # transformed values

#===============================================================================
# --- Density Plots: Before vs After Transformation (by Wine Type) ---
#===============================================================================

# Create BEFORE dataset
red_before   <- red %>% mutate(type = "Red",    stage = "Before")
white_before <- white %>% mutate(type = "White", stage = "Before")

# Create AFTER dataset
red_after   <- wine_red_transformed %>% mutate(type = "Red",    stage = "After")
white_after <- wine_white_transformed %>% mutate(type = "White", stage = "After")

# Combine all
wine_compare <- bind_rows(red_before, white_before,
                          red_after, white_after)

plot_density_before_after <- function(data, wine_name) {
  
  data %>%
    pivot_longer(
      cols = c(-type, -stage), 
      names_to = "var",
    ) %>%
    ggplot(aes(x = value, fill = stage, color = stage)) +
    geom_density(alpha = 0.3) +
    facet_wrap(~ var, scales = "free", ncol = 4) +
    theme_minimal(base_size = 14) +
    labs(
      title = paste("Before vs After Transformation –", wine_name, "Wine"),
      subtitle = "Yeo–Johnson Transformation Effect on Distributions",
      x = "Value",
      y = "Density"
    ) +
    scale_fill_manual(values = c("Before" = "#E64B3C", "After" = "#009E9E")) +
    scale_color_manual(values = c("Before" = "#E64B3C", "After" = "#009E9E"))
}

plot_density_before_after(
  wine_compare %>% filter(type == "Red"),
  "Red"
)

plot_density_before_after(
  wine_compare %>% filter(type == "White"),
  "White"
)

#===============================================================================
# --- Boxplots: Before vs After Transformation (by Wine Type) ---
#===============================================================================

plot_boxplots_before_after <- function(data, wine_name) {
  
  # Convert data to long format so each variable can be plotted in its own facet
  data %>%
    pivot_longer(
      cols = c(-type, -stage),   # keep only variable columns; exclude type & stage
      names_to = "var",
      values_to = "value"
    ) %>%
    
    # Build boxplot comparing BEFORE vs AFTER transformation
    ggplot(aes(x = stage, y = value, fill = stage)) +
    
    geom_boxplot(
      alpha = 0.7,               # transparent fill for clarity
      outlier.shape = 21,        # styled outliers
      outlier.fill = "black",
      outlier.color = "black",
      outlier.size = 2,
      linewidth = 0.6
    ) +
    
    # Create separate panel for each variable
    facet_wrap(~ var, scales = "free", ncol = 3) +
    
    # Custom colours: red = Before, teal = After
    scale_fill_manual(values = c("Before" = "#E64B3C", "After" = "#009E9E")) +
    
    # Clean minimal theme
    theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(size = 18, face = "bold", hjust = 0.5),
      plot.subtitle = element_text(size = 14, hjust = 0.5),
      legend.position = "none",          # no legend needed (stage is on x-axis)
      strip.text = element_text(size = 11, face = "bold")  # facet labels
    ) +
    
    # Plot labels
    labs(
      title = paste("Before vs After Transformation –", wine_name, "Wine"),
      subtitle = "Effect of Yeo–Johnson Transformation on Physiochemical Variables",
      x = "Stage",
      y = "Value"
    )
}

# Plot results for Red and White wine datasets
plot_boxplots_before_after(
  wine_compare %>% filter(type == "Red"),
  "Red"
)

plot_boxplots_before_after(
  wine_compare %>% filter(type == "White"),
  "White"
)

#===============================================================================
# --- Combined Correlation Heatmaps (Red & White)---
#===============================================================================

#------------------------------------------------------------------------------
# Select only numeric variables from the transformed datasets
#------------------------------------------------------------------------------

red_num   <- wine_red_transformed %>% dplyr::select(where(is.numeric))
white_num <- wine_white_transformed %>% dplyr::select(where(is.numeric))

#------------------------------------------------------------------------------
# Compute Spearman correlation matrices (robust to non-normality)
#------------------------------------------------------------------------------

corr_red   <- cor(red_num,   method = "spearman")
corr_white <- cor(white_num, method = "spearman")

#------------------------------------------------------------------------------
# Create correlation heatmap for Red Wine
#------------------------------------------------------------------------------
p1 <- ggcorrplot(
  corr_red,
  type = "upper",            # show only upper triangle
  lab = TRUE,                # display correlation values
  lab_size = 3,
  ggtheme = ggplot2::theme_minimal(),
  title = "Red Wine – Spearman Correlation"
)

#------------------------------------------------------------------------------
# Create correlation heatmap for White Wine
#------------------------------------------------------------------------------
p2 <- ggcorrplot(
  corr_white,
  type = "upper",
  lab = TRUE,
  lab_size = 3,
  ggtheme = ggplot2::theme_minimal(),
  title = "White Wine – Spearman Correlation"
)

#-------------------------------------------------------------------------------
# Display both correlation plots side by side
#-------------------------------------------------------------------------------

gridExtra::grid.arrange(p1, p2, ncol = 2)

# ==============================================================================
# 3. Statistical Tests for Understanding Variable–Quality Relationships
# ==============================================================================

#===============================================================================
# TEST 1. SPEARMAN RANK CORRELATION 
#===============================================================================

run_spearman_analysis <- function(data, wine_name) {
  
  cat("\n============================================================\n")
  cat(paste(" SPEARMAN CORRELATION –", wine_name, "Wine"))
  cat("\n============================================================\n\n")
  
  # --- 0. Keep only numeric columns ---
  data_num <- data %>% dplyr::select(where(is.numeric))
  
  # --- 1. Compute correlation matrix ---
  corr_matrix <- cor(data_num, method = "spearman")
  # print(round(corr_matrix, 2))
  
  # --- 2. Correlation Plot (Upper Triangle) ---
  corrplot(corr_matrix, 
           method = "number", 
           type = "upper",
           tl.cex = 0.8,
           number.cex = 0.7,
           title = paste("Spearman Correlation –", wine_name, "Wine"),
           mar = c(0,0,2,0))
  
  # --- 3. Extract Correlation vs Quality ---
  cat("\nCorrelation of Variables with Quality:\n")
  cor_quality <- corr_matrix[, "quality"]
  print(round(cor_quality, 4))
  
  return(cor_quality)
}

spearman_red   <- run_spearman_analysis(wine_red_transformed, "Red")

# ============================================================================================================
# Spearman Correlation Interpretation - RED (Feature vs Quality)
# -----------------------------------------------------------------------------
# | Variable               | Corr     | Strength / Direction     | Interpretation                         |
# |------------------------|----------|---------------------------|-----------------------------------------|
# | alcohol                |  0.4879  | Moderate Positive         | Higher alcohol → higher quality         |
# | sulphates              |  0.3806  | Moderate Positive         | More sulphates → better quality         |
# | volatile.acidity       | -0.3874  | Moderate Negative         | Higher acidity (vinegar) → lower quality|
# | citric.acid            |  0.2194  | Weak Positive             | Slight positive impact on quality       |
# | total.sulfur.dioxide   | -0.1966  | Weak Negative             | Too much sulfur → slight quality drop   |
# | chlorides              | -0.2044  | Weak Negative             | Saltiness reduces quality               |
# | density                | -0.1843  | Weak Negative             | Denser wine → lower quality             |
# | fixed.acidity          |  0.1117  | Very Weak Positive        | Minimal effect                          |
# | free.sulfur.dioxide    | -0.0587  | Very Weak Negative        | Minimal effect                          |
# | residual.sugar         |  0.0257  | No Relationship           | Sugar does NOT affect quality           |
# | pH                     | -0.0427  | No Relationship           | No meaningful effect                    |
#
# Key Insight:
# -- Alcohol, Sulphates, and Volatile Acidity are the strongest predictors of Wine Quality. 
# -- Most other variables have weak or negligible correlation.
# ==============================================================================================================

# -- These scatterplots highlight the three strongest predictors of Red wine quality,
# -- with regression lines to visually confirm their relationships.

# -- Alcohol vs Quality --
ggplot(wine_red_transformed, aes(x = alcohol, y = quality)) +
  geom_point(color = "steelblue") +
  geom_smooth(method="lm") +
  theme_minimal() +
  labs(title = "Alcohol vs Quality",
       x = "Alcohol",
       y = "Quality")

# -- Sulphates vs Quality
ggplot(wine_red_transformed, aes(x = sulphates, y = quality)) +
  geom_point(color = "#B22222", alpha = 0.7) +        # Dark red points
  geom_smooth(method = "lm", color = "black") +       # Black regression line
  theme_minimal() +
  labs(
    title = "Sulphates vs Quality",
    x = "Sulphates",
    y = "Quality"
  )

# -- Volatile.acidity vs Quality
ggplot(wine_red_transformed, aes(x = volatile.acidity, y = quality)) +
  geom_point(color = "#1f77b4", alpha = 0.7) +     # Blue points
  geom_smooth(method = "lm", color = "#0b3c5d") +  # Dark blue line
  theme_minimal() +
  labs(
    title = "Volatile.acidity  vs Quality",
    x = "Volatile.acidity ",
    y = "Quality"
  )


spearman_white <- run_spearman_analysis(wine_white_transformed, "White")

# ============================================================================================================
# Spearman Correlation Interpretation – WHITE (Feature vs Quality)
# ------------------------------------------------------------------------------------------------------------
# | Variable               | Corr     | Strength / Direction      | Interpretation                          |
# |------------------------|----------|----------------------------|------------------------------------------|
# | alcohol                |  0.4757  | Moderate Positive          | Higher alcohol → higher quality          |
# | density                | -0.3829  | Moderate Negative          | Denser wine → lower quality              |
# | chlorides              | -0.3331  | Moderate Negative          | Higher chlorides (saltiness) → lower quality |
# | total.sulfur.dioxide   | -0.2026  | Weak Negative              | Too much sulfur → slight quality drop    |
# | volatile.acidity       | -0.1854  | Weak Negative              | High acidity reduces quality             |
# | residual.sugar         | -0.0925  | Very Weak Negative         | Minimal impact                           |
# | fixed.acidity          | -0.0942  | Very Weak Negative         | Minimal impact                           |
# | free.sulfur.dioxide    |  0.0326  | No Relationship            | Not meaningfully related                 |
# | citric.acid            |  0.0303  | No Relationship            | No meaningful effect                     |
# | pH                     |  0.1362  | Very Weak Positive         | Slight positive impact                   |
# | sulphates              |  0.0356  | No Relationship            | No meaningful effect                     |
#
# Key Insight:
# Alcohol is again the strongest positive predictor. Density & chlorides strongly reduce quality.
# Overall, white wine behaves similarly to red, but with slightly weaker correlations.
# ============================================================================================================

# -- These scatterplots highlight the three strongest predictors of White wine quality,
# -- with regression lines to visually confirm their relationships.

# -- Alcohol vs Quality --
ggplot(wine_white_transformed, aes(x = alcohol, y = quality)) +
  geom_point(color = "steelblue") +
  geom_smooth(method="lm") +
  theme_minimal() +
  labs(title = "Alcohol vs Quality",
       x = "Alcohol",
       y = "Quality")

# -- Sulphates vs Quality
ggplot(wine_white_transformed, aes(x = sulphates, y = quality)) +
  geom_point(color = "#B22222", alpha = 0.7) +        # Dark red points
  geom_smooth(method = "lm", color = "black") +       # Black regression line
  theme_minimal() +
  labs(
    title = "Density vs Quality",
    x = "Density",
    y = "Quality"
  )

# -- Chlorides vs Quality
ggplot(wine_white_transformed, aes(x = volatile.acidity, y = quality)) +
  geom_point(color = "#1f77b4", alpha = 0.7) +     # Blue points
  geom_smooth(method = "lm", color = "#0b3c5d") +  # Dark blue line
  theme_minimal() +
  labs(
    title = "Chlorides vs Quality",
    x = "Chlorides",
    y = "Quality"
  )

#===============================================================================
# TEST 2. CORRELATION SIGNFICANCE (corr.test)
#===============================================================================

# Function: Spearman Correlation Significance Test + Heatmap
# -- Check if correlation is statistically significant (p-value) -- 
run_corr_significance <- function(data, wine_name) {
  
  cat("\n============================================================\n")
  cat(paste("CORRELATION SIGNIFICANCE TEST –", wine_name, "Wine"))
  cat("\n============================================================\n")
  
  # 0. Filter only numeric columns (fixes your error)
  data_num <- data %>% dplyr::select(where(is.numeric))
  
  # 1. Run Spearman significance tests for all variables except quality
  results <- sapply(names(data_num)[names(data_num) != "quality"], function(v) {
    test <- cor.test(data_num[[v]], data_num$quality, method = "spearman")
    c(correlation = test$estimate, p_value = test$p.value)
  })
  
  # 2. Transpose results
  res <- t(results)
  
  # 3. Build clean dataframe
  df_heat <- data.frame(
    Variable    = rownames(res),
    Correlation = as.numeric(res[, 1]),
    p_value     = as.numeric(res[, 2])
  )
  
  # 4. Flag significant variables (p < 0.05)
  df_heat$Significant <- df_heat$p_value < 0.05
  
  print(df_heat)
  
  # 5. Plot significance heatmap
  print(
    ggplot(df_heat, aes(x = "Quality", y = Variable, fill = Correlation)) +
      geom_tile(color = "white") +
      geom_text(aes(label = ifelse(Significant, round(Correlation, 2), "")),
                color = "black", size = 3.5) +
      scale_fill_gradient2(
        low = "darkred",
        mid = "white",
        high = "darkblue",
        midpoint = 0,
        name = "Spearman\nrho"
      ) +
      theme_minimal() +
      labs(
        title = paste("Spearman Correlation Significance –", wine_name, "Wine"),
        x = "",
        y = "Variables"
      ) +
      theme(
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        plot.title = element_text(size = 14, face = "bold")
      )
  )
  
  return(df_heat)
}

# Corr results for Red and White wine datasets
corr_sig_red   <- run_corr_significance(wine_red_transformed, "Red")
corr_sig_white <- run_corr_significance(wine_white_transformed, "White")

#===============================================================================
# TEST 3 — Kruskal–Wallis
#===============================================================================

run_kw_test <- function(data, wine_name) {
  
  # Header for console output
  cat("\n============================================================\n")
  cat(paste(" KRUSKAL–WALLIS TEST –", wine_name, "Wine"))
  cat("\n============================================================\n\n")
  
  # --- 1. Identify all numeric attributes except 'quality' ---
  attributes <- names(data)[names(data) != "quality"]
  
  # --- 2. Run Kruskal–Wallis test for each variable vs quality ---
  kw_results <- lapply(attributes, function(v) {
    test <- kruskal.test(data[[v]] ~ as.factor(data$quality))
    data.frame(
      variable  = v,                          # variable name
      statistic = round(test$statistic, 3),   # KW chi-square statistic
      p_value   = round(test$p.value, 6)      # significance level
    )
  })
  
  # Combine all results into a single dataframe
  kw_results <- do.call(rbind, kw_results)
  
  # Print results sorted by strongest relationship
  print(kw_results %>% arrange(desc(statistic)))
  
  # --- 3. Visualise KW statistics as a bar chart ---
  kw_plot <- ggplot(kw_results %>% arrange(desc(statistic)),
                    aes(x = reorder(variable, statistic), y = statistic)) +
    geom_col(fill = "#8B0000", alpha = 0.8) +
    coord_flip() +
    theme_minimal() +
    labs(
      title = paste("Kruskal–Wallis Chi-Square Statistics –", wine_name, "Wine"),
      x = "Variable",
      y = "Chi-Square Statistic"
    ) +
    theme(
      plot.title = element_text(size = 14, face = "bold"),
      axis.text  = element_text(size = 11)
    )
  
  print(kw_plot)
  
  # --- 4. Return results for summarising in tables ---
  return(kw_results)
}

# Run Kruskal–Wallis tests for red and white wine datasets
kw_red   <- run_kw_test(wine_red_transformed, "Red")
kw_white <- run_kw_test(wine_white_transformed, "White")

# Display results in table format
kable(kw_red %>% arrange(desc(statistic)),   caption = "Kruskal-Wallis Results – Red Wine")
kable(kw_white %>% arrange(desc(statistic)), caption = "Kruskal-Wallis Results – White Wine")

# =============================================================================
# TEST 4 — ONE-WAY ANOVA
# =============================================================================
# Objective:
#   To investigate whether mean Alcohol (%) differs across Wine Quality 
#   categories. This helps us answer:
#       ➡ "Do wines with higher quality ratings contain different levels 
#          of alcohol compared to lower-quality wines?"
#
# Hypotheses:
#   H0 (Null Hypothesis):
#       • There is NO difference in mean Alcohol (%) across the 
#         different wine quality scores.
#       • μ_Q3 = μ_Q4 = μ_Q5 = μ_Q6 = μ_Q7 = μ_Q8
#
#   H1 (Alternative Hypothesis):
#       • At least ONE wine quality group has a significantly different
#         mean Alcohol (%) compared to others.
#       • ∃ (i, j): μ_Qi ≠ μ_Qj
#
# Interpretation Goal:
#   Determine whether alcohol concentration varies meaningfully across 
#   quality levels — an important factor in understanding how chemical 
#   properties influence wine quality perception.
# ======================================================================

# FUNCTION — One-Way ANOVA (Welch) With Full Assumption Checks
run_anova_tests <- function(data, wine_name) {
  
  cat("\n============================================================\n")
  cat(paste(" ONE-WAY ANOVA TEST –", wine_name, "Wine"))
  cat("\n============================================================\n\n")
  
  #---------------------------------------------------------------------------
  # A1: DV must be continuous
  #---------------------------------------------------------------------------
  cat("A1. Checking DV is continuous...\n")
  print(str(data$alcohol))
  
  #---------------------------------------------------------------------------
  # A2: IV must be categorical with ≥ 2 groups
  #---------------------------------------------------------------------------
  cat("\nA2. Quality categories:\n")
  print(table(data$quality))
  
  #---------------------------------------------------------------------------
  # A3: Independence
  #---------------------------------------------------------------------------
  cat("\nA3. Independence:\n")
  cat("Rows are independent because each wine sample is a separate observation.\n")
  
  #---------------------------------------------------------------------------
  # A4: Outlier Check (Boxplot)
  #---------------------------------------------------------------------------
  cat("\n A4. Outlier Check (Boxplot displayed)...\n")
  boxplot(
    alcohol ~ quality,
    data = data,
    names = sort(unique(data$quality)),
    xlab = "Wine Quality Score",
    ylab = "Alcohol (%)",
    col = "#B2182B",
    main = paste("Alcohol Levels Across Quality Categories –", wine_name)
  )
  cat(" Visual outliers detected (normal for wine data). Proceeding with Welch ANOVA.\n")
  
  #---------------------------------------------------------------------------
  # A5: Normality of residuals (Shapiro-Wilk)
  #---------------------------------------------------------------------------
  cat("\nA5. Normality Test (Shapiro-Wilk on residuals):\n")
  
  anova_model <- aov(alcohol ~ as.factor(quality), data = data)
  shapiro_res <- shapiro.test(residuals(anova_model))
  print(shapiro_res)
  
  if (shapiro_res$p.value < 0.05) {
    cat("Residuals NOT normal → Standard ANOVA assumption violated.\n")
  } else {
    cat("Residuals approx. normal → ANOVA assumption met.\n")
  }
  
  #---------------------------------------------------------------------------
  # A6: Homogeneity of variance (Levene’s Test)
  #---------------------------------------------------------------------------
  cat("\nA6. Levene’s Test for Homogeneity of Variance:\n")
  lev <- car::leveneTest(alcohol ~ as.factor(quality), data = data)
  print(lev)
  
  if (lev$`Pr(>F)`[1] < 0.05) {
    cat(" Variances are NOT equal → Using Welch ANOVA.\n")
  } else {
    cat(" Variances are equal → Standard ANOVA OK.\n")
  }
  
  #---------------------------------------------------------------------------
  # WELCH ANOVA (variance not equal)
  #---------------------------------------------------------------------------
  cat("\n Running Welch ANOVA...\n")
  welch_result <- oneway.test(
    alcohol ~ as.factor(quality),
    data = data,
    var.equal = FALSE
  )
  
  print(welch_result)
  
  cat("\nInterpretation:\n")
  cat(
    "Welch ANOVA tests whether mean Alcohol % differs across wine quality groups.\n",
    "A significant p-value (< 0.05) indicates at least one quality level has a different mean alcohol %.\n"
  )
  
  if (welch_result$p.value < 0.05) {
    cat("✔ Result: Significant differences detected across quality levels.\n")
  } else {
    cat("✘ Result: No significant differences in alcohol across quality groups.\n")
  }
  
  #---------------------------------------------------------------------------
  # Return output
  #---------------------------------------------------------------------------
  return(list(
    shapiro = shapiro_res,
    levene  = lev,
    welch   = welch_result
  ))
}

# RUN FOR RED & WHITE WINES
anova_red   <- run_anova_tests(wine_red_transformed,   "Red")
anova_white <- run_anova_tests(wine_white_transformed, "White")

# ==============================================================================
# 4. REGRESSION PROBLEM 
# MODEL 1 — Simple Linear Regression (SLR)
# Predicting Wine Quality from Alcohol Content
# ------------------------------------------------------------------------------
# Objective:
# Understand the linear relationship between alcohol percentage and wine quality.
# ==============================================================================

run_slr <- function(data, wine_name) {
  
  cat("\n============================================================\n")
  cat(paste("SIMPLE LINEAR REGRESSION –", wine_name, "Wine"))
  cat("\n============================================================\n\n")
  
  
  # --- 1. Fit Simple Linear Regression Model ---
  model <- lm(quality ~ alcohol, data = data)
  summary_model <- summary(model)
  
  cat("Model Summary:\n")
  print(summary_model)
  
  # Extract coefficients
  intercept <- coef(model)[1]
  slope     <- coef(model)[2]
  
  # Extract p-value for slope
  slope_p <- summary_model$coefficients["alcohol", "Pr(>|t|)"]
  
  
  # --- 2. Interpretation Block (only if slope is significant) ---
  if (slope_p < 0.05) {
    
    # --- 2A. Regression Equation + Interpretation ---
    cat(
      "✔ Alcohol is a statistically significant predictor (p-value < 0.05), ",
      "indicating a reliable and meaningful impact on wine quality.\n",
      sep = ""
    )
    
    cat(
      paste0(
        "Quality = ", round(intercept, 4),
        " + ", round(slope, 4), " × Alcohol\n"
      )
    )
    
    cat(
      paste0(
        "✔ For every 1% increase in alcohol, wine quality increases by ",
        round(slope, 3), " points.\n"
      )
    )
    
    # Note: Intercept is kept for model validity but not interpreted
    cat("ℹ Intercept retained for model correctness (not interpreted).\n")
    
    # --- 2B. Model Fit (R² + Adj R²) ---
    r2     <- summary_model$r.squared
    adj_r2 <- summary_model$adj.r.squared
    
    cat("\nModel Fit:\n")
    cat(paste0("==> R² = ", round(r2, 4), "\n"))
    
    cat(paste0("   ==> Adjusted R² = ", round(adj_r2, 4), "\n"))
    # --- 2C. Error Metrics (RMSE + MAE) ---
    pred <- predict(model, data)
    rmse <- sqrt(mean((pred - data$quality)^2))
    mae  <- mean(abs(pred - data$quality))
    
    cat("\nPrediction Error Metrics:\n")
    cat(paste0("==> RMSE = ", round(rmse, 4), "\n"))
    cat(paste0("==> MAE  = ", round(mae, 4), "\n"))
    
    
    cat("\nInterpretation of R²:\n")
    cat(
      paste0(
        "   Alcohol explains approximately ",
        round(r2 * 100, 1),
        "% of the variance in wine quality.\n"
      )
    )
    
    
    # --- 2C. Regression Line Plot ---
    print(
      ggplot(data, aes(alcohol, quality)) +
        geom_point(alpha = 0.4, color = "darkred") +
        geom_smooth(method = "lm", se = TRUE, color = "black") +
        theme_minimal(base_size = 14) +
        labs(
          title = paste("SLR – Alcohol → Quality (", wine_name, " Wine)", sep = ""),
          x = "Alcohol (%)",
          y = "Quality"
        )
    )
    
    
    # --- 2D. Model Diagnostics ---
    cat("\n Running Diagnostics (3-in-1 plot)...\n")
    
    par(mfrow = c(1, 3))
    plot(model, which = 1:3)
    par(mfrow = c(1, 1))
    
    cat("\nDiagnostics Notes:\n")
    cat("==> Residuals vs Fitted → Check constant variance & linearity.\n")
    cat("==> Q-Q Plot → Check normality of residuals.\n")
    cat("==> Scale-Location → Check homoscedasticity.\n")
    
    cat("\n✔ Model diagnostics successfully completed.\n\n")
    
    
    # --- 2E. Business Insight ---
    cat("\nBusiness Insight:\n")
    cat(
      "==> Higher alcohol wines tend to achieve higher quality ratings.\n",
      "==> Alcohol enhances body, aroma intensity, and overall sensory appeal.\n",
      sep = ""
    )
    
    
    # --- 2F. Example Prediction (Business Use-Case) ---
    example_alcohol <- 12
    predicted_quality <- intercept + slope * example_alcohol
    
    cat("\n Example Prediction for Business:\n")
    cat(
      paste0(
        "   If a wine has ", example_alcohol, "% alcohol, the predicted quality is ≈ ",
        round(predicted_quality, 2), ".\n"
      )
    )
    
    
    # --- 2G. Provide Formula To Business ---
    cat("\n How Business Can Use This Model:\n")
    cat("   Quality = Intercept + (Slope × Alcohol)\n")
    cat(
      paste0(
        "   = ", round(intercept, 4),
        " + ", round(slope, 4), " × Alcohol\n"
      )
    )
    cat("   Replace 'Alcohol' with the wine’s alcohol % to estimate quality.\n")
    
    
  } else {
    
    # --- Slope Not Significant → No Interpretation ---
    cat("Alcohol is NOT a statistically significant predictor.\n")
    cat("Slope should NOT be interpreted.\n")
    cat("The regression equation is not meaningful.\n")
    
    return(NULL)
  }
  
  cat("\n SLR Completed Successfully.\n")
  
  # --- Return Model ---
  return(list(model = model, rmse = rmse, mae = mae, r2 = r2))
  
}


# Run for both wines
slr_red   <- run_slr(wine_red_transformed, "Red")
slr_white <- run_slr(wine_white_transformed, "White")

# ==============================================================================
# REGRESSION PROBLEM 
# MODEL 2 — Multiple Linear Regression (MLR)
# Predicting Wine Quality Using Key Physiochemical Attributes
# ------------------------------------------------------------------------------
# Objective:
# Build and compare multiple regression models using the strongest predictors
# identified earlier (Spearman + Kruskal–Wallis): alcohol, sulphates, citric acid,
# volatile acidity, and density.
#
# Notes:
# • DV (quality) is numeric → suitable for linear regression.
# • All selected IVs are numeric → valid for MLR.
# ==============================================================================

run_mlr <- function(data, wine_name, f1, f2, f3) {
  
  cat("\n============================================================\n")
  cat(paste(" MULTIPLE LINEAR REGRESSION –", wine_name, "Wine"))
  cat("\n============================================================\n\n")
  
  # Ensure quality is numeric and NOT transformed
  data$quality <- as.numeric(data$quality)
  
  # ---------------------------
  # MODEL 1
  # ---------------------------
  cat("\n--- MODEL 1 ---\n")
  model_1 <- lm(f1, data = data)
  print(summary(model_1))
  
  # ---------------------------
  # MODEL 2
  # ---------------------------
  cat("\n--- MODEL 2 ---\n")
  model_2 <- lm(f2, data = data)
  print(summary(model_2))
  
  # ---------------------------
  # MODEL 3 (Final Model)
  # ---------------------------
  cat("\n--- MODEL 3 (Full Predictors) ---\n")
  model_3 <- lm(f3, data = data)
  summary_3 <- summary(model_3)
  print(summary_3)
  
  # ---------------------------
  # ERROR METRICS
  # ---------------------------
  pred <- predict(model_3, data)
  rmse <- sqrt(mean((pred - data$quality)^2))
  mae  <- mean(abs(pred - data$quality))
  
  cat("\nPrediction Error Metrics:\n")
  cat(paste0("   • RMSE = ", round(rmse, 4), "\n"))
  cat(paste0("   • MAE  = ", round(mae, 4), "\n"))
  
  # ---------------------------
  # SIGNIFICANT PREDICTORS
  # ---------------------------
  coef_table <- summary_3$coefficients
  sig_predictors <- coef_table[
    rownames(coef_table) != "(Intercept)" &
      coef_table[, "Pr(>|t|)"] < 0.05,
  ]
  
  if (nrow(sig_predictors) == 0) {
    cat("\n⚠ None of the predictors are statistically significant.\n")
    return(model_3)
  }
  
  cat("\n✔ Significant Predictors:\n")
  print(rownames(sig_predictors))
  
  # ---------------------------
  # DYNAMIC EQUATION
  # ---------------------------
  coefs <- coef(model_3)
  equation <- paste0("Quality = ", round(coefs["(Intercept)"], 4))
  
  for (term in rownames(sig_predictors)) {
    coef_val <- coefs[term]
    equation <- paste0(
      equation,
      ifelse(coef_val >= 0, " + ", " - "),
      abs(round(coef_val, 4)),
      " × ", term
    )
  }
  
  cat("\nFinal Model Equation (Significant Predictors Only):\n")
  cat(equation, "\n")
  
  # ---------------------------
  # DIAGNOSTICS
  # ---------------------------
  cat("\n✔ Running Diagnostics (4-in-1 plots)...\n")
  par(mfrow = c(2, 2))
  plot(model_3)
  par(mfrow = c(1, 1))
  
  cat("\nDiagnostics Notes:\n")
  cat(" Residuals vs Fitted → Linear relationship.\n")
  cat(" Normal Q-Q → Normality of residuals.\n")
  cat(" Scale-Location → Homoscedasticity.\n")
  cat(" Residuals vs Leverage → Outlier influence.\n")
  
  # ---------------------------
  # VIF
  # ---------------------------
  library(car)
  cat("\nVariance Inflation Factor (VIF):\n")
  print(vif(model_3))
  
  return(list(model = model_3, rmse = rmse, mae = mae, r2 = summary_3$r.squared))
}

mlr_red <- run_mlr(
  wine_red_transformed, "Red",
  f1 = quality ~ alcohol + sulphates,
  f2 = quality ~ alcohol + sulphates + chlorides,
  f3 = quality ~ alcohol + sulphates + chlorides +
    volatile.acidity
)

mlr_white <- run_mlr(
  wine_white_transformed, "White",
  f1 = quality ~ alcohol + density,
  f2 = quality ~ alcohol + density + chlorides,
  f3 = quality ~ alcohol + density + chlorides +
    volatile.acidity
)

#===============================================================================
# Regression Problems
# MODEL 3. ORDINAL LOGISTIC REGRESSION
#===============================================================================

#------------------------------------------------------------------------------
# Convert quality into an ordered factor for OLR
#------------------------------------------------------------------------------
wine_red_transformed$quality_ord   <- ordered(wine_red_transformed$quality)
wine_white_transformed$quality_ord <- ordered(wine_white_transformed$quality)

#------------------------------------------------------------------------------
# Function to run Ordinal Logistic Regression (OLR)
#------------------------------------------------------------------------------
run_olr <- function(data, wine_name, formula) {
  
  # Header for readability
  cat("\n============================================================\n")
  cat(paste(" ORDINAL LOGISTIC REGRESSION –", wine_name, "Wine"))
  cat("\n============================================================\n\n")
  
  # Fit OLR model (polr does not provide p-values by default)
  model <- polr(formula, data = data, Hess = TRUE)
  summary_model <- summary(model)
  print(summary_model)
  
  # Compute p-values manually using t-values
  ctable   <- coef(summary_model)
  p_values <- pnorm(abs(ctable[, "t value"]), lower.tail = FALSE) * 2
  
  # Combine coefficients and p-values
  results <- cbind(ctable, "p value" = round(p_values, 6))
  cat("\nCoefficient Significance:\n")
  print(results)
  
  # Identify statistically significant predictors
  sig <- rownames(results)[results[, "p value"] < 0.05]
  
  if (length(sig) == 0) {
    cat("\n⚠ No statistically significant predictors found.\n")
  } else {
    cat("\n✔ Significant Predictors:\n")
    print(sig)
  }
  
  # High-level interpretation for business context
  cat("\nBusiness Interpretation:\n")
  cat(
    "Positive coefficients → increase the odds of higher wine quality.\n",
    "Negative coefficients → increase the odds of lower wine quality.\n",
    "Model helps identify chemical attributes that influence quality ratings.\n"
  )
  
  return(model)
}

#------------------------------------------------------------------------------
# Run OLR models for Red and White wine datasets
#------------------------------------------------------------------------------
olr_red <- run_olr(
  wine_red_transformed, 
  "Red",
  quality_ord ~ alcohol + sulphates + volatile.acidity
)

olr_white <- run_olr(
  wine_white_transformed, 
  "White",
  quality_ord ~ alcohol + density + chlorides
)


#===============================================================================
# Regression Problems
# MODEL 4. RANDOM FOREST REGRESSION
#===============================================================================

# FUNCTION: Train & Evaluate Random Forest Regression Model
run_rf_model <- function(data, wine_name) {
  
  # Header for neat console output
  cat("\n============================================================\n")
  cat(paste(" RANDOM FOREST REGRESSION –", wine_name, "Wine"))
  cat("\n============================================================\n\n")
  
  # 1. Select only numeric columns (RF cannot use factors directly)
  df <- data %>% dplyr::select(where(is.numeric))
  
  # 2. Train–test split (80% training / 20% testing)
  set.seed(123)    # Ensure reproducibility
  train_index <- caret::createDataPartition(df$quality, p = 0.8, list = FALSE)
  
  train <- df[train_index, ]
  test  <- df[-train_index, ]
  
  # 3. Build Random Forest model
  rf_model <- randomForest(
    quality ~ .,            # Predict wine quality using all numeric predictors
    data = train,
    ntree = 500,            # Number of trees in the forest
    mtry = floor(sqrt(ncol(train) - 1)),   # Auto mtry selection (√p rule)
    importance = TRUE       # Enables variable importance extraction
  )
  
  # 4. Generate predictions on the test set
  pred <- predict(rf_model, newdata = test)
  
  # 5. Model evaluation metrics
  rmse <- sqrt(mean((pred - test$quality)^2))    # Root Mean Squared Error
  mae  <- mean(abs(pred - test$quality))         # Mean Absolute Error
  r2   <- cor(pred, test$quality)^2              # R-squared
  
  # Print evaluation summary
  cat("RMSE:", rmse, "\n")
  cat("MAE :", mae, "\n")
  cat("R²  :", r2,  "\n\n")
  
  # 6. Variable importance plot
  varImpPlot(
    rf_model,
    main = paste("Random Forest Variable Importance –", wine_name, "Wine"),
    col = "darkred"
  )
  
  # Return model + metrics for later use
  return(list(
    model = rf_model,
    rmse = rmse,
    mae  = mae,
    r2   = r2
  ))
}

# RUN RF MODELS FOR BOTH RED & WHITE WINE DATASETS
rf_red_results   <- run_rf_model(wine_red_transformed, "Red")
rf_white_results <- run_rf_model(wine_white_transformed, "White")

#===============================================================================
# Regression Problems
# MODEL 5. XGBOOST REGRESSION
#===============================================================================

# FUNCTION: Train & Evaluate XGBoost Regression Model
run_xgb_model <- function(data, wine_name) {
  
  # Console header for neat separation of outputs
  cat("\n============================================================\n")
  cat(paste(" XGBOOST REGRESSION –", wine_name, "Wine"))
  cat("\n============================================================\n\n")
  
  # 1. Select only numeric variables (XGBoost requires numeric matrix input)
  df <- data[, sapply(data, is.numeric)]
  # Alternative tidyverse approach:
  # df <- data %>% select(where(is.numeric))
  
  # 2. Create an 80/20 train–test split using stratified sampling on quality
  set.seed(123)
  train_index <- caret::createDataPartition(df$quality, p = 0.8, list = FALSE)
  train <- df[train_index, ]
  test  <- df[-train_index, ]
  
  # 3. Define hyperparameter grid for exhaustive tuning
  tune_grid <- expand.grid(
    nrounds = c(300, 500),          # Number of boosting iterations
    max_depth = c(4, 6),            # Maximum tree depth
    eta = c(0.05, 0.1),             # Learning rate (controls step size)
    gamma = c(0, 1),                # Minimum loss reduction for further splitting
    colsample_bytree = c(0.7, 1.0), # Column sampling proportion
    min_child_weight = c(1, 3),     # Minimum sum of instance weights in a leaf
    subsample = c(0.7, 0.9)         # Row sampling proportion
  )
  
  # 4. Set cross-validation strategy (5-fold CV)
  control <- trainControl(
    method = "cv",        # k-fold cross-validation
    number = 5,
    verboseIter = FALSE   # Suppress printing during training
  )
  
  # 5. Train XGBoost model using caret’s unified framework
  set.seed(123)
  xgb_tuned <- caret::train(
    quality ~ .,          # Predict quality using all numeric predictors
    data = train,
    method = "xgbTree",   # XGBoost tree-based regression
    trControl = control,  # CV settings
    tuneGrid = tune_grid, # Full hyperparameter grid
    metric = "RMSE"       # Optimise based on lowest RMSE
  )
  
  # 6. Extract the best-performing model from the tuning results
  best_model <- xgb_tuned$finalModel
  
  # 7. Generate predictions on unseen test data
  pred <- predict(xgb_tuned, test)
  
  # 8. Calculate evaluation metrics
  rmse <- sqrt(mean((pred - test$quality)^2))   # Root Mean Squared Error
  mae  <- mean(abs(pred - test$quality))        # Mean Absolute Error
  r2   <- cor(pred, test$quality)^2             # Coefficient of determination
  
  # Print results for the report
  cat("RMSE :", rmse, "\n")
  cat("MAE  :", mae,  "\n")
  cat("R²   :", r2,   "\n\n")
  
  # 9. Extract and plot feature importance (based on Gain)
  importance <- xgboost::xgb.importance(
    feature_names = colnames(train[, -which(names(train) == "quality")]),
    model = best_model
  )
  
  xgboost::xgb.plot.importance(importance, top_n = 10, measure = "Gain")
  
  # Return model and metrics for later comparison or reporting
  return(list(
    model = xgb_tuned,
    rmse = rmse,
    mae  = mae,
    r2 = r2,
    importance = importance
  ))
}


# RUN XGBOOST MODELS FOR BOTH WINE DATASETS
xgb_red_results   <- run_xgb_model(wine_red_transformed, "Red")
xgb_white_results <- run_xgb_model(wine_white_transformed, "White")

#==============================================================================
# 5. MODEL PERFORMANCE COMPARISON TABLE
# ------------------------------------------------------------------------------
# This section consolidates performance metrics for all predictive models
# developed in the analysis (SLR, MLR, Random Forest, and XGBoost) for both
# Red and White wines.
#
# The table includes:
#   - RMSE: Root Mean Squared Error (lower = better)
#   - MAE : Mean Absolute Error      (lower = better)
#   - R²  : Coefficient of Determination (higher = better)
#
# Purpose:
#   • Provides a unified, side-by-side comparison of all models.
#   • Helps identify which model offers the best predictive accuracy.
#   • Supports final model selection for business recommendations.
# ------------------------------------------------------------------------------

model_comparison <- data.frame(
  Model = c("SLR - Red", "SLR - White",
            "MLR - Red", "MLR - White",
            "Random Forest - Red", "Random Forest - White",
            "XGBoost - Red", "XGBoost - White"),
  
  # RMSE values extracted from each model's output
  RMSE = c(
    slr_red$rmse, slr_white$rmse,
    mlr_red$rmse, mlr_white$rmse,
    rf_red_results$rmse, rf_white_results$rmse,
    xgb_red_results$rmse, xgb_white_results$rmse
  ),
  
  # MAE values extracted from each model's output
  MAE = c(
    slr_red$mae, slr_white$mae,
    mlr_red$mae, mlr_white$mae,
    rf_red_results$mae, rf_white_results$mae,
    xgb_red_results$mae, xgb_white_results$mae
  ),
  
  # R² values extracted from each model's output
  R2 = c(
    slr_red$r2, slr_white$r2,
    mlr_red$r2, mlr_white$r2,
    rf_red_results$r2, rf_white_results$r2,
    xgb_red_results$r2, xgb_white_results$r2
  )
)

# Print the comparison table
print(model_comparison)

# ==============================================================================
#                     MODEL PERFORMANCE COMPARISON – SUMMARY REPORT
# ==============================================================================
# Based on RMSE, MAE, and R², the advanced machine learning models 
# (Random Forest and XGBoost) outperform the statistical regression 
# models (SLR and MLR) for both Red and White wines.
#
# KEY INSIGHTS:
# • Simple Linear Regression (SLR) performs the weakest, with the highest 
#   RMSE and lowest R², confirming that wine quality cannot be predicted 
#   reliably using Alcohol alone.
#
# • Multiple Linear Regression (MLR) improves accuracy by including more 
#   predictors, raising R² into the 0.24–0.35 range, but still provides only 
#   moderate explanatory power.
#
# • Random Forest shows the strongest overall performance:
#     – Lowest MAE for both Red and White wines
#     – Highest R² (≈ 0.40–0.42)
#     – Effectively captures non-linear relationships and interactions
#
# • XGBoost performs competitively and consistently:
#     – RMSE and MAE values close to Random Forest
#     – Slightly lower R² for Red wine but nearly identical performance for White
#     – Provides stable predictions across both datasets
#
# OVERALL BEST MODELS:
# • Red Wine  : Random Forest (best R² and lowest MAE)
# • White Wine: Random Forest or XGBoost (very similar performance)
#
# FINAL CONCLUSION:
# Machine learning models (Random Forest and XGBoost) deliver the highest 
# predictive accuracy for wine quality. Linear models (SLR/MLR) remain useful 
# for interpretation, but ML models are clearly superior for capturing the 
# complex, non-linear relationships present in physiochemical wine data.
# ==============================================================================





















