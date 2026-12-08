# we will now fit a lasso model 
library(glmnet)
library(flextable)

selected_vars_list <- list()

# now let's build the loop
for(i in 1:100){
  # selecting the imputed data set
  df_complete <- complete(imputed_Dummified_df, action = i)
  x <- model.matrix(Estimation_status ~ . -1, data = df_complete)
  y <- df_complete$Estimation_status

  #run cross-validated lasso
  cv_fit <-cv.glmnet(x, y, family = "multinomial", alpha = 1)
 # 4. Extract coefficients safely (handles matrix or list formats)
  coefs <- coef(cv_fit, s = "lambda.min")
  coef_mat <-do.call(cbind, lapply(coefs, as.matrix))
  # 5. Save surviving variables with non-zero coefficients (excluding intercept)
  surviving <- rownames(coef_mat)[rowSums(coef_mat != 0 )> 0]
  selected_vars_list[[i]] <- setdiff(surviving, "(Intercept)")}

# Check selection frequency across all 100 datasets
table(unlist(selected_vars_list)) / 100

#now I'll build a model with those with coeffecients here
# ==============================================================================
# Stability Selection Inclusion Frequencies (All Multinomial Classes, m = 100)
# Threshold: >= 0.75 (75% inclusion across imputed datasets)
# ==============================================================================
# Variable / Contrast                        | Freq | Decision | Note
# ------------------------------------------------------------------------------
# analgesic_use                              | 0.83 | INCLUDE  | Selected (>= 0.75)
# anxiety.L                                  | 0.83 | INCLUDE  | Selected (>= 0.75)
# patients_mood.C                            | 0.83 | INCLUDE  | Selected (>= 0.75)
# patients_sleep_quality.L                   | 0.82 | INCLUDE  | Selected (>= 0.75)
# education_level.L                          | 0.80 | INCLUDE  | Selected (>= 0.75)
# Surgery_cat.L                              | 0.78 | INCLUDE  | Selected (>= 0.75)
# education_level.C                          | 0.75 | INCLUDE  | Selected (same factor as .L)
# ------------------------------------------------------------------------------
# anxiety.Q                                  | 0.30 | Drop     | Below 0.75 threshold
# analgesics_planTypical+ tramadol           | 0.24 | Drop     | Below 0.75 threshold
# smoking_cat.L                              | 0.19 | Drop     | Below 0.75 threshold
# Surgery_cat.Q                              | 0.16 | Drop     | Below 0.75 threshold
# bmi_kg_m_2                                 | 0.11 | Drop     | Below 0.75 threshold
# education_level.Q                          | 0.10 | Drop     | Below 0.75 threshold
# surgical_procedure_duration                | 0.10 | Drop     | Below 0.75 threshold
# anaesthesiaLumbar anaesthesia              | 0.03 | Drop     | Below 0.75 threshold
# patients_sleep_quality.C                   | 0.01 | Drop     | Below 0.75 threshold
# smoking_cat.Q                              | 0.01 | Drop     | Below 0.75 threshold
# ==============================================================================
# Final Selected Predictors (6 variables):
# analgesic_use, anxiety, education_level, patients_mood,
# patients_sleep_quality, Surgery_cat
# ==============================================================================

library(nnet)


Multinom_post_lasso <- with(imputed_Dummified_df, multinom(Estimation_status ~   analgesic_use  + 
  anxiety + education_level  +patients_sleep_quality + Surgery_cat + patients_mood, maxit = 500))

# Let's pool it now
# Let's pool it now
pooled_Multinom <- pool(Multinom_post_lasso)
publication_df_of_model <- as.data.frame(summary(pooled_Multinom, exponentiate = TRUE, conf.int = TRUE))

table_of_model <- publication_df_of_model |>
  mutate(
    # Combine estimate and 95% CI using sprintf
    aor_ci = sprintf("%.2f (%.2f – %.2f)", estimate, conf.low, conf.high),
    
    # Clean up p-values (e.g., < 0.001 formatting)
    p_formatted = case_when(
      p.value < 0.001 ~ "< 0.001",
      TRUE ~ sprintf("%.3f", p.value)
    ),
    
    # Clean up term names AND explicitly append the multinomial contrast using y.level
    term_clean = paste0(
      case_when(
        term == "analgesic_use" ~ "Analgesic Use (Yes vs. No)",
        term == "analgesics_planTypical+ tramadol" ~ "Analgesics Plan (Typical + Tramadol)",
        grepl("anxiety", term) ~ paste0("Anxiety (", sub(".*\\.", "", term), ")"),
        grepl("education_level", term) ~ paste0("Education Level (", sub(".*\\.", "", term), ")"),
        grepl("patients_sleep_quality", term) ~ paste0("Sleep Quality (", sub(".*\\.", "", term), ")"),
        grepl("Surgery_cat", term) ~ paste0("Surgery Category (", sub(".*\\.", "", term), ")"),
        term == "(Intercept)" ~ "Intercept",
        TRUE ~ term
      ),
      " [vs. Accurate: ",pooled_Multinom$pooled$y.level, "]"
    )
  ) %>%
  select(term_clean, aor_ci, p_formatted) %>%
  rename(
    "Variable / Term" = term_clean,
    "Adjusted Odds Ratio (95% CI)" = aor_ci,
    "p-value" = p_formatted
  )

pub_flextable <- flextable(table_of_model) %>%
  set_caption("Table: Predictors of Post-Operative Pain Expectations (Multinomial Logistic Regression)") %>%
  theme_booktabs() %>%
  autofit()
library(forestplot)
library(dplyr)

plot_df <- summary(pooled_Multinom, exponentiate = TRUE, conf.int = TRUE) %>%
  mutate(
    
    # Create clean variable labels that include the specific contrast
    variable = paste0(
      case_when(
        term == "analgesic_use" ~ "Analgesic Use",
        term == "analgesics_planTypical+ tramadol" ~ "Analgesics Plan (Typical + Tramadol)",
        grepl("anxiety", term) ~ paste0("Anxiety (", sub(".*\\.", "", term), ")"),
        grepl("education_level", term) ~ paste0("Education Level (", sub(".*\\.", "", term), ")"),
        grepl("patients_sleep_quality", term) ~ paste0("Sleep Quality (", sub(".*\\.", "", term), ")"),
        grepl("Surgery_cat", term) ~ paste0("Surgery Category (", sub(".*\\.", "", term), ")"),
        TRUE ~ term
      ),
      " [vs. Accurate:",pooled_Multinom$pooled$y.level , "]" # Explicitly names the contrast!
    ),
    or_ci = sprintf("%.2f (%.2f – %.2f)", estimate, conf.low, conf.high)
  )

# 2. Build the text matrix table layout (Labels + Numbers on the left side)
tabletext <- cbind(
  c("Variable", plot_df$variable),
  c("aOR (95% CI)", plot_df$or_ci),
  c("p-value", ifelse(plot_df$p.value < 0.001, "< 0.001", sprintf("%.3f", plot_df$p.value)))
)

# 3. Combine with a dummy row at the top for headers/na values for the graphical side
# forestplot expects the estimate, lower, and upper bounds for the plot points
mean_vals <- c(NA, plot_df$estimate)
lower_vals <- c(NA, plot_df$conf.low)
upper_vals <- c(NA, plot_df$conf.high)

# 4. Render the Forest Plot
forestplot(
  labeltext = tabletext,
  mean = mean_vals,
  lower = lower_vals,
  upper = upper_vals,
  xlog = TRUE,                     # Sets logarithmic scale for Odds Ratios
  zero = 1,                        # Null line reference at 1.0
  boxsize = 0.2,                   # Size of the square markers
  col = fpColors(box = "#1A365D", line = "#4A5568", summary = "black"),
  xlab = "Adjusted Odds Ratio (log scale)",
  new = FALSE
)
