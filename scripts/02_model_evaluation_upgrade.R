# NYC Motor Vehicle Crash Analysis
# Model Evaluation Upgrade
# Adds confusion matrix, F1 score, ROC curve, and AUC

# -----------------------------
# 1. Setup
# -----------------------------

options(repos = c(CRAN = "https://cloud.r-project.org"))

required_packages <- c("readr", "dplyr", "ggplot2", "pROC")

for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}

library(readr)
library(dplyr)
library(ggplot2)
library(pROC)

set.seed(123)

if (!dir.exists("figures")) dir.create("figures")
if (!dir.exists("tables")) dir.create("tables")

# -----------------------------
# 2. Load modeling dataset
# -----------------------------

model_data <- read_csv("tables/q10_model_data_used.csv", show_col_types = FALSE)

model_data <- model_data %>%
  mutate(
    injury_binary = as.integer(injury_binary),
    borough = as.factor(borough),
    weekend = as.factor(weekend),
    season = as.factor(season),
    factor_group = as.factor(factor_group),
    vehicle_group = as.factor(vehicle_group)
  ) %>%
  filter(!is.na(injury_binary))

# -----------------------------
# 3. Train/test split
# -----------------------------

n <- nrow(model_data)
train_index <- sample(seq_len(n), size = floor(0.70 * n))

train_data <- model_data[train_index, ]
test_data <- model_data[-train_index, ]

# -----------------------------
# 4. Majority-class baseline
# -----------------------------

majority_class <- as.integer(names(sort(table(train_data$injury_binary), decreasing = TRUE))[1])

baseline_pred <- rep(majority_class, nrow(test_data))

# -----------------------------
# 5. Logistic regression model
# -----------------------------

log_model <- glm(
  injury_binary ~ borough + crash_hour + weekend + season + factor_group + vehicle_group,
  data = train_data,
  family = binomial
)

log_prob <- predict(log_model, newdata = test_data, type = "response")
log_pred <- ifelse(log_prob >= 0.50, 1, 0)

# -----------------------------
# 6. Metric function
# -----------------------------

calculate_metrics <- function(actual, predicted, probabilities = NULL, model_name = "Model") {
  actual <- as.integer(actual)
  predicted <- as.integer(predicted)

  tp <- sum(actual == 1 & predicted == 1)
  tn <- sum(actual == 0 & predicted == 0)
  fp <- sum(actual == 0 & predicted == 1)
  fn <- sum(actual == 1 & predicted == 0)

  accuracy <- (tp + tn) / length(actual)
  sensitivity <- ifelse((tp + fn) == 0, NA, tp / (tp + fn))
  specificity <- ifelse((tn + fp) == 0, NA, tn / (tn + fp))
  precision <- ifelse((tp + fp) == 0, NA, tp / (tp + fp))
  recall <- sensitivity
  f1 <- ifelse(is.na(precision) | is.na(recall) | (precision + recall) == 0,
               NA,
               2 * precision * recall / (precision + recall))

  auc_value <- NA

  if (!is.null(probabilities)) {
    roc_obj <- roc(actual, probabilities, quiet = TRUE)
    auc_value <- as.numeric(auc(roc_obj))
  }

  tibble(
    model = model_name,
    accuracy = accuracy,
    sensitivity = sensitivity,
    specificity = specificity,
    precision = precision,
    recall = recall,
    f1_score = f1,
    auc = auc_value,
    true_positive = tp,
    true_negative = tn,
    false_positive = fp,
    false_negative = fn
  )
}

baseline_metrics <- calculate_metrics(
  actual = test_data$injury_binary,
  predicted = baseline_pred,
  probabilities = NULL,
  model_name = "Majority-Class Baseline"
)

logistic_metrics <- calculate_metrics(
  actual = test_data$injury_binary,
  predicted = log_pred,
  probabilities = log_prob,
  model_name = "Logistic Regression"
)

model_metrics <- bind_rows(baseline_metrics, logistic_metrics)

write_csv(model_metrics, "tables/q10_model_performance_upgraded.csv")

# -----------------------------
# 7. Confusion matrix table
# -----------------------------

confusion_matrix <- tibble(
  actual = test_data$injury_binary,
  predicted = log_pred
) %>%
  count(actual, predicted, name = "count")

write_csv(confusion_matrix, "tables/q10_logistic_confusion_matrix.csv")

# -----------------------------
# 8. Confusion matrix figure
# -----------------------------

confusion_plot <- confusion_matrix %>%
  mutate(
    actual = ifelse(actual == 1, "Actual Injury", "Actual No Injury"),
    predicted = ifelse(predicted == 1, "Predicted Injury", "Predicted No Injury")
  ) %>%
  ggplot(aes(x = predicted, y = actual, fill = count)) +
  geom_tile() +
  geom_text(aes(label = count), size = 5) +
  labs(
    title = "Logistic Regression Confusion Matrix",
    x = "Predicted Class",
    y = "Actual Class",
    fill = "Count"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  filename = "figures/figure16_logistic_confusion_matrix.png",
  plot = confusion_plot,
  width = 7,
  height = 5,
  dpi = 300
)

# -----------------------------
# 9. ROC curve and AUC
# -----------------------------

roc_obj <- roc(test_data$injury_binary, log_prob, quiet = TRUE)

roc_data <- tibble(
  specificity = roc_obj$specificities,
  sensitivity = roc_obj$sensitivities
) %>%
  mutate(false_positive_rate = 1 - specificity)

write_csv(
  roc_data,
  "tables/q10_logistic_roc_curve_points.csv"
)

auc_value <- as.numeric(auc(roc_obj))

roc_plot <- ggplot(roc_data, aes(x = false_positive_rate, y = sensitivity)) +
  geom_line(linewidth = 1) +
  geom_abline(linetype = "dashed") +
  labs(
    title = paste0("ROC Curve for Logistic Regression (AUC = ", round(auc_value, 3), ")"),
    x = "False Positive Rate",
    y = "True Positive Rate"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  filename = "figures/figure17_logistic_roc_curve.png",
  plot = roc_plot,
  width = 7,
  height = 5,
  dpi = 300
)

# -----------------------------
# 10. Print summary
# -----------------------------

print(model_metrics)
cat("\nSaved upgraded model metrics, confusion matrix, and ROC curve.\n")
