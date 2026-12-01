# MATH-167R Project 03: Customer Segmentation and Retention
# Parts 1 through 3: business question, customer-level data set, and PCA

# Install packages once, if necessary:
# install.packages(c("completejourney", "tidyverse", "lubridate"))

suppressPackageStartupMessages({
  library(completejourney)
  library(tidyverse)
  library(lubridate)
  library(cluster)
})

set.seed(16703)

# Part 1 definitions:
# Unit of analysis: one household.
# Observation period: January 1 through September 30.
# Holdout period: October 1 through December 31.
# Outcome: retained = 1 when a household purchases at least once in holdout.

data(demographics)
data(transactions_sample)
data(products)

transactions <- transactions_sample
date_column <- intersect(c("transaction_timestamp", "transaction_date", "date"), names(transactions))[1]
if (is.na(date_column)) {
  stop("No transaction date column found. Expected transaction_timestamp, transaction_date, or date.")
}

transactions <- transactions %>%
  mutate(
    transaction_date = as.Date(.data[[date_column]]),
    household_id = as.character(household_id),
    basket_id = as.character(basket_id),
    product_id = as.character(product_id),
    sales_value = as.numeric(sales_value)
  )

analysis_dates <- transactions %>%
  summarise(first_transaction = min(transaction_date, na.rm = TRUE),
            last_transaction = max(transaction_date, na.rm = TRUE))
print(analysis_dates)

analysis_year <- year(min(transactions$transaction_date, na.rm = TRUE))
feature_start <- as.Date(sprintf("%d-01-01", analysis_year))
feature_end <- as.Date(sprintf("%d-09-30", analysis_year))
holdout_start <- as.Date(sprintf("%d-10-01", analysis_year))
holdout_end <- as.Date(sprintf("%d-12-31", analysis_year))

feature_transactions <- transactions %>%
  filter(transaction_date >= feature_start, transaction_date <= feature_end)
holdout_transactions <- transactions %>%
  filter(transaction_date >= holdout_start, transaction_date <= holdout_end)

if (nrow(feature_transactions) == 0 || nrow(holdout_transactions) == 0) {
  stop("One analysis period has no transactions. Check the transaction dates and year.")
}

# Part 2.1: retained is based only on holdout-period activity.
retention <- holdout_transactions %>%
  distinct(household_id) %>%
  mutate(retained = 1L)

# Part 2.2: join products before aggregating to the household level.
feature_with_products <- feature_transactions %>%
  left_join(
    products %>%
      transmute(product_id = as.character(product_id),
                product_category = coalesce(as.character(department), "Unknown")) %>%
      distinct(product_id, .keep_all = TRUE),
    by = "product_id"
  ) %>%
  mutate(product_category = replace_na(product_category, "Unknown"))

customer_features <- feature_with_products %>%
  group_by(household_id) %>%
  summarise(
    last_purchase_date = max(transaction_date, na.rm = TRUE),
    recency = as.integer(feature_end - last_purchase_date),
    frequency = n_distinct(basket_id),
    monetary = sum(sales_value, na.rm = TRUE),
    avg_basket = monetary / frequency,
    product_diversity = n_distinct(product_id),
    category_count = n_distinct(product_category),
    .groups = "drop"
  ) %>%
  left_join(demographics %>%
              mutate(household_id = as.character(household_id)) %>%
              distinct(household_id, .keep_all = TRUE),
            by = "household_id") %>%
  left_join(retention, by = "household_id") %>%
  mutate(retained = as.integer(replace_na(retained, 0L)))

dir.create("output", showWarnings = FALSE)
write_csv(customer_features, "output/customer_features.csv", na = "")

data_audit <- tibble(
  quantity = c("Feature-period transactions", "Holdout-period transactions",
               "Households with feature-period purchases",
               "Households retained in holdout period",
               "Households in customer-level data set"),
  value = c(nrow(feature_transactions), nrow(holdout_transactions),
            n_distinct(feature_transactions$household_id),
            sum(customer_features$retained), nrow(customer_features))
)
print(data_audit)
write_csv(data_audit, "output/data_audit.csv")

missing_summary <- customer_features %>%
  summarise(across(everything(), ~ sum(is.na(.)))) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "missing_values")
print(missing_summary)
write_csv(missing_summary, "output/missing_summary.csv")

# -----------------------------
# Part 3: PCA—summarize customer behavior
# -----------------------------
# PCA is performed on standardized behavioral variables only. The retention
# outcome and household demographics are excluded because they are not
# customer-behavior dimensions for this unsupervised summary.
pca_variables <- c(
  "recency", "frequency", "monetary", "avg_basket",
  "product_diversity", "category_count"
)

pca_data <- customer_features %>%
  select(household_id, all_of(pca_variables)) %>%
  drop_na()

if (nrow(pca_data) < 3) {
  stop("Too few complete households are available for PCA.")
}

# scale() centers each variable at zero and divides by its standard deviation.
# This prevents monetary variables from dominating variables measured in days
# or counts.
pca_matrix <- pca_data %>%
  select(all_of(pca_variables)) %>%
  as.matrix()

pca_fit <- prcomp(pca_matrix, center = TRUE, scale. = TRUE)

explained_variance <- tibble(
  component = paste0("PC", seq_along(pca_fit$sdev)),
  standard_deviation = pca_fit$sdev,
  variance = pca_fit$sdev^2,
  proportion_variance = pca_fit$sdev^2 / sum(pca_fit$sdev^2),
  cumulative_variance = cumsum(pca_fit$sdev^2 / sum(pca_fit$sdev^2))
)

loadings <- as.data.frame(pca_fit$rotation) %>%
  rownames_to_column("variable")

pca_scores <- as.data.frame(pca_fit$x) %>%
  mutate(household_id = pca_data$household_id) %>%
  select(household_id, everything())

write_csv(explained_variance, "output/pca_explained_variance.csv")
write_csv(loadings, "output/pca_loadings.csv")
write_csv(pca_scores, "output/pca_scores.csv")

# Scree plot: use the first several components to show how much variation
# each principal component explains.
scree_plot <- ggplot(explained_variance,
                     aes(x = component, y = proportion_variance)) +
  geom_col(fill = "steelblue") +
  geom_point(size = 2) +
  geom_line(aes(group = 1), linewidth = 0.6) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    title = "PCA Scree Plot",
    x = "Principal component",
    y = "Proportion of variance explained"
  ) +
  theme_minimal()

ggsave("output/pca_scree_plot.png", scree_plot, width = 7, height = 5, dpi = 300)

# Print the main PCA diagnostics for interpretation in the report.
print(explained_variance)
print(loadings)

# -----------------------------
# Part 4: K-means clustering
# -----------------------------
# Use enough PCA scores to explain at least 80% of the standardized behavioral
# variation, with at least two components. This reduces redundant inputs while
# preserving most of the information in the customer features.
n_pcs <- max(2, which(explained_variance$cumulative_variance >= 0.80)[1])
n_pcs <- min(n_pcs, ncol(pca_scores) - 1)
pca_cluster_variables <- paste0("PC", seq_len(n_pcs))
cluster_input <- pca_scores %>% select(all_of(pca_cluster_variables))

# Compare k = 2 through k = 6. Each candidate uses multiple random starts.
k_values <- 2:6
pair_index <- {
  set.seed(16703)
  tibble(i = sample(seq_len(nrow(cluster_input)), 5000, replace = TRUE),
         j = sample(seq_len(nrow(cluster_input)), 5000, replace = TRUE))
}

pairwise_cluster_agreement <- function(labels_a, labels_b, pairs) {
  same_a <- labels_a[pairs$i] == labels_a[pairs$j]
  same_b <- labels_b[pairs$i] == labels_b[pairs$j]
  mean(same_a == same_b)
}

cluster_diagnostics <- map_dfr(k_values, function(k) {
  fit <- kmeans(cluster_input, centers = k, nstart = 50)
  sil <- silhouette(fit$cluster, dist(cluster_input))
  stability_fits <- map(1:10, ~ kmeans(cluster_input, centers = k, nstart = 1)$cluster)
  stability <- mean(map_dbl(stability_fits[-1], ~
                              pairwise_cluster_agreement(stability_fits[[1]], .x, pair_index)))
  tibble(
    k = k,
    total_withinss = fit$tot.withinss,
    average_silhouette = mean(sil[, "sil_width"]),
    smallest_cluster_n = min(table(fit$cluster)),
    smallest_cluster_pct = min(table(fit$cluster)) / nrow(cluster_input),
    random_start_stability = stability
  )
})

# Prefer a solution with a usable minimum cluster size. Among usable solutions,
# choose the one with the highest average silhouette width. If no solution has
# at least 5% in every group, choose the overall silhouette maximum and report
# the size limitation.
usable_k <- cluster_diagnostics %>% filter(smallest_cluster_pct >= 0.05)
selection_pool <- if (nrow(usable_k) > 0) usable_k else cluster_diagnostics
chosen_k <- selection_pool %>%
  arrange(desc(average_silhouette), total_withinss) %>%
  slice(1) %>%
  pull(k)

final_kmeans <- kmeans(cluster_input, centers = chosen_k, nstart = 100)
final_silhouette <- silhouette(final_kmeans$cluster, dist(cluster_input))

cluster_assignments <- pca_scores %>%
  select(household_id) %>%
  mutate(cluster = factor(final_kmeans$cluster))

cluster_profiles <- cluster_assignments %>%
  left_join(customer_features, by = "household_id") %>%
  group_by(cluster) %>%
  summarise(
    customers = n(),
    customer_pct = n() / nrow(cluster_assignments),
    mean_recency = mean(recency, na.rm = TRUE),
    median_recency = median(recency, na.rm = TRUE),
    mean_frequency = mean(frequency, na.rm = TRUE),
    median_frequency = median(frequency, na.rm = TRUE),
    mean_monetary = mean(monetary, na.rm = TRUE),
    median_monetary = median(monetary, na.rm = TRUE),
    mean_avg_basket = mean(avg_basket, na.rm = TRUE),
    mean_product_diversity = mean(product_diversity, na.rm = TRUE),
    mean_category_count = mean(category_count, na.rm = TRUE),
    return_rate = mean(retained, na.rm = TRUE),
    .groups = "drop"
  )

cluster_diagnostics <- cluster_diagnostics %>%
  mutate(chosen = k == chosen_k)

write_csv(cluster_diagnostics, "output/kmeans_diagnostics.csv")
write_csv(cluster_profiles, "output/cluster_profiles.csv")
write_csv(cluster_assignments, "output/cluster_assignments.csv")

elbow_plot <- ggplot(cluster_diagnostics, aes(k, total_withinss)) +
  geom_line() + geom_point(size = 2) +
  geom_point(data = filter(cluster_diagnostics, chosen), color = "firebrick", size = 4) +
  labs(title = "K-means Elbow Diagnostic", x = "Number of clusters (k)",
       y = "Total within-cluster sum of squares") +
  theme_minimal()
ggsave("output/kmeans_elbow_plot.png", elbow_plot, width = 7, height = 5, dpi = 300)

silhouette_plot <- ggplot(cluster_diagnostics, aes(k, average_silhouette)) +
  geom_line() + geom_point(size = 2) +
  geom_point(data = filter(cluster_diagnostics, chosen), color = "firebrick", size = 4) +
  labs(title = "Average Silhouette Diagnostic", x = "Number of clusters (k)",
       y = "Average silhouette width") +
  theme_minimal()
ggsave("output/kmeans_silhouette_plot.png", silhouette_plot, width = 7, height = 5, dpi = 300)

# -----------------------------
# Part 5: Meaningful customer segments
# -----------------------------
# Labels are assigned from the observed cluster profiles rather than from
# cluster number alone. The rules emphasize value, engagement, recency, and
# opportunity so the labels suggest different marketing actions.
profile_ranked <- cluster_profiles %>%
  mutate(
    value_score = percent_rank(mean_monetary) + percent_rank(mean_frequency),
    recent_score = 1 - percent_rank(mean_recency),
    engagement_score = percent_rank(mean_product_diversity) + percent_rank(mean_category_count),
    risk_score = percent_rank(mean_recency) + percent_rank(mean_monetary),
    growth_score = (1 - percent_rank(mean_monetary)) + percent_rank(mean_frequency) +
      (1 - percent_rank(return_rate))
  )

most_valuable_cluster <- profile_ranked %>% arrange(desc(value_score)) %>% slice(1) %>% pull(cluster)
most_at_risk_value_cluster <- profile_ranked %>% arrange(desc(risk_score)) %>% slice(1) %>% pull(cluster)

segment_profiles <- profile_ranked %>%
  mutate(
    segment = case_when(
      cluster == most_at_risk_value_cluster & mean_monetary >= median(mean_monetary) ~
        "High-value customers at risk",
      cluster == most_valuable_cluster & mean_recency <= median(mean_recency) ~
        "VIP loyal customers",
      growth_score == max(growth_score) ~
        "Promotion-driven growth customers",
      TRUE ~ "Occasional or low-touch customers"
    ),
    evidence = case_when(
      segment == "High-value customers at risk" ~
        "High spending combined with relatively high recency; valuable but less recently engaged.",
      segment == "VIP loyal customers" ~
        "High spending and repeat activity combined with recent engagement.",
      segment == "Promotion-driven growth customers" ~
        "Meaningful repeat activity with room to increase spending or return probability.",
      TRUE ~ "Profile-based segment"
    ),
    likely_need = case_when(
      segment == "High-value customers at risk" ~ "Relevant win-back communication and recognition.",
      segment == "VIP loyal customers" ~ "Recognition, convenience, and early access rather than broad discounts.",
      segment == "Promotion-driven growth customers" ~ "Targeted incentives and cross-selling.",
      TRUE ~ "Low-cost reminders and seasonal communication."
    ),
    marketing_action = case_when(
      segment == "High-value customers at risk" ~ "Targeted win-back campaign with incremental-sales test.",
      segment == "VIP loyal customers" ~ "Loyalty benefits, early access, and personalized recommendations.",
      segment == "Promotion-driven growth customers" ~ "Targeted offer plus cross-category recommendation.",
      TRUE ~ "Automated low-cost email or app communication; avoid expensive outreach."
    )
  )

# -----------------------------
# Part 6: Logistic regression
# -----------------------------
# The prediction question is: given information available at the end of the
# feature period, what is the probability that the household returns during
# the holdout period?
model_data <- customer_features %>%
  inner_join(cluster_assignments, by = "household_id") %>%
  inner_join(pca_scores, by = "household_id", suffix = c("", "_pca")) %>%
  select(household_id, retained, cluster, all_of(pca_variables), starts_with("PC")) %>%
  drop_na()

if (n_distinct(model_data$retained) < 2) {
  stop("Logistic regression requires both retained = 0 and retained = 1 households.")
}

# Stratified 75/25 split so both outcome classes are represented in training
# and testing whenever the class sizes permit it.
train_ids <- model_data %>%
  group_by(retained) %>%
  slice_sample(prop = 0.75) %>%
  ungroup() %>%
  pull(household_id)
train_data <- model_data %>% filter(household_id %in% train_ids)
test_data <- model_data %>% filter(!household_id %in% train_ids)

behavior_formula <- as.formula(
  paste("retained ~", paste(pca_variables, collapse = " + "))
)
pca_formula <- as.formula(
  paste("retained ~", paste(paste0("PC", seq_len(n_pcs)), collapse = " + "))
)
cluster_formula <- retained ~ cluster

behavior_model <- glm(behavior_formula, data = train_data, family = binomial())
pca_model <- glm(pca_formula, data = train_data, family = binomial())
cluster_model <- glm(cluster_formula, data = train_data, family = binomial())

test_predictions <- test_data %>%
  mutate(
    predicted_probability = predict(behavior_model, newdata = test_data, type = "response"),
    predicted_class = factor(if_else(predicted_probability >= 0.50, 1, 0), levels = c(0, 1)),
    actual_class = factor(retained, levels = c(0, 1))
  )

tp <- sum(test_predictions$predicted_class == 1 & test_predictions$actual_class == 1)
tn <- sum(test_predictions$predicted_class == 0 & test_predictions$actual_class == 0)
fp <- sum(test_predictions$predicted_class == 1 & test_predictions$actual_class == 0)
fn <- sum(test_predictions$predicted_class == 0 & test_predictions$actual_class == 1)

model_metrics <- tibble(
  cutoff = 0.50,
  accuracy = (tp + tn) / nrow(test_predictions),
  sensitivity = if_else(tp + fn == 0, NA_real_, tp / (tp + fn)),
  specificity = if_else(tn + fp == 0, NA_real_, tn / (tn + fp)),
  precision = if_else(tp + fp == 0, NA_real_, tp / (tp + fp)),
  true_positives = tp, true_negatives = tn,
  false_positives = fp, false_negatives = fn
)

# A base-R ROC calculation avoids requiring an additional modeling package.
roc_data <- test_predictions %>%
  arrange(desc(predicted_probability)) %>%
  mutate(
    tpr = cumsum(actual_class == 1) / sum(actual_class == 1),
    fpr = cumsum(actual_class == 0) / sum(actual_class == 0)
  )
roc_auc <- sum(diff(c(0, roc_data$fpr, 1)) *
                 c(0, roc_data$tpr, 1)[-length(c(0, roc_data$tpr, 1))])
model_metrics$roc_auc <- roc_auc

calibration <- test_predictions %>%
  mutate(probability_bin = ntile(predicted_probability, 10)) %>%
  group_by(probability_bin) %>%
  summarise(mean_predicted = mean(predicted_probability),
            observed_return_rate = mean(retained), customers = n(), .groups = "drop")

write_csv(test_predictions, "output/logistic_test_predictions.csv")
write_csv(model_metrics, "output/logistic_metrics.csv")
write_csv(calibration, "output/logistic_calibration.csv")

calibration_plot <- ggplot(calibration,
                           aes(mean_predicted, observed_return_rate, size = customers)) +
  geom_point(color = "steelblue") +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  labs(title = "Logistic Model Calibration",
       x = "Mean predicted return probability",
       y = "Observed return rate") +
  theme_minimal()
ggsave("output/logistic_calibration_plot.png", calibration_plot,
       width = 7, height = 5, dpi = 300)

# Compare behavioral variables, PCA scores, and cluster indicators. PCA scores
# reduce redundancy; VIF values are calculated for the original model inputs.
vif_values <- map_dfr(seq_along(pca_variables), function(i) {
  response <- pca_variables[i]
  predictors <- pca_variables[-i]
  auxiliary <- lm(as.formula(paste(response, "~", paste(predictors, collapse = " + "))),
                  data = train_data)
  r_squared <- summary(auxiliary)$r.squared
  tibble(variable = response, VIF = 1 / (1 - r_squared))
})

model_comparison <- tibble(
  model = c("Original behavioral variables", "PCA scores", "Cluster indicators"),
  AIC = c(AIC(behavior_model), AIC(pca_model), AIC(cluster_model))
)

write_csv(vif_values, "output/behavior_vif.csv")
write_csv(model_comparison, "output/logistic_model_comparison.csv")

# -----------------------------
# Part 7: $1,000,000 marketing allocation
# -----------------------------
# Score each segment using value, risk, and growth opportunity. The allocation
# is intentionally not based on return probability alone: customers already
# likely to return may produce little incremental lift from expensive contact.
all_customer_predictions <- model_data %>%
  mutate(predicted_return_probability = predict(behavior_model,
                                                newdata = model_data,
                                                type = "response")) %>%
  left_join(segment_profiles %>% select(cluster, segment, marketing_action), by = "cluster")

allocation_profiles <- all_customer_predictions %>%
  group_by(cluster, segment, marketing_action) %>%
  summarise(
    customers = n(),
    predicted_return_rate = mean(predicted_return_probability),
    value_measure = mean(monetary),
    mean_recency = mean(recency),
    mean_frequency = mean(frequency),
    mean_monetary = mean(monetary),
    .groups = "drop"
  ) %>%
  mutate(
    value_rank = percent_rank(mean_monetary),
    growth_rank = percent_rank(mean_frequency) + (1 - percent_rank(predicted_return_rate)),
    risk_rank = percent_rank(mean_recency),
    strategic_score = 0.40 * value_rank + 0.35 * growth_rank + 0.25 * risk_rank,
    raw_allocation = strategic_score / sum(strategic_score) * 1000000,
    allocation = round(raw_allocation / 1000) * 1000
  )

# Correct rounding so the final allocation equals exactly $1,000,000.
allocation_profiles$allocation[nrow(allocation_profiles)] <-
  allocation_profiles$allocation[nrow(allocation_profiles)] +
  (1000000 - sum(allocation_profiles$allocation))

allocation_profiles <- allocation_profiles %>%
  mutate(percent_budget = allocation / 1000000,
         justification = case_when(
           strategic_score == max(strategic_score) ~
             "Highest combined value, growth, and/or reactivation opportunity.",
           predicted_return_rate > median(predicted_return_rate) & value_measure > median(value_measure) ~
             "Protect valuable customers with efficient relationship marketing.",
           predicted_return_rate < median(predicted_return_rate) ~
             "Use targeted testing rather than assuming expensive marketing will pay off.",
           TRUE ~ "Maintain lower-cost contact while monitoring incremental value."
         ))

write_csv(allocation_profiles, "output/marketing_budget_allocation.csv")

# Segment-level evaluation of the held-out predictions.
segment_evaluation <- test_predictions %>%
  left_join(segment_profiles %>% select(cluster, segment), by = "cluster") %>%
  group_by(cluster, segment) %>%
  summarise(customers = n(),
            predicted_return_rate = mean(predicted_probability),
            observed_return_rate = mean(retained),
            .groups = "drop")
write_csv(segment_evaluation, "output/segment_model_evaluation.csv")

print(cluster_diagnostics)
print(cluster_profiles)
print(model_metrics)
print(vif_values)
print(allocation_profiles)
