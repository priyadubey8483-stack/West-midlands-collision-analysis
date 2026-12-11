
library(dplyr); library(readr); library(randomForest); library(pROC); library(ggplot2)
set.seed(42)

collisions <- read_csv("west_midlands_collisions_clean.csv", show_col_types = FALSE)
vehicles   <- read_csv("west_midlands_vehicles_clean.csv",   show_col_types = FALSE)

# ---- 1. Summarise the Vehicles file to ONE row per collision ----
# (a collision can involve several vehicles; -1 in STATS19 means "not recorded")
veh_summary <- vehicles %>%
  mutate(driver_age = ifelse(age_of_driver > 0, age_of_driver, NA)) %>%
  group_by(collision_index) %>%
  summarise(
    youngest_driver_age = suppressWarnings(min(driver_age, na.rm = TRUE)),
    oldest_driver_age   = suppressWarnings(max(driver_age, na.rm = TRUE)),
    motorcycle_involved = as.integer(any(vehicle_type %in% c(2, 3, 4, 5, 23, 97))),
    pedal_cycle_involved = as.integer(any(vehicle_type == 1)),
    hgv_or_bus_involved = as.integer(any(vehicle_type %in% c(11, 20, 21, 98))),
    .groups = "drop") %>%
  mutate(across(c(youngest_driver_age, oldest_driver_age), ~ ifelse(is.finite(.x), .x, NA)))

cat("Vehicle rows:", nrow(vehicles), "| collisions with vehicle info:", nrow(veh_summary), "\n")

# ---- 2. Join to the collisions and prepare the modelling data ----
model_data <- collisions %>%
  left_join(veh_summary, by = "collision_index") %>%
  mutate(
    severe = factor(ifelse(severity_label %in% c("Fatal", "Serious"), "Severe", "Slight"),
                    levels = c("Slight", "Severe")),
    road_type_label = factor(road_type_label), light_label = factor(light_label),
    weather_label = factor(weather_label), urban_rural_label = factor(urban_rural_label),
    day_label = factor(day_label), speed_limit = as.numeric(speed_limit), hour = as.numeric(hour),
    across(c(motorcycle_involved, pedal_cycle_involved, hgv_or_bus_involved), ~ ifelse(is.na(.x), 0L, .x))) %>%
  filter(!is.na(hour), !is.na(speed_limit), speed_limit > 0)

# missing driver ages are filled with the median (stored for the dashboard)
age_fill <- c(youngest = median(model_data$youngest_driver_age, na.rm = TRUE),
              oldest   = median(model_data$oldest_driver_age,   na.rm = TRUE))
model_data <- model_data %>%
  mutate(youngest_driver_age = ifelse(is.na(youngest_driver_age), age_fill["youngest"], youngest_driver_age),
         oldest_driver_age   = ifelse(is.na(oldest_driver_age),   age_fill["oldest"],   oldest_driver_age)) %>%
  select(severe, road_type_label, light_label, weather_label, urban_rural_label, day_label,
         speed_limit, hour, number_of_vehicles, youngest_driver_age, oldest_driver_age,
         motorcycle_involved, pedal_cycle_involved, hgv_or_bus_involved)

cat("Modelling rows:", nrow(model_data), "\n"); print(round(100 * prop.table(table(model_data$severe)), 1))

# ---- 3. Stratified 70/30 split ----
train_idx <- unlist(lapply(split(seq_len(nrow(model_data)), model_data$severe),
                           function(i) sample(i, floor(0.7 * length(i)))))
train_data <- model_data[train_idx, ]; test_data <- model_data[-train_idx, ]
cat("Train:", nrow(train_data), "| Test:", nrow(test_data), "\n")

metrics <- function(prob, actual, thr) {
  pred <- prob > thr; sev <- actual == "Severe"
  tp <- sum(pred & sev); fp <- sum(pred & !sev); fn <- sum(!pred & sev); tn <- sum(!pred & !sev)
  rec <- tp / (tp + fn); prec <- ifelse(tp + fp > 0, tp / (tp + fp), NA); spec <- tn / (tn + fp)
  data.frame(threshold = thr, accuracy = (tp + tn) / length(sev), recall = rec, precision = prec,
             f1 = 2 * prec * rec / (prec + rec), balanced_accuracy = (rec + spec) / 2)
}

# ---- 4. Baseline: logistic regression (Youden threshold) ----
log_model <- glm(severe ~ ., data = train_data, family = binomial)
log_probs <- predict(log_model, newdata = test_data, type = "response")
log_roc <- roc(test_data$severe, log_probs, levels = c("Slight", "Severe"), direction = "<", quiet = TRUE)
log_thr <- as.numeric(coords(log_roc, "best", best.method = "youden", ret = "threshold"))
cat("\n=== LOGISTIC REGRESSION (threshold", round(log_thr, 3), ") ===\n")
print(table(Predicted = ifelse(log_probs > log_thr, "Severe", "Slight"), Actual = test_data$severe))
print(round(metrics(log_probs, test_data$severe, log_thr), 3)); cat("AUC:", round(auc(log_roc), 3), "\n")

# ---- 5. Primary model: Random Forest (balanced sampling) ----
n_sev <- sum(train_data$severe == "Severe")
rf_model <- randomForest(severe ~ ., data = train_data, ntree = 300, importance = TRUE,
                         sampsize = c(Slight = n_sev, Severe = n_sev), strata = train_data$severe)
rf_probs <- predict(rf_model, newdata = test_data, type = "prob")[, "Severe"]
rf_roc <- roc(test_data$severe, rf_probs, levels = c("Slight", "Severe"), direction = "<", quiet = TRUE)
cat("\n=== RANDOM FOREST (threshold 0.50) ===\n")
print(table(Predicted = ifelse(rf_probs > 0.5, "Severe", "Slight"), Actual = test_data$severe))
print(round(metrics(rf_probs, test_data$severe, 0.5), 3)); cat("AUC:", round(auc(rf_roc), 3), "\n")

# ---- 6. Accuracy vs recall trade-off at different thresholds ----
thr_table <- do.call(rbind, lapply(c(0.30, 0.40, 0.50, 0.55, 0.60, 0.65, 0.70), function(t) metrics(rf_probs, test_data$severe, t)))
thr_table[, -1] <- round(thr_table[, -1], 3)
cat("\n=== THRESHOLD TRADE-OFF (Random Forest) ===\n"); print(thr_table)
cat("\nAlways predicting 'Slight' would score accuracy =", round(mean(test_data$severe == "Slight"), 3), "with recall = 0\n")

# ---- 7. Feature importance ----
imp <- as.data.frame(importance(rf_model)); imp$feature <- rownames(imp)
cat("\n=== FEATURE IMPORTANCE (Mean Decrease Gini) ===\n")
print(imp[order(-imp$MeanDecreaseGini), c("feature", "MeanDecreaseGini")], row.names = FALSE)

# ---- 8. Save for the dashboard and the report ----
saveRDS(rf_model, "rf_model.rds"); saveRDS(log_model, "log_model.rds")
saveRDS(list(age_fill = age_fill, thr_table = thr_table, rf_auc = as.numeric(auc(rf_roc)),
             log_auc = as.numeric(auc(log_roc))), "model_results.rds")
write_csv(thr_table, "threshold_tradeoff.csv")
