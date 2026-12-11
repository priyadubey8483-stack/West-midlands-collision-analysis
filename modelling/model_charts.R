
library(ggplot2); library(dplyr); library(pROC); library(randomForest)
stopifnot(exists("rf_model"), exists("rf_probs"), exists("log_roc"), exists("rf_roc"), exists("test_data"), exists("thr_table"))
dir.create("charts", showWarnings = FALSE)

# CHART 11: Random Forest confusion matrix (threshold 0.50)
rf_cm <- table(Predicted = ifelse(rf_probs > 0.5, "Severe", "Slight"), Actual = test_data$severe)
p_cm <- ggplot(as.data.frame(rf_cm), aes(x = Actual, y = Predicted, fill = Freq)) +
  geom_tile(color = "white") +
  geom_text(aes(label = Freq), size = 6, fontface = "bold") +
  scale_fill_gradient(low = "#dbeafe", high = "#2563eb") +
  labs(title = "Random Forest Confusion Matrix (Test Set)") +
  theme_minimal(base_size = 14)
ggsave("charts/11_confusion_matrix.png", p_cm, width = 6, height = 5, dpi = 150)

# CHART 12: ROC curves, logistic regression vs Random Forest
png("charts/12_roc_comparison.png", width = 1100, height = 750, res = 150)
plot(log_roc, col = "#f59e0b", lwd = 2, main = "ROC Curve: Logistic Regression vs Random Forest")
plot(rf_roc, col = "#2563eb", lwd = 2, add = TRUE)
legend("bottomright", legend = c(paste0("Logistic Regression (AUC = ", round(auc(log_roc), 3), ")"),
                                 paste0("Random Forest (AUC = ", round(auc(rf_roc), 3), ")")),
       col = c("#f59e0b", "#2563eb"), lwd = 2)
dev.off()

# CHART 14: Random Forest feature importance
imp_df <- data.frame(Feature = rownames(importance(rf_model)),
                     MeanDecreaseGini = importance(rf_model)[, "MeanDecreaseGini"]) %>%
  arrange(desc(MeanDecreaseGini))
p_imp <- ggplot(imp_df, aes(x = reorder(Feature, MeanDecreaseGini), y = MeanDecreaseGini)) +
  geom_col(fill = "#2563eb") + coord_flip() +
  labs(title = "Random Forest Feature Importance", x = NULL, y = "Mean Decrease in Gini") +
  theme_minimal(base_size = 14)
ggsave("charts/14_feature_importance.png", p_imp, width = 8, height = 5, dpi = 150)

# CHART 13: accuracy vs recall as the decision threshold changes
tt <- rbind(data.frame(threshold = thr_table$threshold, value = thr_table$accuracy, measure = "Accuracy"),
            data.frame(threshold = thr_table$threshold, value = thr_table$recall,   measure = "Recall (Severe)"),
            data.frame(threshold = thr_table$threshold, value = thr_table$precision, measure = "Precision (Severe)"))
p_thr <- ggplot(tt, aes(x = threshold, y = value, colour = measure)) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  geom_hline(yintercept = mean(test_data$severe == "Slight"), linetype = "dashed", colour = "#555555") +
  annotate("text", x = 0.30, y = mean(test_data$severe == "Slight") + 0.03, hjust = 0, size = 3.6,
           label = "Always predicting 'Slight' = 79.2% accuracy, 0% recall", colour = "#555555") +
  scale_colour_manual(values = c("Accuracy" = "#2563eb", "Recall (Severe)" = "#b91c1c", "Precision (Severe)" = "#f59e0b")) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.9)) +
  labs(title = "Accuracy, Recall and Precision by Decision Threshold (Random Forest)",
       x = "Classification threshold (probability of Severe)", y = NULL, colour = NULL) +
  theme_minimal(base_size = 13) + theme(legend.position = "bottom")
ggsave("charts/13_threshold_tradeoff.png", p_thr, width = 9, height = 5.5, dpi = 150)
cat("Charts saved to the 'charts' folder\n")
