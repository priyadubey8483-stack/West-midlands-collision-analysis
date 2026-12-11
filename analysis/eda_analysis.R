library(dplyr)
library(ggplot2)
library(scales)

collisions <- readr::read_csv("processed/west_midlands_collisions_clean.csv", show_col_types = FALSE)

out_charts <- "charts"
dir.create(out_charts, showWarnings = FALSE)

theme_set(theme_minimal(base_size = 13))

p1 <- collisions %>%
  count(severity_label) %>%
  mutate(severity_label = factor(severity_label, levels = c("Fatal","Serious","Slight"))) %>%
  ggplot(aes(x = severity_label, y = n, fill = severity_label)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = comma(n)), vjust = -0.4) +
  scale_fill_manual(values = c("Fatal" = "#b91c1c", "Serious" = "#f59e0b", "Slight" = "#2563eb")) +
  labs(title = "Collision Severity Distribution, West Midlands (2023-2025)",
       x = NULL, y = "Number of collisions")
ggsave(file.path(out_charts, "01_severity_distribution.png"), p1, width = 7, height = 5, dpi = 150)


p2 <- collisions %>%
  count(weather_label, severity_label) %>%
  ggplot(aes(x = reorder(weather_label, n, sum), y = n, fill = severity_label)) +
  geom_col(position = "fill") +
  coord_flip() +
  scale_y_continuous(labels = percent) +
  scale_fill_manual(values = c("Fatal" = "#b91c1c", "Serious" = "#f59e0b", "Slight" = "#2563eb")) +
  labs(title = "Collision Severity by Weather Condition", x = NULL, y = "Proportion", fill = "Severity")
ggsave(file.path(out_charts, "02_severity_by_weather.png"), p2, width = 8, height = 5, dpi = 150)

p3 <- collisions %>%
  count(road_type_label, severity_label) %>%
  ggplot(aes(x = reorder(road_type_label, n, sum), y = n, fill = severity_label)) +
  geom_col(position = "fill") +
  coord_flip() +
  scale_y_continuous(labels = percent) +
  scale_fill_manual(values = c("Fatal" = "#b91c1c", "Serious" = "#f59e0b", "Slight" = "#2563eb")) +
  labs(title = "Collision Severity by Road Type", x = NULL, y = "Proportion", fill = "Severity")
ggsave(file.path(out_charts, "03_severity_by_roadtype.png"), p3, width = 8, height = 5, dpi = 150)


p4 <- collisions %>%
  count(light_label, severity_label) %>%
  ggplot(aes(x = reorder(light_label, n, sum), y = n, fill = severity_label)) +
  geom_col(position = "fill") +
  coord_flip() +
  scale_y_continuous(labels = percent) +
  scale_fill_manual(values = c("Fatal" = "#b91c1c", "Serious" = "#f59e0b", "Slight" = "#2563eb")) +
  labs(title = "Collision Severity by Light Conditions", x = NULL, y = "Proportion", fill = "Severity")
ggsave(file.path(out_charts, "04_severity_by_light.png"), p4, width = 8, height = 5, dpi = 150)


p5 <- collisions %>%
  filter(!is.na(hour)) %>%
  count(hour, severity_label) %>%
  ggplot(aes(x = hour, y = n, fill = severity_label)) +
  geom_col() +
  scale_fill_manual(values = c("Fatal" = "#b91c1c", "Serious" = "#f59e0b", "Slight" = "#2563eb")) +
  scale_x_continuous(breaks = 0:23) +
  labs(title = "Collisions by Hour of Day", x = "Hour", y = "Number of collisions", fill = "Severity")
ggsave(file.path(out_charts, "05_collisions_by_hour.png"), p5, width = 9, height = 5, dpi = 150)


p6 <- collisions %>%
  count(month) %>%
  ggplot(aes(x = month, y = n, group = 1)) +
  geom_line(color = "#2563eb", linewidth = 1) +
  geom_point(color = "#2563eb") +
  labs(title = "Monthly Collision Trend, West Midlands (2023-2025)", x = NULL, y = "Number of collisions") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1, size = 7))
ggsave(file.path(out_charts, "06_monthly_trend.png"), p6, width = 11, height = 5, dpi = 150)


p7 <- collisions %>%
  filter(speed_limit > 0) %>%
  count(speed_limit, severity_label) %>%
  ggplot(aes(x = factor(speed_limit), y = n, fill = severity_label)) +
  geom_col(position = "fill") +
  scale_y_continuous(labels = percent) +
  scale_fill_manual(values = c("Fatal" = "#b91c1c", "Serious" = "#f59e0b", "Slight" = "#2563eb")) +
  labs(title = "Collision Severity by Speed Limit", x = "Speed limit (mph)", y = "Proportion", fill = "Severity")
ggsave(file.path(out_charts, "07_severity_by_speedlimit.png"), p7, width = 8, height = 5, dpi = 150)


p8 <- collisions %>%
  count(urban_rural_label, severity_label) %>%
  ggplot(aes(x = urban_rural_label, y = n, fill = severity_label)) +
  geom_col(position = "fill") +
  scale_y_continuous(labels = percent) +
  scale_fill_manual(values = c("Fatal" = "#b91c1c", "Serious" = "#f59e0b", "Slight" = "#2563eb")) +
  labs(title = "Collision Severity: Urban vs Rural", x = NULL, y = "Proportion", fill = "Severity")
ggsave(file.path(out_charts, "08_severity_urban_rural.png"), p8, width = 7, height = 5, dpi = 150)

cat("CHI-SQUARE TESTS")

run_chisq <- function(var_name) {
  tbl <- table(collisions[[var_name]], collisions$severity_label)
  test <- suppressWarnings(chisq.test(tbl))
  cat("\n---", var_name, "vs severity ---\n")
  cat("Chi-squared =", round(test$statistic, 2), ", df =", test$parameter,
      ", p-value =", format.pval(test$p.value, digits = 4), "\n")
  cat("Significant (p < 0.05):", test$p.value < 0.05, "\n")
  invisible(test)
}

weather_test <- run_chisq("weather_label")
roadtype_test <- run_chisq("road_type_label")
light_test <- run_chisq("light_label")
urbanrural_test <- run_chisq("urban_rural_label")
speedlimit_test <- run_chisq("speed_limit")
day_test <- run_chisq("day_label")

cat("KEY SUMMARY STATS")
cat("Total collisions:", nrow(collisions), "\n")
cat("Fatal:", sum(collisions$severity_label == "Fatal"),
    sprintf("(%.2f%%)\n", 100*mean(collisions$severity_label == "Fatal")))
cat("Serious:", sum(collisions$severity_label == "Serious"),
    sprintf("(%.2f%%)\n", 100*mean(collisions$severity_label == "Serious")))
cat("Slight:", sum(collisions$severity_label == "Slight"),
    sprintf("(%.2f%%)\n", 100*mean(collisions$severity_label == "Slight")))

cat("Severity rate (Fatal+Serious %) by weather")
collisions %>%
  group_by(weather_label) %>%
  summarise(n = n(), fatal_serious_pct = round(100 * mean(severity_label %in% c("Fatal","Serious")), 1)) %>%
  arrange(desc(fatal_serious_pct)) %>%
  print(n = 20)

cat("Severity rate (Fatal+Serious %) by road type")
collisions %>%
  group_by(road_type_label) %>%
  summarise(n = n(), fatal_serious_pct = round(100 * mean(severity_label %in% c("Fatal","Serious")), 1)) %>%
  arrange(desc(fatal_serious_pct)) %>%
  print(n = 20)

cat("Severity rate (Fatal+Serious %) by light conditions")
collisions %>%
  group_by(light_label) %>%
  summarise(n = n(), fatal_serious_pct = round(100 * mean(severity_label %in% c("Fatal","Serious")), 1)) %>%
  arrange(desc(fatal_serious_pct)) %>%
  print(n = 20)

cat("Severity rate (Fatal+Serious %) by speed limit")
collisions %>%
  filter(speed_limit > 0) %>%
  group_by(speed_limit) %>%
  summarise(n = n(), fatal_serious_pct = round(100 * mean(severity_label %in% c("Fatal","Serious")), 1)) %>%
  arrange(desc(fatal_serious_pct)) %>%
  print(n = 20)

cat("Severity rate (Fatal+Serious %) urban vs rural")
collisions %>%
  group_by(urban_rural_label) %>%
  summarise(n = n(), fatal_serious_pct = round(100 * mean(severity_label %in% c("Fatal","Serious")), 1)) %>%
  print()

cat("Peak hours (top 5 by count)")
collisions %>%
  filter(!is.na(hour)) %>%
  count(hour, sort = TRUE) %>%
  head(5) %>%
  print()

cat("\nCharts saved to:", out_charts, "\n")


saveRDS(list(
  weather_test = weather_test, roadtype_test = roadtype_test, light_test = light_test,
  urbanrural_test = urbanrural_test, speedlimit_test = speedlimit_test, day_test = day_test
), "chisq_results.rds")

