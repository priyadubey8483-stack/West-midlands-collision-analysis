

library(dplyr)
library(readr)
library(purrr)

raw_dir <- "raw_data_in"
out_dir <- "processed"
dir.create(out_dir, showWarnings = FALSE)

years <- c(2023, 2024, 2025)


collision_files <- file.path(raw_dir, paste0("collision_", years, ".csv"))
collisions <- map_dfr(collision_files, ~ read_csv(.x, show_col_types = FALSE)) %>%
  filter(police_force == 20)

cat("West Midlands collisions:", nrow(collisions), "\n")


vehicle_files <- file.path(raw_dir, paste0("vehicle_", years, ".csv"))
vehicles <- map_dfr(vehicle_files, ~ read_csv(.x, show_col_types = FALSE)) %>%
  filter(collision_index %in% collisions$collision_index)

cat("West Midlands vehicle records:", nrow(vehicles), "\n")

# ---- Casualties ----
casualty_files <- file.path(raw_dir, paste0("casualty_", years, ".csv"))
casualties <- map_dfr(casualty_files, ~ read_csv(.x, show_col_types = FALSE)) %>%
  filter(collision_index %in% collisions$collision_index)

cat("West Midlands casualty records:", nrow(casualties), "\n")


severity_labels <- c("1" = "Fatal", "2" = "Serious", "3" = "Slight")
light_labels <- c("1" = "Daylight", "4" = "Darkness - lights lit", "5" = "Darkness - lights unlit",
                   "6" = "Darkness - no lighting", "7" = "Darkness - lighting unknown")
weather_labels <- c("1" = "Fine, no wind", "2" = "Raining, no wind", "3" = "Snowing, no wind",
                     "4" = "Fine + high winds", "5" = "Raining + high winds", "6" = "Snowing + high winds",
                     "7" = "Fog or mist", "8" = "Other", "9" = "Unknown")
road_surface_labels <- c("1" = "Dry", "2" = "Wet or damp", "3" = "Snow", "4" = "Frost or ice",
                           "5" = "Flood", "6" = "Oil or diesel", "7" = "Mud")
urban_rural_labels <- c("1" = "Urban", "2" = "Rural", "3" = "Unallocated")
road_type_labels <- c("1" = "Roundabout", "2" = "One way street", "3" = "Dual carriageway",
                        "6" = "Single carriageway", "7" = "Slip road", "9" = "Unknown", "12" = "One way street/Slip road")
day_labels <- c("1" = "Sunday", "2" = "Monday", "3" = "Tuesday", "4" = "Wednesday",
                 "5" = "Thursday", "6" = "Friday", "7" = "Saturday")

collisions_clean <- collisions %>%
  mutate(
    date = as.Date(date, format = "%d/%m/%Y"),
    month = format(date, "%Y-%m"),
    year = collision_year,
    severity_label = recode(as.character(collision_severity), !!!severity_labels),
    light_label = recode(as.character(light_conditions), !!!light_labels, .default = "Other/Unknown"),
    weather_label = recode(as.character(weather_conditions), !!!weather_labels, .default = "Other/Unknown"),
    road_surface_label = recode(as.character(road_surface_conditions), !!!road_surface_labels, .default = "Other/Unknown"),
    urban_rural_label = recode(as.character(urban_or_rural_area), !!!urban_rural_labels, .default = "Unknown"),
    road_type_label = recode(as.character(road_type), !!!road_type_labels, .default = "Other/Unknown"),
    day_label = recode(as.character(day_of_week), !!!day_labels, .default = "Unknown"),
    hour = as.integer(substr(time, 1, 2))
  ) %>%
  select(collision_index, year, date, month, day_label, time, hour,
         severity_label, number_of_vehicles, number_of_casualties,
         light_label, weather_label, road_surface_label, urban_rural_label,
         road_type_label, speed_limit, longitude, latitude, local_authority_district)

write_csv(collisions_clean, file.path(out_dir, "west_midlands_collisions_clean.csv"))
write_csv(vehicles, file.path(out_dir, "west_midlands_vehicles_clean.csv"))
write_csv(casualties, file.path(out_dir, "west_midlands_casualties_clean.csv"))


cat("\n--- Severity breakdown ---\n")
print(table(collisions_clean$severity_label))

cat("\n--- Year breakdown ---\n")
print(table(collisions_clean$year))

cat("\nSaved cleaned files to:", out_dir, "\n")
