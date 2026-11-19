require(tidyverse)

trips <- read_csv("~/Downloads/bogota_synthetic_trips.csv")

# # Proportion to sample
# sample_prop <- 0.2

trips <- rename(trips, participant_id = person_id, trip_id = trip_seq, trip_mode = mode, trip_duration = duration_min, trip_distance = distance_km)

trips$participant_id <- as.integer(as.factor(with(trips, paste(participant_id, trip_id, sep = "_"))))

# Rename trips id
trips$trip_id <- as.integer(as.factor(with(trips, paste(participant_id, day, trip_id, sep = "_"))))

# Remove unused columns
trips <- trips |> dplyr::select(-c(day, day_type, tour_no, leg_type, tour_purpose))

trips <- trips |> 
  mutate(trip_mode = case_when(
    trip_mode  == "walk" ~ "pedestrian",
    trip_mode  == "pt" ~ "bus", 
    TRUE ~ trip_mode),
    sex = case_when(
      sex  == "female" ~ "Female",
      sex  == "male" ~ "Male", 
      TRUE ~ sex))

# u_age <- sampled_trips |>
#   distinct(participant_id, .keep_all = T) |> 
#   rowwise() |> 
#   mutate(random_age = ifelse(
#     grepl("\\+", age),
#     sample(70:100, 1),
#     sample(seq(
#       as.numeric(strsplit(age, "-")[[1]][1]),
#       as.numeric(strsplit(age, "-")[[1]][2])
#     ), 1)
#   )) |> 
#   ungroup() 
# 
# 
# sampled_trips <- sampled_trips |> 
#   left_join(u_age |> dplyr::select(participant_id, random_age)) |> 
#   dplyr::select(-age) |> 
#   rename(age = random_age)

# Function to add new rows
add_random_rows <- function(df, prop = 0.1) {
  # Calculate 10% of existing rows
  n_new <- ceiling(nrow(df) * prop)
  
  max_id <- max(df$participant_id)
  
  # Create new data frame with random values
  new_rows <- data.frame(
    participant_id = max_id+1:n_new,
    age = sample(0:100, n_new, replace = TRUE),
    sex = sample(c("Male", "Female"), n_new, replace = TRUE)
  )
  
  # Combine with original data frame
  plyr::rbind.fill(df, new_rows)
}

trips <- add_random_rows(trips)

write_csv(trips, "inst/extdata/local/bogota/trips_bogota.csv")
