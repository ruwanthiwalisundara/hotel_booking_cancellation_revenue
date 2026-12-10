library(readr)
library(dplyr)
library(ggplot2)
library(rsample)
library(DBI)
library(odbc)
<<<<<<< HEAD

csv_path <- "hotel_bookings.csv"
stopifnot(file.exists(csv_path))
bookings_raw <- read_csv(csv_path, show_col_types = FALSE)

glimpse(bookings_raw)
summary(bookings_raw)

=======
csv_path <- "C:/Users/ruwan/OneDrive/Desktop/hotel_booking_cancellation_revenue/hotel_booking_cancellation_revenue/hotel_bookings.csv"
stopifnot(file.exists(csv_path))
bookings_raw <- read_csv(csv_path, show_col_types = FALSE)

# Structure and summary statistics
glimpse(bookings_raw)
summary(bookings_raw)

# Cancellation rate and average ADR by hotel type
>>>>>>> 7ef6ab6c37015bc402c4f3c8b638a33b1f15705f
bookings_raw %>%
  group_by(hotel) %>%
  summarise(
    total_bookings = n(),
    cancel_rate = mean(is_canceled, na.rm = TRUE),
    avg_adr = mean(adr, na.rm = TRUE),
    .groups = "drop"
  )

<<<<<<< HEAD
colSums(is.na(bookings_raw))

=======
# Missing values per column
colSums(is.na(bookings_raw))
# Clean and engineer cancellation & revenue features
>>>>>>> 7ef6ab6c37015bc402c4f3c8b638a33b1f15705f
bookings_clean <- bookings_raw %>%
  mutate(
    children = if_else(is.na(children), 0, as.numeric(children)),
    country = if_else(is.na(country), "Unknown", country),
    total_nights = stays_in_weekend_nights + stays_in_week_nights,
    total_guests = adults + children + babies,
    estimated_revenue = if_else(is_canceled == 0, adr * total_nights, 0),
    is_canceled_factor = factor(is_canceled, levels = c(0, 1), labels = c("no", "yes"))
  ) %>%
  filter(total_guests > 0, adr >= 0, adr <= 5000)

<<<<<<< HEAD
=======
# Stratified 80/20 train-test split on cancellation status
>>>>>>> 7ef6ab6c37015bc402c4f3c8b638a33b1f15705f
set.seed(42)
booking_split <- initial_split(bookings_clean, prop = 0.80, strata = is_canceled)
train_data <- training(booking_split)
test_data <- testing(booking_split)

saveRDS(bookings_clean, "data_clean.rds")
saveRDS(train_data, "train_data.rds")
saveRDS(test_data, "test_data.rds")