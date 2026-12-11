# Member 3: EDA & Visualizations (PUSL2076)
# Using train_data.rds only so our visual patterns line up with modelling

library(ggplot2)
library(dplyr)
library(scales)

stopifnot(file.exists("train_data.rds"))
train_data <- readRDS("train_data.rds")

cat("Rows:", nrow(train_data), "| Columns:", ncol(train_data), "\n")
cat("Overall cancellation rate:",
    percent(mean(train_data$is_canceled, na.rm = TRUE), accuracy = 0.1), "\n")

train_data <- train_data %>%
  mutate(
    cancel_label = factor(
      is_canceled,
      levels = c(0, 1),
      labels = c("Not Canceled", "Canceled")
    )
  )

dir.create("plots", showWarnings = FALSE)

eda_theme <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 13.5, color = "#1F2937"),
    plot.subtitle = element_text(size = 10.5, color = "#4B5563", margin = margin(b = 8)),
    plot.caption = element_text(size = 8.5, color = "#6B7280", hjust = 0, margin = margin(t = 8)),
    axis.title = element_text(face = "bold", size = 10.5, color = "#374151"),
    legend.position = "top",
    panel.grid.minor = element_blank()
  )

# 1. Hotel type: cancellation rate & average estimated revenue
by_hotel <- train_data %>%
  group_by(hotel) %>%
  summarise(
    bookings = n(),
    cancel_rate = mean(is_canceled, na.rm = TRUE),
    avg_revenue = mean(estimated_revenue, na.rm = TRUE),
    .groups = "drop"
  )
print(by_hotel)

fig1 <- ggplot(by_hotel, aes(x = reorder(hotel, -cancel_rate), y = cancel_rate, fill = hotel)) +
  geom_col(width = 0.5, show.legend = FALSE) +
  geom_text(
    aes(label = sprintf("%s\n(Avg rev: %s)",
                        percent(cancel_rate, accuracy = 0.1),
                        comma(round(avg_revenue, 0)))),
    vjust = -0.35, size = 3.5, fontface = "bold", color = "#111827"
  ) +
  scale_y_continuous(labels = percent_format(accuracy = 1), expand = expansion(mult = c(0, 0.22))) +
  scale_fill_manual(values = c("City Hotel" = "#2B6CB0", "Resort Hotel" = "#2F855A")) +
  labs(
    title = "Cancellation Rate and Average Revenue by Hotel Type",
    subtitle = "Comparison across hotel types in the training set (n = 95,366)",
    x = "Hotel Type",
    y = "Cancellation Rate",
    caption = "Source: train_data.rds | Member 3 EDA"
  ) +
  eda_theme

ggsave("plots/01_cancellation_rate_by_hotel.png", fig1, width = 8, height = 5.2, dpi = 300)

# 2. Lead time vs. cancellation status
lead_p95 <- as.numeric(quantile(train_data$lead_time, 0.95, na.rm = TRUE))

lead_summary <- train_data %>%
  group_by(cancel_label) %>%
  summarise(
    median_days = median(lead_time, na.rm = TRUE),
    mean_days = round(mean(lead_time, na.rm = TRUE), 1),
    .groups = "drop"
  )
print(lead_summary)

fig2 <- ggplot(train_data, aes(x = cancel_label, y = lead_time, fill = cancel_label)) +
  geom_boxplot(outlier.alpha = 0.1, outlier.size = 1.2, width = 0.48, show.legend = FALSE) +
  coord_cartesian(ylim = c(0, lead_p95)) +
  scale_fill_manual(values = c("Not Canceled" = "#68D391", "Canceled" = "#FC8181")) +
  labs(
    title = "Lead Time by Cancellation Status",
    subtitle = sprintf("Days booked in advance (capped at 95th percentile: %s days)",
                       comma(round(lead_p95, 0))),
    x = "Booking Status",
    y = "Lead Time (Days)",
    caption = "Source: train_data.rds | Member 3 EDA"
  ) +
  eda_theme

ggsave("plots/02_lead_time_by_cancellation.png", fig2, width = 8, height = 5.2, dpi = 300)

# 3. Monthly seasonality: booking volume and cancellation rate
months_in_order <- c(
  "January", "February", "March", "April", "May", "June",
  "July", "August", "September", "October", "November", "December"
)

monthly_df <- train_data %>%
  mutate(month = factor(arrival_date_month, levels = months_in_order)) %>%
  filter(!is.na(month)) %>%
  group_by(month) %>%
  summarise(
    bookings = n(),
    cancel_rate = mean(is_canceled, na.rm = TRUE),
    .groups = "drop"
  )
print(monthly_df)

ratio_m3 <- max(monthly_df$bookings, na.rm = TRUE) / max(monthly_df$cancel_rate, na.rm = TRUE)

fig3 <- ggplot(monthly_df, aes(x = month)) +
  geom_col(aes(y = bookings), fill = "#90CDF4", color = "#2B6CB0", width = 0.65) +
  geom_line(aes(y = cancel_rate * ratio_m3, group = 1), color = "#C53030", linewidth = 1.2) +
  geom_point(aes(y = cancel_rate * ratio_m3), color = "#C53030", size = 2.5) +
  scale_y_continuous(
    name = "Bookings",
    labels = comma,
    sec.axis = sec_axis(~ . / ratio_m3, name = "Cancellation Rate", labels = percent_format(accuracy = 1))
  ) +
  labs(
    title = "Monthly Booking Volume and Cancellation Rate",
    subtitle = "Seasonal booking counts (bars) alongside cancellation rate (red line)",
    x = "Arrival Month",
    caption = "Source: train_data.rds | Member 3 EDA"
  ) +
  eda_theme +
  theme(
    axis.text.x = element_text(angle = 35, hjust = 1),
    axis.title.y.right = element_text(color = "#C53030", face = "bold")
  )

ggsave("plots/03_monthly_bookings_and_cancellations.png", fig3, width = 9.5, height = 5.4, dpi = 300)

# 4. Estimated revenue across top 6 market segments
top6_segments <- train_data %>%
  count(market_segment, sort = TRUE) %>%
  slice_head(n = 6) %>%
  pull(market_segment)

seg_df <- train_data %>%
  filter(market_segment %in% top6_segments) %>%
  group_by(market_segment, cancel_label) %>%
  summarise(
    avg_est_rev = mean(estimated_revenue, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )
print(seg_df)

fig4 <- ggplot(seg_df, aes(x = reorder(market_segment, -avg_est_rev), y = avg_est_rev, fill = cancel_label)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.65) +
  scale_y_continuous(labels = comma) +
  scale_fill_manual(values = c("Not Canceled" = "#3182CE", "Canceled" = "#DD6B20")) +
  labs(
    title = "Average Estimated Revenue by Top Market Segments",
    subtitle = "Comparing canceled vs. non-canceled bookings across the 6 largest segments",
    x = "Market Segment",
    y = "Mean Estimated Revenue",
    fill = "Status",
    caption = "Source: train_data.rds | Member 3 EDA"
  ) +
  eda_theme +
  theme(axis.text.x = element_text(angle = 25, hjust = 1))

ggsave("plots/04_revenue_by_segment_and_status.png", fig4, width = 9, height = 5.4, dpi = 300)

# 5. Special requests vs. cancellation rate
req_df <- train_data %>%
  mutate(req_bucket = factor(pmin(total_of_special_requests, 3),
                             levels = c(0, 1, 2, 3),
                             labels = c("0", "1", "2", "3+"))) %>%
  group_by(req_bucket) %>%
  summarise(
    bookings = n(),
    cancel_rate = mean(is_canceled, na.rm = TRUE),
    .groups = "drop"
  )
print(req_df)

fig5 <- ggplot(req_df, aes(x = req_bucket, y = cancel_rate)) +
  geom_col(fill = "#38B2AC", width = 0.5) +
  geom_text(
    aes(label = sprintf("%s\n(n = %s)", percent(cancel_rate, accuracy = 0.1), comma(bookings))),
    vjust = -0.35, size = 3.5, fontface = "bold", color = "#111827"
  ) +
  scale_y_continuous(labels = percent_format(accuracy = 1), expand = expansion(mult = c(0, 0.22))) +
  labs(
    title = "Cancellation Rate by Special Requests",
    subtitle = "How guest special requests relate to booking cancellations",
    x = "Special Requests",
    y = "Cancellation Rate",
    caption = "Source: train_data.rds | Member 3 EDA"
  ) +
  eda_theme

ggsave("plots/05_cancellation_by_special_requests.png", fig5, width = 8, height = 5.2, dpi = 300)

cat("Saved all 5 plots to plots/\n")
