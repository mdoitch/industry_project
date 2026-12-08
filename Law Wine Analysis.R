library(tidyverse)   # loads dplyr, readr, ggplot2, lubridate, etc.
library(readxl)      # for Excel files
library(janitor)     # for clean_names()




# ---------- 1. Load ----------
members <- members |> clean_names()

# ---------- 2. Fix column types ----------
members <- members |>
  rename(any_of(c(first_join_date = "first_join_date2"))) |>
  mutate(
    across(where(is.POSIXct), as_date),                    # date-times -> dates
    birth_date = if (is.character(birth_date)) mdy(birth_date) else as_date(birth_date),
    total_customer_value = if (is.character(total_customer_value))
      parse_number(total_customer_value) else total_customer_value,
    status = str_to_title(status)
  )

# ---------- 3. Excel blanks -> NA ----------
members <- members |>
  mutate(
    across(where(is.Date), ~ if_else(year(.x) < 1950, NA, .x)), # 1899/1900 dates -> NA
    last_cancel_reason = na_if(last_cancel_reason, "0")
  )

# ---------- 4. New columns: allocation, tenure, annual spend ----------
members <- members |>
  mutate(
    allocation = str_detect(club, regex("allocation", ignore_case = TRUE)),
    
    # Start = first purchase or join date, whichever came first
    start_date = pmin(first_order, first_join_date, na.rm = TRUE),
    # End = cancel date if they left, otherwise end of data
    end_date   = if_else(left == 1 & !is.na(last_cancel_date),
                         last_cancel_date, as_date("2026-07-31")),
    
    customer_years = pmax(1, coalesce(as.numeric(end_date - start_date) / 365, 1)),
    annual_spend_as_customer = total_wine_spend / customer_years
  ) |>
  select(-any_of(c("member_years", "annual_spend_while_member")))

# ---------- 4b. Resolve "Likely Cancelled" (per client) ----------
members <- members |>
  mutate(
    moved_to_allocation = true_status == "Likely Cancelled" &
      str_detect(club, regex("allocation|grandfathered", ignore_case = TRUE)),
    true_status = case_when(
      moved_to_allocation               ~ "Moved to Allocation",
      true_status == "Likely Cancelled" ~ "Cancelled",
      TRUE                              ~ true_status
    ),
    left             = if_else(true_status == "Moved to Allocation", 0, left),
    currently_member = if_else(true_status == "Cancelled", "N", currently_member),
    
    # Recompute, since end dates changed for the 20
    end_date       = if_else(left == 1 & !is.na(last_cancel_date),
                             last_cancel_date, as_date("2026-07-31")),
    customer_years = pmax(1, coalesce(as.numeric(end_date - start_date) / 365, 1)),
    annual_spend_as_customer = total_wine_spend / customer_years
  )


# ---------- 5. Recalculate scores ----------
members <- members |>
  mutate(
    p_annual_customer = percent_rank(annual_spend_as_customer),
    p_customer_years  = percent_rank(customer_years),
    profile_score  = round(100 * (0.50 * p_annual_customer +
                                    0.25 * p_frequency +
                                    0.25 * p_engagement)),
    lifetime_score = round(100 * (0.50 * p_total_spend +
                                    0.30 * p_customer_years +
                                    0.20 * p_frequency))
  ) |>
  select(-any_of(c("p_annual_member", "p_member_years")))

# ---------- 6. Checks ----------
summary(members$customer_years)          # max should be ~13
min(members$start_date, na.rm = TRUE)    # should be 2013
count(members, true_status)              # Active 5678, Cancelled 3871, ...
count(members, allocation)

members |>                               # spot-check known members
  filter(customer_number %in% c(1003, 1004, 1018)) |>
  select(customer_number, start_date, end_date, customer_years,
         annual_spend_as_customer, profile_score, lifetime_score)


write_rds(members, "~/Downloads/members_clean.rds")



Pickup vs Shipping 
scores <- members |>
  filter(pickup %in% c("Y", "N")) |>
  mutate(delivery = if_else(pickup == "Y", "Pickup", "Shipped")) |>
  select(delivery, `Lifetime score` = lifetime_score,
         `Profile score` = profile_score, `Current score` = score) |>
  pivot_longer(-delivery, names_to = "score_type", values_to = "value") |>
  mutate(score_type = factor(score_type,
                             levels = c("Lifetime score", "Profile score", "Current score")))

# ---- 3. Summary table: who scores higher? ----
summary_tbl <- scores |>
  group_by(score_type, delivery) |>
  summarise(n = n(), mean = mean(value), median = median(value), .groups = "drop")
print(summary_tbl)

tests <- scores |>
  group_by(score_type) |>
  summarise(
    pickup_mean  = mean(value[delivery == "Pickup"]),
    shipped_mean = mean(value[delivery == "Shipped"]),
    diff         = pickup_mean - shipped_mean,
    p_value      = wilcox.test(value ~ delivery)$p.value,
    .groups = "drop"
  )
print(tests)

# ---- 4. Graph ----
means <- scores |>
  group_by(score_type, delivery) |>
  summarise(mean = mean(value), .groups = "drop")

cols <- c(Pickup = "#2a6f97", Shipped = "#e07a2f")

p <- ggplot(scores, aes(x = delivery, y = value, fill = delivery)) +
  geom_violin(alpha = 0.35, colour = NA, width = 0.9) +
  geom_boxplot(width = 0.14, outlier.shape = NA, colour = "grey25",
               fill = "white", linewidth = 0.4) +
  geom_point(data = means, aes(y = mean), shape = 23, size = 3.6,
             fill = "white", colour = "black", stroke = 1) +
  geom_text(data = means, aes(y = mean, label = sprintf("%.1f", mean)),
            hjust = -0.55, size = 3.8, fontface = "bold") +
  facet_wrap(~ score_type) +
  scale_fill_manual(values = cols) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(title = "Pickup members score higher than shipped members on all three scores",
       subtitle = "Violin = full distribution, box = median and quartiles, diamond = mean (labelled). Active and on-hold members only.",
       x = NULL, y = "Score (0 to 100)") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none",
        plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "grey35", size = 10),
        strip.text = element_text(face = "bold", size = 13),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank())

print(p)
ggsave("pickup_vs_shipped_scores.png", p, width = 10, height = 5.5, dpi = 300)


#Next Plot

means <- scores |>
  group_by(score_type, delivery) |>
  summarise(mean = mean(value), .groups = "drop")

cols <- c(Pickup = "#B5364A", Shipped = "#F0B07C")

p <- ggplot(scores, aes(x = delivery, y = value, fill = delivery)) +
  geom_boxplot(width = 0.6, colour = "grey20", linewidth = 0.6,
               median.linewidth = 1.2,
               outlier.shape = 16, outlier.size = 1.2,
               outlier.colour = "grey40") +
  geom_point(data = means, aes(y = mean),
             shape = 18, size = 4.5, colour = "black") +
  geom_text(data = means, aes(y = mean, label = sprintf("%.0f", mean)),
            hjust = -1.6, size = 4, fontface = "bold") +
  facet_wrap(~ score_type) +
  scale_fill_manual(values = cols) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25)) +
  labs(title = "Pickup members score higher than shipped members on all three scores",
       subtitle = "Box = median and quartiles | Diamond and number = mean. Active and on-hold members only.",
       x = NULL, y = "Score") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none",
        plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "grey20", size = 10),
        strip.text = element_text(face = "bold", size = 13),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank())

print(p)
ggsave("pickup_vs_shipped_boxplot.png", p, width = 10, height = 5.5, dpi = 300)



means <- scores |>
  group_by(score_type, delivery) |>
  summarise(mean = mean(value), .groups = "drop")

cols <- c(Pickup = "#B5364A", Shipped = "#F0B07C")

p <- ggplot(scores, aes(x = delivery, y = value, fill = delivery)) +
  geom_boxplot(width = 0.6, colour = "grey20", linewidth = 0.6,
               median.linewidth = 1.2,
               outlier.shape = 16, outlier.size = 1.2,
               outlier.colour = "grey40") +
  geom_point(data = means, aes(y = mean),
             shape = 18, size = 4.5, colour = "black") +
  geom_text(data = means, aes(y = mean, label = sprintf("%.0f", mean)),
            hjust = -1.6, size = 4, fontface = "bold") +
  facet_wrap(~ score_type) +
  scale_fill_manual(values = cols) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25)) +
  labs(title = "Pickup members score higher on all three scores",
       subtitle = "Box = median and quartiles | Diamond and number = mean\nActive and on-hold members only",
       x = NULL, y = "Score") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none",
        plot.title.position = "plot",
        plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(colour = "grey20", size = 10),
        strip.text = element_text(face = "bold", size = 13),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank())

print(p)
ggsave("pickup_vs_shipped_boxplot.png", p, width = 10, height = 5.5, dpi = 300, bg = "white")

#Create new sheet/ Total spend ordered
library(writexl)

# Create a table with spending and existing scores
dollar_spend <- members |>
  select(
    customer_number,
    first_name,
    last_name,
    club,
    true_status,
    total_wine_spend,
    wine_spend_12m,
    annual_spend_as_customer,
    score,
    lifetime_score,
    profile_score
  ) |>
  arrange(desc(total_wine_spend))

# Save it as an Excel file in your Downloads folder
write_xlsx(
  list("Dollar Spend" = dollar_spend),
  path = "~/Downloads/dollar_spend.xlsx"
)

#Create new sheet annual speend and 12 m spend
library(dplyr)
library(writexl)

# Rank customers by wine spending in the last 12 months
spend_12_month <- members |>
  select(
    customer_number,
    first_name,
    last_name,
    club,
    true_status,
    wine_spend_12m
  ) |>
  arrange(desc(wine_spend_12m))

# Rank customers by average annual spending as a customer
annual_spend <- members |>
  select(
    customer_number,
    first_name,
    last_name,
    club,
    true_status,
    annual_spend_as_customer
  ) |>
  arrange(desc(annual_spend_as_customer))

# Save both tables as separate sheets in one Excel file
write_xlsx(
  list(
    "12 Month Spend" = spend_12_month,
    "Annual Spend" = annual_spend
  ),
  path = "~/Downloads/wine_spend_rankings.xlsx"
)

#creating first score and spend

library(dplyr)
library(tidyr)
library(writexl)

score_spend_summary <- members |>
  # Focus on current members
  filter(true_status %in% c("Active", "On Hold")) |>
  
  # Put the three scores into one column for comparison
  select(
    customer_number,
    wine_spend_12m,
    `Current score` = score,
    `Lifetime score` = lifetime_score,
    `Profile score` = profile_score
  ) |>
  pivot_longer(
    cols = c(`Current score`, `Lifetime score`, `Profile score`),
    names_to = "score_type",
    values_to = "score_value"
  ) |>
  filter(!is.na(score_value)) |>
  mutate(
    score_range = case_when(
      score_value < 40 ~ "Below 40",
      score_value < 60 ~ "40–59",
      score_value < 80 ~ "60–79",
      score_value <= 100 ~ "80+",
      TRUE ~ NA_character_
    ),
    score_range = factor(
      score_range,
      levels = c("Below 40", "40–59", "60–79", "80+")
    )
  ) |>
  filter(!is.na(score_range)) |>
  group_by(score_type, score_range) |>
  summarise(
    members = n(),
    members_with_spend_data = sum(!is.na(wine_spend_12m)),
    average_12_month_spend = if (all(is.na(wine_spend_12m))) {
      NA_real_
    } else {
      round(mean(wine_spend_12m, na.rm = TRUE), 2)
    },
    median_12_month_spend = if (all(is.na(wine_spend_12m))) {
      NA_real_
    } else {
      round(median(wine_spend_12m, na.rm = TRUE), 2)
    },
    .groups = "drop"
  ) |>
  arrange(score_type, score_range)

# Open the table in RStudio
View(score_spend_summary)

# Save it to Downloads
write_xlsx(
  list("Score and Spend" = score_spend_summary),
  path = "~/Downloads/score_and_spend_summary.xlsx"
)


#Next one
library(dplyr)
library(tidyr)
library(writexl)

score_dollar_values <- members |>
  select(
    wine_spend_12m,
    `Current Score` = score,
    `Lifetime Score` = lifetime_score,
    `Profile Score` = profile_score
  ) |>
  pivot_longer(
    cols = c(`Current Score`, `Lifetime Score`, `Profile Score`),
    names_to = "score_type",
    values_to = "score"
  ) |>
  filter(!is.na(score), !is.na(wine_spend_12m)) |>
  mutate(
    score_range = case_when(
      score < 40 ~ "Below 40",
      score < 60 ~ "40–59",
      score < 80 ~ "60–79",
      score <= 100 ~ "80+",
      TRUE ~ NA_character_
    ),
    score_range = factor(
      score_range,
      levels = c("Below 40", "40–59", "60–79", "80+")
    )
  ) |>
  filter(!is.na(score_range)) |>
  group_by(score_type, score_range) |>
  summarise(
    number_of_members = n(),
    dollar_value = round(mean(wine_spend_12m), 2),
    .groups = "drop"
  ) |>
  arrange(score_type, score_range)

# View in RStudio
View(score_dollar_values)

# Save to your Downloads folder
write_xlsx(
  list("Score Dollar Values" = score_dollar_values),
  path = "~/Downloads/score_dollar_values.xlsx"
)



