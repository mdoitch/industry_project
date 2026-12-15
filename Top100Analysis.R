library(tidyverse); library(readxl); library(janitor)

# Members: just read and clean the names
members <- read_excel("~/Library/Mobile Documents/com~apple~CloudDocs/members.xlsx") |>
  clean_names()

# Orders: this is where the date / customer steps belong
orders <- read_excel("~/Wine_Analysis_before_collapse.xlsx", sheet = "Orders") |>
  clean_names() |>
  mutate(order_date = as_date(order_date),
         customer_number = as.numeric(customer_id)) |>
  filter(!is.na(customer_number), !is.na(order_date))

names(orders)   # check: order_date, customer_id, wine_revenue
# 2. Release dates: every Jan 30 and Jul 30, mid-2021 to mid-2026
windows <- sort(c(as_date(paste0(2022:2026, "-01-30")),
                  as_date(paste0(2021:2026, "-07-30"))))

# 3. Top 100 by wine spend in the 12 months before each release date
top100 <- map_dfr(windows, function(end) {
  orders |>
    filter(order_date > end - 365, order_date <= end) |>
    group_by(customer_number) |>
    summarise(spend_12mo = sum(wine_revenue, na.rm = TRUE), .groups = "drop") |>
    slice_max(spend_12mo, n = 100, with_ties = FALSE) |>
    mutate(window_end = end, rank = row_number())
})

count(top100, window_end)   # should be 100 per date, 11 dates

# 4. Share of each list that wasn't on the list a year earlier (Oliver: ~0.25-0.30)
turnover <- map_dfr(windows[windows >= min(windows) + years(1)], function(end) {
  now  <- top100 |> filter(window_end == end) |> pull(customer_number)
  prev <- top100 |> filter(window_end == end - years(1)) |> pull(customer_number)
  tibble(window_end = end, share_new = mean(!now %in% prev))
})
turnover

# 5. Add our scores and save
top100 |>
  left_join(members |> select(customer_number, score, profile_score, lifetime_score, left),
            by = "customer_number") |>
  write_csv("~/Downloads/top100_lists_with_scores.csv")

latest_ids <- top100 |> filter(window_end == "2026-07-30") |> pull(customer_number)

rising_stars <- members |>
  filter(!customer_number %in% latest_ids,
         score >= 90,
         true_status == "Active",
         days_since_last_order <= 180) |>
  mutate(momentum = wine_spend_12m / annual_wine_spend,
         gap_to_top100 = 3786 - wine_spend_12m) |>
  filter(momentum >= 1) |>
  arrange(desc(momentum), desc(score))

library(tidyverse)
library(readxl)
library(writexl)

members <- read_excel("~/Library/Mobile Documents/com~apple~CloudDocs/members.xlsx")

top505_profile <- members |>
  filter(left == 0) |>                                   # current members only
  arrange(desc(profile_score), desc(score), desc(lifetime_score)) |>
  slice_head(n = 505) |>
  mutate(profile_rank = row_number()) |>
  relocate(profile_rank, customer_number, first_name, last_name,
           club, state, profile_score, score, lifetime_score)

# Quick checks
nrow(top505_profile)            # 505
min(top505_profile$profile_score)  # cutoff score

# Save to Excel
write_xlsx(top505_profile, "~/Downloads/top505_profile_score.xlsx")




library(tidyverse)
library(readxl)
library(scales)

# ---- 1. Load the three files ----
members <- read_excel("~/Library/Mobile Documents/com~apple~CloudDocs/members.xlsx")
top505  <- read_excel("~/Downloads/top505_profile_score.xlsx")
law     <- read_excel("~/Downloads/Top_100_Law.xlsx")

# ---- 2. Label each current member: Both / Only ours / Only Law's / Neither ----
groups <- members |>
  filter(left == 0) |>
  mutate(group = case_when(
    customer_number %in% top505$customer_number &
      customer_number %in% law$customer_number ~ "Both",
    customer_number %in% top505$customer_number ~ "Only ours",
    customer_number %in% law$customer_number    ~ "Only Law's",
    TRUE                                        ~ "Neither"
  ))

count(groups, group)   # Both 218, Only ours 287, Only Law's 287

two <- groups |> filter(group %in% c("Only ours", "Only Law's"))

# ---- 3. Engagement table ----
eng_table <- two |>
  group_by(group) |>
  summarise(
    `Tastings`                         = median(tastings, na.rm = TRUE),
    `Events`                           = median(events, na.rm = TRUE),
    `Engagement per year`              = median(engagement_per_year, na.rm = TRUE),
    `Pick up wine in person`           = mean(coalesce(pickup == "Y", FALSE)),
    `Never attended a tasting or event` = mean(coalesce(tastings, 0) + coalesce(events, 0) == 0)
  ) |>
  pivot_longer(-group, names_to = "Median", values_to = "value") |>
  mutate(value = if_else(str_detect(Median, "Pick up|Never"),
                         percent(value, accuracy = 1),
                         as.character(round(value, 1)))) |>
  pivot_wider(names_from = group, values_from = value) |>
  select(Median, `Only ours`, `Only Law's`)

eng_table

# ---- 4. Chart: median percentile on each score component ----
comp <- two |>
  group_by(group) |>
  summarise(
    Engagement        = median(p_engagement, na.rm = TRUE) * 100,
    `Order frequency` = median(p_frequency,  na.rm = TRUE) * 100,
    Spend             = median(p_spend,      na.rm = TRUE) * 100,
    Recency           = median(p_recency,    na.rm = TRUE) * 100,
    Tenure            = median(p_tenure,     na.rm = TRUE) * 100
  ) |>
  pivot_longer(-group, names_to = "component", values_to = "pct") |>
  mutate(
    component = factor(component, levels = rev(c("Engagement", "Order frequency",
                                                 "Spend", "Recency", "Tenure"))),
    group = factor(group, levels = c("Only Law's", "Only ours"))
  )

ggplot(comp, aes(x = pct, y = component, fill = group)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_text(aes(label = round(pct)),
            position = position_dodge(width = 0.8), hjust = -0.2, size = 3.5) +
  scale_fill_manual(values = c("Only ours" = "#2F6FDB", "Only Law's" = "grey70"),
                    breaks = c("Only ours", "Only Law's"),
                    labels = c("Only ours (287 members)", "Only Law's (287 members)")) +
  scale_x_continuous(limits = c(0, 105), expand = c(0, 0)) +
  labs(title = "Engagement is the biggest gap: 96th vs 55th percentile",
       subtitle = "Median percentile among all members, by score component",
       x = NULL, y = NULL, fill = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", legend.justification = "left",
        panel.grid = element_blank(), axis.text.x = element_blank(),
        plot.title = element_text(face = "bold"),
        plot.title.position = "plot")

ggsave("~/Downloads/component_gap.png", width = 8, height = 5, dpi = 300)

# ---- 5. Order frequency, tenure and location (sections 3–5) ----
two |>
  group_by(group) |>
  summarise(
    pct_2_or_fewer_orders = mean(orders_per_year <= 2.2, na.rm = TRUE),
    orders_per_year       = median(orders_per_year, na.rm = TRUE),
    spend_per_order       = median(total_wine_spend / number_orders, na.rm = TRUE),
    annual_wine_spend     = median(annual_wine_spend, na.rm = TRUE)
  )

# Out-of-state members only: is the engagement gap just distance?
two |>
  filter(state != "CA") |>
  group_by(group) |>
  summarise(n = n(),
            tastings        = median(tastings, na.rm = TRUE),
            orders_per_year = median(orders_per_year, na.rm = TRUE))

# ---- 6. Coasting A2 members (the "What this means" section) ----
two |>
  filter(group == "Only Law's") |>
  summarise(profile_under_70 = sum(profile_score < 70),
            zero_12mo_spend  = sum(wine_spend_12m == 0))



library(tidyverse)
library(scales)

# ---- 1. Compute the numbers (new names, so nothing overwrites a column) ----
buy <- two |>
  group_by(group) |>
  summarise(
    share_low_orders = mean(orders_per_year <= 2.2, na.rm = TRUE),
    med_orders       = median(orders_per_year, na.rm = TRUE),
    med_per_order    = median(total_wine_spend / number_orders, na.rm = TRUE),
    med_annual       = median(annual_wine_spend, na.rm = TRUE)
  )

ours <- buy |> filter(group == "Only ours")
law  <- buy |> filter(group == "Only Law's")

# ---- 2. Build the presentation table ----
buying_table <- tibble(
  Measure = c("Orders per year",
              "Spend per order",
              "Annual wine spend",
              "Order 2.2 times a year or less"),
  `Our picks` = c(number(ours$med_orders, accuracy = 0.1),
                  dollar(ours$med_per_order, accuracy = 1),
                  dollar(ours$med_annual, accuracy = 1),
                  percent(ours$share_low_orders, accuracy = 1)),
  `Your other A2 members` = c(number(law$med_orders, accuracy = 0.1),
                              dollar(law$med_per_order, accuracy = 1),
                              dollar(law$med_annual, accuracy = 1),
                              percent(law$share_low_orders, accuracy = 1)),
  `What it means` = c(
    "Our picks order about four times a year. Your A2 members order about twice, which is roughly just the two club shipments.",
    "A2 orders are bigger, because they're mostly the large club shipments.",
    "Over a full year, the two groups end up spending about the same.",
    "Nearly half of these A2 members buy only what the club sends them."
  )
)

buying_table
# install.packages("gt")   # first time only
install.packages("gt")
library(gt)

buying_table |>
  gt() |>
  tab_header(title = "How each group buys",
             subtitle = "Median member in each group of 287") |>
  cols_width(Measure ~ px(200), `What it means` ~ px(420)) |>
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_body(columns = Measure)) |>
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels())

