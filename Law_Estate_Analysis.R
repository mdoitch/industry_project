library(tidyverse)   # loads dplyr, readr, ggplot2, lubridate, etc.
library(readxl)      # for Excel files
library(janitor)     # for clean_names()

path <- "~/Desktop/Wine_Analysis_before_collapse.xlsx"

# ---------- 1. Load ----------
members <- read_excel(path, sheet = "Members") |>
  clean_names()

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

# ---------- 7. Save clean version ----------
#write_rds(members, "~/Downloads/members_clean.rds")

## Demographic comparisons

# 1. Club type, membership type, and couple vs individual

library(tidyverse)
members <- read_rds("~/Downloads/members_clean.rds")

members <- members |>
  filter(!str_detect(club, regex("test club", ignore_case = TRUE))) |>   # drop test accounts
  mutate(
    club_type = case_when(
      str_detect(club, regex("black", ignore_case = TRUE))         ~ "Black Label",
      str_detect(club, regex("white", ignore_case = TRUE))         ~ "White Label",
      str_detect(club, regex("grandfathered", ignore_case = TRUE)) ~ "Grandfathered",
      TRUE ~ "Unknown"
    ),
    membership_type = case_when(
      str_detect(club, regex("waitlist", ignore_case = TRUE)) & club_type == "Black Label" ~ "Black Waitlist",
      str_detect(club, regex("waitlist", ignore_case = TRUE)) & club_type == "White Label" ~ "White Waitlist",
      allocation & club_type == "Black Label" ~ "Black Allocation",
      allocation & club_type == "White Label" ~ "White Allocation",
      club_type == "Black Label"   ~ "Black Club",
      club_type == "White Label"   ~ "White Club",
      club_type == "Grandfathered" ~ "Grandfathered",
      TRUE ~ "Unknown"
    ),
    couple = if_else(
      str_detect(first_name, regex(" and |&|/", ignore_case = TRUE)),
      "Couple", "Individual"
    )
  )

count(members, club_type)
count(members, membership_type)
count(members, couple)

#Comparison table

by_type <- members |>
  filter(membership_type != "Unknown", number_orders > 0) |>
  group_by(membership_type) |>
  summarise(
    n            = n(),
    current      = mean(score, na.rm = TRUE),
    profile      = mean(profile_score, na.rm = TRUE),
    lifetime     = mean(lifetime_score, na.rm = TRUE),
    annual_spend = median(annual_spend_as_customer, na.rm = TRUE),
    cancel_rate  = mean(left == 1, na.rm = TRUE)
  ) |>
  mutate(club = case_when(
    str_detect(membership_type, "Black") ~ "Black Label",
    str_detect(membership_type, "White") ~ "White Label",
    TRUE ~ "Grandfathered"
  ))

by_type

#Charts (annual spend by membership type, grouped by club)

library(scales)

#boxplot with only white label and black label
members |>
  filter(club_type %in% c("Black Label", "White Label"),
         number_orders > 0, annual_spend_as_customer > 0) |>
  ggplot(aes(x = annual_spend_as_customer, y = club_type, fill = club_type)) +
  geom_boxplot(width = 0.5, outlier.alpha = 0.15, outlier.size = 0.8) +
  scale_x_log10(labels = dollar, breaks = c(10, 100, 1000, 10000, 100000)) +
  scale_fill_manual(values = c("Black Label" = "#2B2B2B", "White Label" = "#C9B79C")) +
  labs(title = "Median Annual (Log) Wine Spend By Club Type",
       subtitle = "Black Label members spend about 2.6× more per year",
       x = NULL, y = NULL) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none", panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold"))

#boxplot for 7 membership types
library(scales)

plot_data <- members |>
  filter(membership_type != "Unknown",
         number_orders > 0, annual_spend_as_customer > 0) |>
  mutate(club = case_when(
    str_detect(membership_type, "Black") ~ "Black Label",
    str_detect(membership_type, "White") ~ "White Label",
    TRUE ~ "Grandfathered"),
    membership_type = fct_reorder(membership_type, annual_spend_as_customer, .fun = median))

ggplot(plot_data, aes(x = annual_spend_as_customer, y = membership_type, fill = club)) +
  geom_boxplot(width = 0.6, outlier.alpha = 0.15, outlier.size = 0.8) +
  scale_x_log10(labels = dollar, breaks = c(10, 100, 1000, 10000, 100000)) +
  scale_fill_manual(values = c("Black Label" = "#2B2B2B",
                               "White Label" = "#C9B79C",
                               "Grandfathered" = "#8C2F39")) +
  labs(title = "Annual wine spend per member (log scale)",
       x = NULL, y = NULL, fill = NULL) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top", panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        plot.title = element_text(face = "bold"))

#Takeaways: Black allocation members have the highest median annual wine spend and black club and grandfathered
#are quick to follow. White club is below black club. The spread of the white club is the largest because its members very a lot.
#Top spenders seem to be in the black club, has the most large outliers. 


#bar chart for cancel rate

cancel_data <- members |>
  filter(membership_type %in% c("Black Club", "White Club"), number_orders > 0) |>
  group_by(membership_type) |>
  summarise(n = n(), cancel_rate = mean(left == 1, na.rm = TRUE))

ggplot(cancel_data, aes(x = cancel_rate, y = fct_reorder(membership_type, cancel_rate),
                        fill = membership_type)) +
  geom_col(width = 0.55) +
  geom_text(aes(label = paste0(percent(cancel_rate, accuracy = 1), "  (n = ", comma(n), ")")),
            hjust = -0.08, size = 4) +
  scale_x_continuous(labels = percent, limits = c(0, 0.6), expand = c(0, 0)) +
  scale_fill_manual(values = c("Black Club" = "#2B2B2B", "White Club" = "#C9B79C")) +
  labs(title = "White Label members cancel more often, but not 2× as often",
       subtitle = "Share of club members who have cancelled",
       caption = "Allocation, waitlist and Grandfathered excluded",
       x = NULL, y = NULL) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none", panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(), plot.title = element_text(face = "bold"))


#Couple vs individual comparison

by_couple <- members |>
  filter(membership_type != "Unknown", number_orders > 0) |>
  group_by(couple) |>
  summarise(n = n(),
            current = mean(score, na.rm = TRUE),
            profile = mean(profile_score, na.rm = TRUE),
            lifetime = mean(lifetime_score, na.rm = TRUE),
            annual_spend = median(annual_spend_as_customer, na.rm = TRUE),
            cancel_rate = mean(left == 1, na.rm = TRUE))
by_couple

#split by label. If couples are more often black label, they'll look like big spenders because of their club
members |>
  filter(club_type %in% c("Black Label", "White Label"), number_orders > 0) |>
  group_by(club_type, couple) |>
  summarise(n = n(),
            annual_spend = median(annual_spend_as_customer, na.rm = TRUE),
            cancel_rate = mean(left == 1, na.rm = TRUE),
            .groups = "drop")

#boxplot

library(tidyverse); library(scales)

# bottom -> top (first level is drawn at the bottom)
type_order <- c("Black Allocation", "Grandfathered", "Black Club", "Black Waitlist",
                "White Allocation", "White Club", "White Waitlist")

type_long <- members |>
  filter(membership_type %in% type_order, number_orders > 0) |>
  mutate(club = case_when(str_detect(membership_type, "Black") ~ "Black Label",
                          str_detect(membership_type, "White") ~ "White Label",
                          TRUE ~ "Grandfathered"),
         membership_type = factor(membership_type, levels = type_order)) |>
  select(membership_type, club,
         `Current Score` = score, `Lifetime Score` = lifetime_score, `Profile Score` = profile_score) |>
  pivot_longer(c(`Current Score`, `Lifetime Score`, `Profile Score`),
               names_to = "score_type", values_to = "value") |>
  mutate(score_type = factor(score_type, levels = c("Current Score", "Lifetime Score", "Profile Score")))

# y-axis labels with n in parentheses
type_counts <- members |>
  filter(membership_type %in% type_order, number_orders > 0) |>
  count(membership_type)
type_labels <- setNames(paste0(type_counts$membership_type, " (", comma(type_counts$n), ")"),
                        type_counts$membership_type)

# ---------- Faceted horizontal boxplot ----------
p <- ggplot(type_long, aes(x = value, y = membership_type, fill = club)) +
  geom_hline(yintercept = 4.5, color = "black", linewidth = 0.5) +    # divider: White above, Black below
  geom_boxplot(width = 0.55, color = "grey30", linewidth = 0.45,
               outlier.shape = NA, show.legend = FALSE) +
  facet_wrap(~ score_type, nrow = 1) +
  scale_fill_manual(values = c(
    "White Label"   = "#FEB24C",
    "Grandfathered" = "#E31A1C",
    "Black Label"   = "#99000D"
  )) +
  scale_y_discrete(labels = type_labels) +
  scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 25)) +
  labs(
    title    = "Black Label and allocation members score highest",
    subtitle = "Member value scores (0–100) by membership type.",
    caption  = "Number of members in parentheses",
    x = NULL, y = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", size = 16),
        plot.title.position = "plot",
        plot.subtitle = element_text(color = "grey30", margin = margin(b = 12)),
        plot.caption = element_text(color = "grey45", size = 10, hjust = 0),
        plot.caption.position = "plot",
        strip.text = element_text(face = "bold", size = 12, hjust = 0),
        axis.text.y = element_text(size = 11, color = "grey20"),
        axis.text.x = element_text(size = 10, color = "grey40"),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line(color = "grey92"),
        panel.spacing = unit(2, "lines"),
        plot.margin = margin(15, 20, 10, 10))

p

#annual wine spend boxplot
library(tidyverse); library(scales)

# bottom -> top (same order as the score chart)
type_order <- c("Black Allocation", "Grandfathered", "Black Club", "Black Waitlist",
                "White Allocation", "White Club", "White Waitlist")

spend_data <- members |>
  filter(membership_type %in% type_order, number_orders > 0, annual_spend_as_customer > 0) |>
  mutate(club = case_when(str_detect(membership_type, "Black") ~ "Black Label",
                          str_detect(membership_type, "White") ~ "White Label",
                          TRUE ~ "Grandfathered"),
         membership_type = factor(membership_type, levels = type_order))

# y-axis labels with n in parentheses
spend_counts <- spend_data |> count(membership_type)
spend_labels <- setNames(paste0(spend_counts$membership_type, " (", comma(spend_counts$n), ")"),
                         spend_counts$membership_type)

# ---------- Horizontal boxplot ----------
p_spend <- ggplot(spend_data, aes(x = annual_spend_as_customer, y = membership_type, fill = club)) +
  geom_hline(yintercept = 4.5, color = "black", linewidth = 0.5) +    # divider: White above, Black below
  geom_boxplot(width = 0.55, color = "grey30", linewidth = 0.45,
               outlier.alpha = 0.15, outlier.size = 0.8, outlier.color = "grey50",
               show.legend = FALSE) +
  scale_fill_manual(values = c(
    "White Label"   = "#FEB24C",
    "Grandfathered" = "#E31A1C",
    "Black Label"   = "#99000D"
  )) +
  scale_y_discrete(labels = spend_labels) +
  scale_x_log10(labels = dollar, breaks = c(10, 100, 1000, 10000)) +
  labs(
    title    = "Black Label members spend 2 to 3 times more",
    subtitle = "Annual wine spend per member (log scale).",
    x = NULL, y = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", size = 16),
        plot.title.position = "plot",
        plot.subtitle = element_text(color = "grey30", margin = margin(b = 12)),
        plot.caption = element_text(color = "grey45", size = 10, hjust = 0),
        plot.caption.position = "plot",
        axis.text.y = element_text(size = 11, color = "grey20"),
        axis.text.x = element_text(size = 10, color = "grey40"),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line(color = "grey92"),
        plot.margin = margin(15, 20, 10, 10))

p_spend


###Post-Midterm------

breakdown <- members |>
  mutate(pts_annual_spend = 100 * 0.50 * p_annual_customer,
         pts_frequency    = 100 * 0.25 * p_frequency,
         pts_engagement   = 100 * 0.25 * p_engagement,
         lt_total_spend   = 100 * 0.50 * p_total_spend,
         lt_tenure        = 100 * 0.30 * p_customer_years,
         lt_frequency     = 100 * 0.20 * p_frequency)

# Example: compare two members side by side
breakdown |>
  filter(customer_number %in% c(1004, 7842)) |>
  select(customer_number, membership_type, profile_score,
         pts_annual_spend, pts_frequency, pts_engagement)

# Average breakdown by membership type
breakdown |>
  filter(membership_type != "Unknown", number_orders > 0) |>
  group_by(membership_type) |>
  summarise(across(c(profile_score, pts_annual_spend, pts_frequency, pts_engagement),
                   ~ round(mean(.x, na.rm = TRUE), 1)))




##Score in dollars

members |>
  filter(number_orders > 0) |>
  mutate(score_band = cut(score, breaks = c(0, 20, 40, 60, 80, 100),
                          include.lowest = TRUE,
                          labels = c("0–20", "21–40", "41–60", "61–80", "81–100"))) |>
  group_by(score_band) |>
  summarise(members = n(),
            median_annual_spend = median(annual_spend_as_customer, na.rm = TRUE),
            total_annual_value = sum(annual_spend_as_customer, na.rm = TRUE)) |>
  mutate(share_of_value = total_annual_value / sum(total_annual_value))







###Validation----


library(tidyverse); library(readxl); library(janitor); library(scales)

# ---------- 0. Load data ----------
members <- members |>
  mutate(club_type = case_when(
    str_detect(club, regex("black", ignore_case = TRUE)) ~ "Black Label",
    str_detect(club, regex("white", ignore_case = TRUE)) ~ "White Label",
    str_detect(club, regex("grandfathered", ignore_case = TRUE)) ~ "Grandfathered",
    TRUE ~ "Unknown"))

orders <- read_excel("~/Desktop/Wine Project/Wine_Analysis_before_collapse.xlsx", sheet = "Orders") |>
  clean_names() |>
  mutate(order_date = as_date(order_date),
         customer_number = as.numeric(customer_id)) |>
  filter(!is.na(customer_number), !is.na(order_date))

names(orders)   # check the spend column is called wine_revenue

# ---------- 1. Validation group: joined Jan 2014 - Jul 2019 ----------
cohort <- orders |>
  group_by(customer_number) |>
  summarise(first_order = min(order_date)) |>
  filter(first_order >= as_date("2014-01-01"), first_order <= as_date("2019-07-31"))|>
  semi_join(members, by = "customer_number")

nrow(cohort)

# ---------- 2. Score each member on their first k years ----------
score_first_years <- function(k) {
  orders |>
    inner_join(cohort, by = "customer_number") |>
    mutate(yrs_in = as.numeric(order_date - first_order) / 365.25) |>
    group_by(customer_number) |>
    summarise(spend_k  = sum(wine_revenue[yrs_in < k], na.rm = TRUE), #spend in the first year
              orders_k = sum(yrs_in < k), #orders in the first year
              next1    = sum(wine_revenue[yrs_in >= k & yrs_in < k + 1], na.rm = TRUE), #how much did they spend in the next 1 year? (year 2)
              next2    = sum(wine_revenue[yrs_in >= k & yrs_in < k + 2], na.rm = TRUE), #how much in the next 2 years? (year 2-3)
              next5    = sum(wine_revenue[yrs_in >= k & yrs_in < k + 5], na.rm = TRUE), #how much in the next 5 years (year 2-6)
              lifetime = sum(wine_revenue, na.rm = TRUE)) |>
    mutate(score_k = round(100 * ((2/3) * percent_rank(spend_k) + (1/3) * percent_rank(orders_k)))) |>
    left_join(members |> select(customer_number, club_type, left, customer_years),
              by = "customer_number")
}

y1 <- score_first_years(1) #k = 1 (in the first 1 year)

# ---------- 3. Did first-year scores line up with the future? ----------
y1 |>
  summarise(score_vs_next5  = cor(score_k, next5, method = "spearman"),
            score_vs_cancel = cor(score_k, left, method = "spearman", use = "complete.obs"))

#validate profile score: a version built from just a member's first year predicts their spending over the next 5 years

###IMPORTANT----
# A member's total value has two parts: how much they spend per year * how many years they stay
# Member A (spends 2k per year and cancels after 2 years is a short-term valuable member) 
# Member B (spends $800 per year and stays for 5 years is a valuable long-term member)
# Score vs spending = 0.58: the profile score is good at the first part, how much a member spends per year
#Score vs tenure = 0: the score knows nothing about the second part (how long they'll stay)

#RISK score: fills in the missing half


# “Our score tells Law Estate how much a member spends,  
# but not how long they’ll stay. Adding a risk score shows both, 
# so they can tell a big spender who’s about to leave from one who’ll be around for years.”

# ---------- 4. Expected dollars by score band ----------
band_labels <- c("0–20", "21–40", "41–60", "61–80", "81–100")

expected <- y1 |>
  mutate(band = cut(score_k, c(-1, 20, 40, 60, 80, 100), labels = band_labels)) |>
  group_by(band) |>
  summarise(members = n(),
            exp_1yr = mean(next1),
            exp_2yr = mean(next2),
            exp_5yr = mean(next5),
            cancel_rate = mean(left == 1, na.rm = TRUE),
            median_years = median(customer_years, na.rm = TRUE))
expected

#Findings:

#1. Higher first year scores mean more spending later, at every time horizon
#2. Top scores cancel less
#3. Low scorers catch up over time (low first-year scorers keep buying and grow while top scorers stay high but grow more slowly)
# - this supports a grow recommendation (worth about 2k each over 5 years) instead of ignoring them




# ---------- 5. Did the score find the most valuable members? ----------
y1 |>
  mutate(top_score = score_k >= quantile(score_k, 0.8),
         top_value = next5 >= quantile(next5, 0.8)) |>
  summarise(hit_rate = mean(top_value[top_score]),          # chance = 0.20
            share_of_future_spend = sum(next5[top_score]) / sum(next5))

#Hit rate: 46%. Of the members who scored in the top 20% after their first year, 46% ended up in the top 20% of spenders over the next five years. 
#Random guessing would get 20%, so the score finds future top spenders about 2.3 times better than chance.

#Share of future spend: 40%. Those first-year top scorers went on to bring in 40% of all five-year spending, about twice their share of members.

#“If Law Estate had scored members after just one year, the top 20% would have included nearly half of its future best customers and 40% of all future spending.”

# ---------- 6. Same score, same value? Black vs. White ----------
y1 |>
  filter(club_type %in% c("Black Label", "White Label")) |>
  mutate(band = cut(score_k, c(-1, 20, 40, 60, 80, 100), labels = band_labels)) |>
  group_by(band, club_type) |>
  summarise(n = n(), exp_5yr = mean(next5), .groups = "drop") |>
  pivot_wider(names_from = club_type, values_from = c(n, exp_5yr))

# ---------- 7. First year vs. first two years ----------
y2 <- score_first_years(2)

inner_join(
  y1 |> select(customer_number, score_y1 = score_k, future_y1 = next5),
  y2 |> select(customer_number, score_y2 = score_k, future_y2 = next5),
  by = "customer_number") |>
  summarise(stability    = cor(score_y1, score_y2, method = "spearman"),
            y1_vs_future = cor(score_y1, future_y1, method = "spearman"),
            y2_vs_future = cor(score_y2, future_y2, method = "spearman"))

# ---------- 8. Files for Jake ----------
write_csv(expected, "~/Downloads/for_jake_expected_dollars_by_band.csv")

members |>
  filter(number_orders > 0) |>
  mutate(score_band = cut(score, c(-1, 20, 40, 60, 80, 100), labels = band_labels)) |>
  select(customer_number, membership_type = club, left, score, profile_score,
         lifetime_score, score_band, annual_spend_as_customer, total_wine_spend) |>
  write_csv("~/Downloads/for_jake_members_scores.csv")

orders |>
  group_by(year = year(order_date)) |>
  summarise(wine_sales = sum(wine_revenue, na.rm = TRUE)) |>
  write_csv("~/Downloads/for_jake_yearly_sales.csv")






