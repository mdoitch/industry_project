###Validation----


library(tidyverse); library(readxl); library(janitor); library(scales)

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

#1. Validation group: joined Jan 2014 - Jul 2019 ----------
cohort <- orders |>
  group_by(customer_number) |>
  summarise(first_order = min(order_date)) |>
  filter(first_order >= as_date("2014-01-01"), first_order <= as_date("2019-07-31"))|>
  semi_join(members, by = "customer_number")

nrow(cohort)

# 2. Score each member on their first k years ----------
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

#3. Did first-year scores line up with the future? ----------
y1 |>
  summarise(score_vs_next5  = cor(score_k, next5, method = "spearman"),
            score_vs_cancel = cor(score_k, left, method = "spearman", use = "complete.obs"))

#validate profile score: a version built from just a member's first year predicts their spending over the next 5 years

###IMPORTANT----
# A member's total value has two parts: how much they spend per year * how many years they stay
# Member A (spends 2k per year and cancels after 2 years is a short-term valuable member) 
# Member B (spends $800 per year and stays for 5 years is a valuable long-term member)
# Score vs spending = 0.41: the profile score is good at the first part, how much a member spends per year
#Score vs tenure = -0.09: the score knows nothing about the second part (how long they'll stay)

#RISK score: fills in the missing half


# “Our score tells Law Estate how much a member spends,  
# but not how long they’ll stay. Adding a risk score shows both, 
# so they can tell a big spender who’s about to leave from one who’ll be around for years.”

# 4. Expected dollars by score band ----------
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

expected_by_club <- y1 |>
  filter(club_type %in% c("Black Label", "White Label")) |>
  mutate(band = cut(score_k, c(-1, 20, 40, 60, 80, 100), labels = band_labels)) |>
  group_by(club_type, band) |>
  summarise(members = n(),
            exp_1yr = mean(next1),
            exp_2yr = mean(next2),
            exp_5yr = mean(next5),
            cancel_rate = mean(left == 1, na.rm = TRUE),
            .groups = "drop")
expected_by_club

expected_by_club |>
  ggplot(aes(x = band, y = exp_5yr, color = club_type, group = club_type)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3.5) +
  geom_text(aes(label = dollar(exp_5yr, accuracy = 1)), vjust = -1.1, size = 3.6,
            show.legend = FALSE) +
  scale_y_continuous(labels = dollar, limits = c(0, 10000)) +
  scale_color_manual(values = c("Black Label" = "#99000D", "White Label" = "#D9822B")) +
  labs(title = "Higher first-year scores mean more spending over the next five years",
       subtitle = "Average spend in the 5 years after a member's first year, by first-year score",
       x = "First-year score", y = "Average spend", color = NULL) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top", panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold"), plot.title.position = "plot")

#Findings:

#1. Higher first year scores mean more spending later, at every time horizon
#2. Top scores cancel less
#3. Low scorers catch up over time (low first-year scorers keep buying and grow while top scorers stay high but grow more slowly)
# - this supports a grow recommendation (worth about 2k each over 5 years) instead of ignoring them




# 5. Did the score find the most valuable members? ----------
y1 |>
  mutate(top_score = score_k >= quantile(score_k, 0.8),
         top_value = next5 >= quantile(next5, 0.8)) |>
  summarise(hit_rate = mean(top_value[top_score]),          # chance = 0.20
            share_of_future_spend = sum(next5[top_score]) / sum(next5))

#Hit rate: 46%. Of the members who scored in the top 20% after their first year, 46% ended up in the top 20% of spenders over the next five years. 
#Random guessing would get 20%, so the score finds future top spenders about 2.3 times better than chance.

#Share of future spend: 40%. Those first-year top scorers went on to bring in 40% of all five-year spending, about twice their share of members.

#“If Law Estate had scored members after just one year, the top 20% would have included nearly half of its future best customers and 40% of all future spending.”

#6. Black vs. White ----------
y1 |>
  filter(club_type %in% c("Black Label", "White Label")) |>
  mutate(band = cut(score_k, c(-1, 20, 40, 60, 80, 100), labels = band_labels)) |>
  group_by(band, club_type) |>
  summarise(n = n(), exp_5yr = mean(next5), .groups = "drop") |>
  pivot_wider(names_from = club_type, values_from = c(n, exp_5yr))

#7. First year vs. first two years ----------
y2 <- score_first_years(2)

inner_join(
  y1 |> select(customer_number, score_y1 = score_k, future_y1 = next5),
  y2 |> select(customer_number, score_y2 = score_k, future_y2 = next5),
  by = "customer_number") |>
  summarise(stability    = cor(score_y1, score_y2, method = "spearman"),
            y1_vs_future = cor(score_y1, future_y1, method = "spearman"),
            y2_vs_future = cor(score_y2, future_y2, method = "spearman"))

# 0.886 stability means a member's score after year 1 and 2 are nearly the same. Consistent profile score over time
#year 2 predicts slightly better





#Visualizations

library(tidyverse)

grid <- expand_grid(y = 10:1, x = 1:10) |> mutate(id = row_number())

waffle <- bind_rows(
  grid |> mutate(method = "Picked at random: 20 of 100", filled = id <= 20),
  grid |> mutate(method = "Picked by our first-year score: 46 of 100", filled = id <= 46)
)

ggplot(waffle, aes(x, y, fill = filled)) +
  geom_tile(color = "white", linewidth = 1.5) +
  facet_wrap(~ method) +
  coord_equal() +
  scale_fill_manual(values = c(`TRUE` = "#99000D", `FALSE` = "grey88"), guide = "none") +
  labs(title = "Our score finds future top customers 2.3× better than chance",
       subtitle = "Out of 100 members picked after their first year, how many became top spenders over the next 5 years") +
  theme_void(base_size = 13) +
  theme(strip.text = element_text(face = "bold", size = 13, margin = margin(b = 8)),
        plot.title = element_text(face = "bold", size = 16),
        plot.subtitle = element_text(color = "grey30", margin = margin(b = 12)),
        plot.title.position = "plot",
        plot.margin = margin(15, 15, 15, 15))



library(tidyverse)

grid <- expand_grid(y = 10:1, x = 1:10) |> mutate(id = row_number())

waffle <- bind_rows(
  grid |> mutate(method = "Picked at random: 20 of 100", filled = id <= 20),
  grid |> mutate(method = "Picked by our first-year score: 46 of 100", filled = id <= 46)
) |>
  mutate(fill_group = case_when(
    !filled                          ~ "empty",
    str_detect(method, "random")     ~ "random",
    TRUE                             ~ "score"))

ggplot(waffle, aes(x, y, fill = fill_group)) +
  geom_tile(color = "white", linewidth = 1.5) +
  facet_wrap(~ method) +
  coord_equal() +
  scale_fill_manual(values = c(random = "#CDA864",    # gold for random
                               score  = "#99000D",    # red for our score
                               empty  = "grey88"),
                    guide = "none") +
  labs(title = NULL, subtitle = NULL) +
  theme_void(base_size = 13) +
  theme(strip.text = element_text(face = "bold", size = 14, lineheight = 1.2,
                                  margin = margin(b = 10)),
        panel.spacing = unit(2, "lines"),
        plot.margin = margin(15, 15, 15, 15))

ggsave("~/Downloads/waffle.png", width = 9, height = 5.5, dpi = 300, bg = "white")















