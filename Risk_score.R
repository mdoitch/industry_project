
### Risk score-----

library(tidyverse); library(readxl); library(janitor); library(scales)

cutoff   <- as_date("2025-07-31")   # pretend it's this date
end_date <- as_date("2026-07-31")   # then check what happened by here

members <- read_rds("~/Downloads/members_clean.rds")

orders <- read_excel("~/Desktop/Wine Project/Wine_Analysis_before_collapse.xlsx", sheet = "Orders") |>   # use your real file name
  clean_names() |>
  mutate(order_date = as_date(order_date),
         customer_number = as.numeric(customer_id)) |>
  filter(!is.na(customer_number), !is.na(order_date))

# ---------- 1. Who was an active member on the cutoff date? ----------
active_then <- members |>
  filter(start_date <= cutoff,
         left == 0 | last_cancel_date > cutoff) |>
  select(customer_number, start_date, left, last_cancel_date)

# ---------- 2. Their behavior as of the cutoff (only orders up to then) ----------
as_of <- orders |>
  filter(order_date <= cutoff) |>
  group_by(customer_number) |>
  summarise(last_order_then = max(order_date),
            spend_12m_then  = sum(wine_revenue[order_date > cutoff - 365], na.rm = TRUE),
            .groups = "drop")

bt <- active_then |>
  inner_join(as_of, by = "customer_number") |>
  mutate(days_since_then = as.numeric(cutoff - last_order_then),
         years_then      = as.numeric(cutoff - start_date) / 365.25)

# ---------- 3. Rebuild the risk score as of the cutoff ----------
# (replace with your exact Python formula if you have it)
bt <- bt |>
  mutate(p_recent  = percent_rank(spend_12m_then),     # recent spending
         p_days    = percent_rank(days_since_then),    # time since last order
         p_tenure  = percent_rank(years_then),         # years as a member
         risk_raw  = 0.40 * (1 - p_recent) + 0.45 * p_days + 0.15 * (1 - p_tenure),
         risk_then = round(100 * percent_rank(risk_raw)))

# ---------- 4. What actually happened in the next year ----------
bt <- bt |>
  mutate(cancelled_next_year = left == 1 & !is.na(last_cancel_date) &
           last_cancel_date > cutoff & last_cancel_date <= end_date)

nrow(bt)                          # members tested
mean(bt$cancelled_next_year)      # overall share who cancelled in the next year

# ---------- 5a. Cancel rate by risk group ----------
risk_table <- bt |>
  mutate(risk_group = cut(risk_then, c(-1, 20, 40, 60, 80, 100),
                          labels = c("0–20", "21–40", "41–60", "61–80", "81–100"))) |>
  group_by(risk_group) |>
  summarise(members = n(), cancel_rate = mean(cancelled_next_year))
risk_table

# ---------- 5b. Did the top 20% by risk catch the cancellers? ----------
bt |>
  mutate(top_risk = risk_then >= quantile(risk_then, 0.8)) |>
  summarise(share_flagged     = mean(top_risk),
            share_of_cancels_caught = sum(cancelled_next_year[top_risk]) / sum(cancelled_next_year))

# ---------- 5c. One overall number: AUC ----------
auc <- function(score, outcome) {
  r <- rank(score); n1 <- sum(outcome); n0 <- sum(!outcome)
  (sum(r[outcome]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
auc(bt$risk_then, bt$cancelled_next_year)

# ---------- 6. Chart ----------
ggplot(risk_table, aes(x = risk_group, y = cancel_rate)) +
  geom_segment(aes(xend = risk_group, y = 0, yend = cancel_rate), color = "grey75", linewidth = 1.2) +
  geom_point(size = 5, color = "#99000D") +
  geom_text(aes(label = percent(cancel_rate, accuracy = 1)), vjust = -1.3, size = 4.2, fontface = "bold") +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.2))) +
  labs(title = "Members flagged as high risk were more likely to cancel",
       subtitle = "Share who cancelled within a year, by risk score as of July 2025",
       x = "Risk score (July 2025)", y = NULL) +
  theme_minimal(base_size = 13) +
  theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold"), plot.title.position = "plot")


library(tidyverse); library(scales)

# 1. Cancel rate and group size for each risk group
risk_table <- bt |>
  mutate(risk_group = cut(risk_then, c(-1, 20, 40, 60, 80, 100),
                          labels = c("0–20", "21–40", "41–60", "61–80", "81–100"))) |>
  group_by(risk_group) |>
  summarise(members = n(), cancel_rate = mean(cancelled_next_year)) |>
  mutate(label   = if_else(cancel_rate >= 0.1, percent(cancel_rate, accuracy = 1),
                           percent(cancel_rate, accuracy = 0.1)),
         x_label = paste0(risk_group, "\nn = ", comma(members)))

overall <- mean(bt$cancelled_next_year)   # about 7.5%

# 2. The chart
ggplot(risk_table, aes(x = x_label, y = cancel_rate, fill = risk_group)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = label), vjust = -0.5, size = 5, fontface = "bold", color = "#3B0F1C") +
  geom_hline(yintercept = overall, linetype = "dashed", color = "#7A6A66") +
  annotate("text", x = 0.6, y = overall + 0.006, hjust = 0, size = 3.8, color = "#7A6A66",
           label = paste0("All members: ", percent(overall, accuracy = 0.1))) +
  scale_fill_manual(values = c("#FDD9A0", "#FDB863", "#F4874B", "#D7301F", "#99000D")) +
  scale_y_continuous(labels = percent, limits = c(0, 0.23), breaks = seq(0, 0.2, 0.05)) +
  labs(title = "Members flagged as high risk were 16× more likely to cancel",
       subtitle = "Share of 5,374 active members who cancelled by July 2026",
       x = "Risk score as of July 2025", y = "Probability of cancelling") +
  theme_minimal(base_size = 13) +
  theme(panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text.x = element_text(color = "#3B0F1C", lineheight = 1.2),
        axis.title.x = element_text(color = "#7A6A66", margin = margin(t = 10)),
        plot.title = element_text(face = "bold", color = "#3B0F1C"),
        plot.subtitle = element_text(color = "#7A6A66"),
        plot.title.position = "plot")

### Risk score + clusters -----

# ---------- 7. Risk score for TODAY's members ----------
cutoff_now <- as_date("2026-07-31")

current_risk <- members |>
  filter(left == 0, start_date <= cutoff_now) |>
  select(customer_number, start_date) |>
  inner_join(
    orders |>
      filter(order_date <= cutoff_now) |>
      group_by(customer_number) |>
      summarise(last_order = max(order_date),
                spend_12m  = sum(wine_revenue[order_date > cutoff_now - 365], na.rm = TRUE),
                .groups = "drop"),
    by = "customer_number") |>
  mutate(days_since = as.numeric(cutoff_now - last_order),
         years      = as.numeric(cutoff_now - start_date) / 365.25,
         p_recent   = percent_rank(spend_12m),
         p_days     = percent_rank(days_since),
         p_tenure   = percent_rank(years),
         risk_raw   = 0.40 * (1 - p_recent) + 0.45 * p_days + 0.15 * (1 - p_tenure),
         risk_score = round(100 * percent_rank(risk_raw))) |>
  select(customer_number, risk_score)

# ---------- 8. Join risk onto your clusters ----------

cluster_names <- c("1" = "Engaged big spenders", "2" = "Engaged newcomers",
                   "3" = "Loyal veterans", "4" = "Fading members", "5" = "Quiet buyers")

combo <- km_data |>
  filter(left == 0) |>
  inner_join(current_risk, by = "customer_number") |>
  mutate(name = cluster_names[as.character(cluster)])

cluster_summary <- combo |>
  group_by(name) |>
  summarise(members   = n(),
            spend     = median(annual_spend_as_customer),
            risk      = median(risk_score),
            high_risk = mean(risk_score >= 80),
            dollars_at_risk = sum(annual_spend_as_customer[risk_score >= 80]))
cluster_summary

# ---------- 9. Value-risk map ----------
mid_spend <- median(combo$annual_spend_as_customer)

ggplot(cluster_summary, aes(x = risk, y = spend)) +
  geom_vline(xintercept = 50, linetype = "dashed", color = "grey60") +
  geom_hline(yintercept = mid_spend, linetype = "dashed", color = "grey60") +
  annotate("text", x = 5,  y = Inf, label = "Protect & reward", hjust = 0, vjust = 1.5, color = "grey45", fontface = "bold") +
  annotate("text", x = 95, y = Inf, label = "Reach out first",  hjust = 1, vjust = 1.5, color = "#99000D", fontface = "bold") +
  annotate("text", x = 5,  y = 0,   label = "Encourage buying",             hjust = 0, vjust = -0.8, color = "grey45", fontface = "bold") +
  annotate("text", x = 95, y = 0,   label = "Low-effort outreach",      hjust = 1, vjust = -0.8, color = "grey45", fontface = "bold") +
  geom_point(aes(size = members, color = name), alpha = 0.85) +
  geom_text(aes(label = paste0(name, "\n", percent(high_risk, accuracy = 1), " high risk")),
            vjust = -1.4, size = 3.6, lineheight = 0.9, color = "#3B0F1C") +
  scale_size(range = c(8, 24), guide = "none") +
  scale_color_manual(values = c("#99000D", "#FEB24C", "#E31A1C", "#7A0020", "#FD8D3C"), guide = "none") +
  scale_x_continuous(limits = c(0, 100), breaks = c(0, 50, 100),
                     labels = c("Low risk", "Average", "High risk")) +
  scale_y_continuous(labels = dollar, limits = c(0, NA), expand = expansion(mult = c(0, 0.25))) +
  labs(title = "Each kind of member needs a different action",
       subtitle = "Bubble size is the number of members",
       x = "Risk of cancelling (median risk score)", y = "Spend per year (median)") +
  theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold"), plot.title.position = "plot")






install.packages("gt")   # once
library(gt)

actions <- c("Engaged big spenders" = "Protect & reward",
             "Loyal veterans"       = "Protect & reward",
             "Quiet buyers"         = "Reach out first",
             "Engaged newcomers"    = "Encourage more buying",
             "Fading members"       = "Low-effort outreach")


risk_tbl <- cluster_summary |>
  arrange(risk) |>
  transmute(`Member group`      = name,
            Members             = comma(members),
            `Spend per year`    = dollar(spend, accuracy = 1),
            `Median risk score` = round(risk),
            `% high risk`       = percent(high_risk, accuracy = 1))

risk_tbl
View(risk_tbl)   # opens it as a clean table in RStudio




library(tidyverse)

list_compare <- tribble(
  ~measure,          ~list,                       ~value,
  "Engagement",      "Only on our list (287)",    96,
  "Engagement",      "Only on Law's list (287)",  55,
  "Order frequency", "Only on our list (287)",    97,
  "Order frequency", "Only on Law's list (287)",  85,
  "Spend",           "Only on our list (287)",    94,
  "Spend",           "Only on Law's list (287)",  94,
  "Recency",         "Only on our list (287)",    84,
  "Recency",         "Only on Law's list (287)",  75,
  "Tenure",          "Only on our list (287)",    50,
  "Tenure",          "Only on Law's list (287)",  74
) |>
  mutate(measure = factor(measure, levels = c("Engagement", "Order frequency", "Spend", "Recency", "Tenure")),
         list    = factor(list, levels = c("Only on our list (287)", "Only on Law's list (287)")))

ggplot(list_compare, aes(x = measure, y = value, fill = list)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_text(aes(label = value), position = position_dodge(width = 0.75),
            vjust = -0.5, size = 4.5, fontface = "bold", color = "#3B0F1C") +
  scale_fill_manual(values = c("Only on our list (287)"   = "#7E2E45",
                               "Only on Law's list (287)" = "#F4A85E"),
                    name = NULL) +
  scale_y_continuous(limits = c(0, 105), breaks = seq(0, 100, 25)) +
  labs(x = NULL, y = "Median percentile among all members") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top",
        legend.justification = "left",
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text.x = element_text(color = "#3B0F1C"),
        axis.title.y = element_text(color = "#7A6A66"))






