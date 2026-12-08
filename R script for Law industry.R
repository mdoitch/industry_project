#Load the data:
  
library(tidyverse)   # loads dplyr, readr, ggplot2, lubridate, etc.
library(readxl)      # for Excel files
library(janitor)     # for clean_names()

path <- "~/Desktop/law-estate-wines/cleared data from maya with scores/Wine_Analysis_before_collapse.xlsx"
#replace this path with where you downloaded the data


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
#if you want to save it












# ---------- 8c. Score box plots (ordered highest -> lowest) ----------
plot_data <- source_scores |>
  filter(source != "Migrated (old system)") |>
  mutate(source = as.character(source))

# Rank sources by their average across all three scores
src_order <- plot_data |>
  group_by(source) |>
  summarise(avg = mean(value, na.rm = TRUE), .groups = "drop") |>
  arrange(desc(avg)) |>
  pull(source)

# Team colour scheme: darkest red = highest-scoring source
source_colours <- setNames(c("#B10026", "#E31A1C", "#FD8D3C",
                             "#FEB24C", "#FED976", "#FFEDA0"), src_order)

plot_data |>
  mutate(source = factor(source, levels = rev(src_order))) |>   # highest on top
  ggplot(aes(x = value, y = source, fill = source)) +
  geom_boxplot(width = 0.6, outlier.alpha = 0.3, outlier.color = "grey50",
               show.legend = FALSE) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 2.8,
               fill = "white", color = "black", show.legend = FALSE) +
  facet_wrap(~ score_type, nrow = 1) +
  scale_fill_manual(values = source_colours) +
  scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 25)) +
  labs(title    = "Score distribution by sign-up source",
       subtitle = "Current and cancelled members. Sorted by average score. Diamond = mean",
       x = "Score (0-100)", y = NULL) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.major.y = element_blank(),
        panel.spacing      = unit(1.2, "lines"),
        strip.text         = element_text(size = 11),
        plot.title         = element_text(size = 15))


# ---------- 8c. Score box plots ----------
source_scores |>
  filter(source != "Migrated (old system)") |>
  ggplot(aes(x = value, y = fct_rev(source), fill = source)) +
  geom_boxplot(width = 0.6, outlier.alpha = 0.3, outlier.color = "grey50",
               show.legend = FALSE) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 2.8,
               fill = "white", color = "black", show.legend = FALSE) +
  facet_wrap(~ score_type, nrow = 1) +
  scale_fill_manual(values = source_colours) +
  scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 25)) +
  labs(title    = "Score distribution by sign-up source",
       subtitle = "Current and cancelled members. Diamond = mean",
       x = "Score (0-100)", y = NULL) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.major.y = element_blank(),
        panel.spacing      = unit(1.2, "lines"),
        strip.text         = element_text(size = 11),
        plot.title         = element_text(size = 15))







# ---------- 8c. Score box plots ----------
source_scores |>
  ggplot(aes(value, fct_rev(source), fill = source)) +
  geom_boxplot(width = 0.65, outlier.alpha = 0.15) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 2.2, fill = "white") +
  facet_wrap(~ score_type) +
  scale_x_continuous(limits = c(0, 100)) +
  scale_fill_manual(values = source_colours, guide = "none") +
  labs(title = "Score distribution by sign-up source",
       subtitle = "Current and cancelled members. Diamond = mean",
       x = "Score (0-100)", y = NULL) +
  theme_minimal()

# 8c. Exact numbers from the box plots
source_scores |>
  group_by(source, score_type) |>
  summarise(
    Min = round(min(value, na.rm = TRUE), 2),
    Q1 = round(quantile(value, 0.25, na.rm = TRUE), 2),
    Median = round(median(value, na.rm = TRUE), 2),
    Mean = round(mean(value, na.rm = TRUE), 2),
    Q3 = round(quantile(value, 0.75, na.rm = TRUE), 2),
    Max = round(max(value, na.rm = TRUE), 2),
    .groups = "drop"
  ) |>
  print(n = Inf)

# ---------- 8d. Stayed vs cancelled scores ----------
source_scores |>
  group_by(source, stayed, score_type) |>
  summarise(mean = mean(value, na.rm = TRUE), .groups = "drop") |>
  ggplot(aes(mean, fct_rev(source), colour = stayed)) +
  geom_line(aes(group = source), colour = "grey75", linewidth = 1) +
  geom_point(size = 3) +
  facet_wrap(~ score_type) +
  scale_x_continuous(limits = c(0, 100)) +
  scale_colour_manual(values = c(Stayed = "#5B2A86", Cancelled = "#C9A227")) +
  labs(title = "Average score: members who stayed vs cancelled, by sign-up source",
       x = "Average score (0-100)", y = NULL, colour = NULL) +
  theme_minimal() + theme(legend.position = "top")


































