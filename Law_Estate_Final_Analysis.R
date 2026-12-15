# ==========================================================================
# Law Estate Wines: Final Industry Project - analysis script
# Maya Doitch, Tabesh Akbari, Kenny Olson, Jake East
# Orfalea College of Business, Cal Poly San Luis Obispo - December 2026
#
# This script matches Appendix C of the report section by section (C.0-C.7).
# It runs top to bottom on the two client workbooks and reproduces the
# numbers behind the report's tables and figures. Change master_path and
# analysis_path in C.0 to match your computer before running.
# Requires R 4.1+ (uses |> and \(x) syntax) and the packages tidyverse,
# readxl, janitor, scales and ggridges.
# ==========================================================================

##########################################################################
# C.0 Setup and input files
##########################################################################

# ------------------------------------------------------------------------
# PURPOSE
# Reproduces every number in the final report, from raw sales exports to
# the four member scores, the back-tests, the clusters and the comparison
# with Law Estate's A2 list. Run top to bottom.
#
# INPUT FILES (change the paths to match your computer)
#   master_path   : Master_Wine_Data.xlsx  (raw exports, never edited)
#   analysis_path : Wine_Analysis_before_collapse.xlsx  (Members + Orders
#                   sheets; Members already holds the percentile columns
#                   p_frequency, p_engagement, p_recent, p_recency,
#                   p_spend, p_tenure, p_total_spend built in Excel)
# ------------------------------------------------------------------------
library(tidyverse)   # dplyr, tidyr, ggplot2, lubridate, stringr, purrr
library(readxl)      # read Excel sheets
library(janitor)     # clean_names(): consistent snake_case column names
library(scales)      # dollar() and percent() labels

master_path   <- "~/Desktop/Wine Project/Master_Wine_Data.xlsx"
analysis_path <- "~/Desktop/Wine Project/Wine_Analysis_before_collapse.xlsx"

data_end <- as_date("2026-07-31")   # last date in the data; tenure and
                                   # recency are measured to this date
pr <- function(x) percent_rank(x)   # 0 = lowest member, 1 = highest

##########################################################################
# C.1 Combine the three sales systems (line items to orders)
##########################################################################

rd <- function(sheet) read_excel(master_path, sheet = sheet) |> clean_names()

# Money fields arrive as text such as "($351.00)"; parentheses = negative
# (refunds), which we keep so they reduce revenue.
to_num <- function(x) {
 if (is.numeric(x)) return(x)
 neg <- grepl("^\\s*\\(.*\\)\\s*$", x)
 v   <- parse_number(as.character(x))
 ifelse(neg, -abs(v), v)
}
# Dates arrive in several text formats; return a plain Date.
to_date <- function(x) {
 if (inherits(x, c("POSIXct", "Date"))) return(as_date(x))
 as_date(parse_date_time(x, orders = c("mdy IMp", "mdy HM", "mdy")))
}

# WineDirect exports share one layout; map them to common column names.
# Revenue = Ext Item Price (pre-tax). Ext Item Total includes tax: not used.
wd_std <- function(df, src) df |> transmute(
 source = src, order_number = as.character(order_number),
 date = to_date(completed_date), customer_id = as.numeric(customer_number),
 sku = as.character(product_sku), product = product_name,
 qty = to_num(quantity_sold), revenue = to_num(ext_item_price),
 channel = order_type)

# OrderPort (new system from ~Oct 9, 2025) uses different names.
# Its export ended with a $3.87M totals row, removed before this step.
op <- rd("OP") |> transmute(
 source = "OP", order_number = as.character(order_number),
 date = to_date(sale_date), customer_id = as.numeric(customer_no),
 sku = as.character(part_no), product = product_title,
 qty = to_num(qty), revenue = to_num(net_revenue), channel = order_source)

# Stack the three systems with NON-OVERLAPPING date windows so no sale is
# counted twice. The 2023_Sales sheet duplicated Item Sales to the cent
# and is not read at all.
sales <- bind_rows(
 wd_std(rd("Item sales old"), "WD_old") |> filter(date <= ymd("2022-07-31")),
 wd_std(rd("Item sales"), "WD") |>
   filter(date >= ymd("2022-08-01"), date <= ymd("2025-10-09")),
 op |> filter(date >= ymd("2025-10-09"))
) |>
 # Order numbers repeat across systems, so the key = system + number.
 mutate(order_key = paste(source, order_number, sep = "-"))

# Tag every line by product name first, SKU pattern second. Only "Wine"
# counts toward wine spend, so tasting fees, shipping and bottle fees do
# not inflate a member's value. The first matching rule wins.
sales <- sales |> mutate(
 p = coalesce(product, ""), s = coalesce(sku, ""),
 item_type = case_when(
   p == "" & s == "" ~ "Blank",
   str_detect(p, regex("tasting|guest|return member|new member \\$|waived|industry|ppf member", TRUE)) |
     str_detect(s, "^(NG|RG|RM|RI|NI)\\d+$") ~ "Tasting",
   str_detect(p, regex("bottle fee|processing fee|tip|reroute", TRUE)) |
     s %in% c("0003", "0004") ~ "Fee",
   str_detect(p, regex("ticket|dinner|event|pairing|party|blade|bloc|meal|private t&t|day,|sept\\.", TRUE)) |
     str_detect(s, "^06\\d\\d$") | str_detect(s, "^(AZ|OH|CHI)") ~ "Event",
   str_detect(p, regex("cottage", TRUE)) ~ "Lodging",
   str_detect(p, regex("membership|waitlist|migrate", TRUE)) |
     str_detect(s, regex("Membership|^NM$|^WLM|^BLM|^Mig|CXLD|WAITLIST", TRUE)) ~ "Membership",
   str_detect(p, regex("cool ?pack|ship ?box|wooden box|insert|shipping", TRUE)) ~ "Shipping/Packaging",
   str_detect(p, regex("free|brochure|gift|card", TRUE)) ~ "Promo",
   str_detect(p, "(^|\\D)(19|20)\\d{2}(\\D|$)") ~ "Wine",   # a vintage year
   str_detect(s, "^[A-Z]+\\d{2,6}(M|3L)?$") ~ "Wine",       # e.g. SAG22
   TRUE ~ "Other")) |>
 select(-p, -s)

# Collapse line items to ONE ROW PER ORDER (133,804 orders).
orders_built <- sales |>
 group_by(order_key) |>
 summarise(date = min(date), customer_id = first(customer_id),
           revenue      = sum(revenue, na.rm = TRUE),
           wine_revenue = sum(revenue[item_type == "Wine"], na.rm = TRUE),
           bottles      = sum(qty[item_type == "Wine"], na.rm = TRUE),
           .groups = "drop")

# Sanity checks: 422,942 lines; $57.6M revenue; no gaps by month.
nrow(sales); sum(sales$revenue, na.rm = TRUE)
count(sales, item_type, sort = TRUE)

##########################################################################
# C.2 One row per member, true status, tenure, and the value scores
##########################################################################

# Members sheet = Active/Hold list (6,385) + Cancelled list (4,022),
# collapsed in Excel from 10,407 rows to 10,247 unique people
# (160 duplicates), keeping each person's current record plus history.
members <- read_excel(analysis_path, sheet = "Members") |>
 clean_names() |>
 rename(any_of(c(first_join_date = "first_join_date2"))) |>
 mutate(across(where(is.POSIXct), as_date),
        birth_date = if (is.character(birth_date)) mdy(birth_date) else as_date(birth_date),
        status = str_to_title(status)) |>
 # Excel stores blank dates as 1899/1900, and the CRM uses 1/1/1900 as a
 # placeholder birth date: treat all of these as missing.
 mutate(across(where(is.Date), ~ if_else(year(.x) < 1950, NA, .x)),
        last_cancel_reason = na_if(last_cancel_reason, "0"))

members <- members |>
 mutate(
   allocation = str_detect(club, regex("allocation", ignore_case = TRUE)),
   # Tenure starts at first purchase or join date, whichever came first.
   start_date = pmin(first_order, first_join_date, na.rm = TRUE),
   # "Likely Cancelled" = listed active, has a cancel date, no orders
   # since (mostly Aug-Oct 2025, the system migration). Per the client,
   # those in allocation/grandfathered clubs moved there (20 members);
   # the rest are treated as cancelled.
   moved_to_allocation = true_status == "Likely Cancelled" &
     str_detect(club, regex("allocation|grandfathered", ignore_case = TRUE)),
   true_status = case_when(moved_to_allocation ~ "Moved to Allocation",
                           true_status == "Likely Cancelled" ~ "Cancelled",
                           TRUE ~ true_status),
   left = if_else(true_status == "Moved to Allocation", 0, left),
   # Tenure ends at the cancel date, or at the end of the data.
   end_date = if_else(left == 1 & !is.na(last_cancel_date),
                      last_cancel_date, data_end),
   # Minimum of 1 year so a 3-month member's spend is not annualized x4.
   customer_years = pmax(1, coalesce(as.numeric(end_date - start_date) / 365, 1)),
   # Wine spend is rebuilt from orders; the CRM's Total Customer Value
   # did not match order history and is NOT used.
   annual_spend_as_customer = total_wine_spend / customer_years
 )

count(members, true_status)   # Active 5,678 | On Hold 577 | Win-back 48 |
                             # Moved to Allocation 20 | Cancelled 3,924

# ---- The four scores --------------------------------------------------
# Each is a weighted average of percentile ranks (0-1) x 100. Percentiles
# put dollars, order counts and visits on one scale and stop a handful of
# $100k buyers from dominating. Weights were agreed with the client.
members <- members |>
 mutate(
   p_annual_customer = pr(annual_spend_as_customer),
   p_customer_years  = pr(customer_years),

   # PROFILE (primary): value per year, no tenure, fair to new members.
   profile_score  = round(100 * (0.50 * p_annual_customer +
                                 0.25 * p_frequency +      # orders / year
                                 0.25 * p_engagement)),    # tastings + events / year

   # LIFETIME: total wine value; rewards long membership.
   lifetime_score = round(100 * (0.50 * p_total_spend +
                                 0.30 * p_customer_years +
                                 0.20 * p_frequency)),

   # CURRENT ("score" column): value right now.
   score = round(100 * (0.25 * p_spend + 0.20 * p_recent +
                        0.15 * p_frequency + 0.15 * p_recency +
                        0.15 * p_engagement + 0.10 * p_tenure)),

   club_type = case_when(
     str_detect(club, regex("black", TRUE)) ~ "Black Label",
     str_detect(club, regex("white", TRUE)) ~ "White Label",
     str_detect(club, regex("grandfathered", TRUE)) ~ "Grandfathered",
     TRUE ~ "Unknown"),
   a2 = str_detect(club, "^A2"))     # Law Estate's top-member clubs

# Spot-check known members against the workbook.
members |> filter(customer_number %in% c(1003, 1004, 1018)) |>
 select(customer_number, customer_years, annual_spend_as_customer,
        profile_score, lifetime_score, score)

##########################################################################
# C.3 Group comparisons (club, pickup)
##########################################################################

# Members with at least one order, so zero-spend records do not drag
# down medians.
buyers <- members |> filter(number_orders > 0)

# Black vs White: median annual spend $1,424 vs $545 (2.6x);
# share ever cancelled 33% vs 42%.
buyers |>
 filter(club_type %in% c("Black Label", "White Label")) |>
 group_by(club_type) |>
 summarise(n = n(), median_annual_spend = median(annual_spend_as_customer),
           cancel_rate = mean(left == 1), profile = mean(profile_score))

# Pickup vs shipped: Profile 63 vs 54. Wilcoxon test because scores are
# not normally distributed.
members |>
 filter(pickup %in% c("Y", "N")) |>
 group_by(pickup) |>
 summarise(n = n(), profile = mean(profile_score),
           current = mean(score), lifetime = mean(lifetime_score))
wilcox.test(profile_score ~ pickup, data = filter(members, pickup %in% c("Y", "N")))

##########################################################################
# C.4 Back-test: does the first-year score predict future spending?
##########################################################################

orders <- read_excel(analysis_path, sheet = "Orders") |>
 clean_names() |>
 mutate(order_date = as_date(order_date),
        customer_number = as.numeric(customer_id)) |>
 filter(!is.na(customer_number), !is.na(order_date))

# Cohort: first order Jan 2014 - Jul 2019, so every member has at least
# 5 years of "future" to observe. 2,520 members.
cohort <- orders |>
 group_by(customer_number) |>
 summarise(first_order = min(order_date)) |>
 filter(between(first_order, as_date("2014-01-01"), as_date("2019-07-31"))) |>
 semi_join(members, by = "customer_number")

# Score each member using ONLY their first k years of orders, then record
# what they spent afterwards. The score never sees the future, so it
# cannot "cheat". Built from order history: spend 2/3, orders 1/3.
score_first_years <- function(k) {
 orders |>
   inner_join(cohort, by = "customer_number") |>
   mutate(yrs_in = as.numeric(order_date - first_order) / 365.25) |>
   group_by(customer_number) |>
   summarise(spend_k  = sum(wine_revenue[yrs_in < k], na.rm = TRUE),
             orders_k = sum(yrs_in < k),
             next1 = sum(wine_revenue[yrs_in >= k & yrs_in < k + 1], na.rm = TRUE),
             next2 = sum(wine_revenue[yrs_in >= k & yrs_in < k + 2], na.rm = TRUE),
             next5 = sum(wine_revenue[yrs_in >= k & yrs_in < k + 5], na.rm = TRUE)) |>
   mutate(score_k = round(100 * ((2/3) * pr(spend_k) + (1/3) * pr(orders_k)))) |>
   left_join(select(members, customer_number, club_type, left, customer_years),
             by = "customer_number")
}
y1 <- score_first_years(1)

# Rank (Spearman) correlations: 0.41 with 5-year spend; -0.09 with
# cancelling. The score measures spend per year, not how long members stay.
y1 |> summarise(vs_next5  = cor(score_k, next5, method = "spearman"),
               vs_cancel = cor(score_k, left, method = "spearman", use = "complete.obs"))

# Table 2 of the report: future spend and cancellation by score band.
bands <- c(-1, 20, 40, 60, 80, 100)
band_labels <- c("0-20", "21-40", "41-60", "61-80", "81-100")
y1 |>
 mutate(band = cut(score_k, bands, labels = band_labels)) |>
 group_by(band) |>
 summarise(members = n(), exp_1yr = mean(next1), exp_5yr = mean(next5),
           cancel_rate = mean(left == 1, na.rm = TRUE))

# Same table split by club (Figure 1): Black > White at every band.
y1 |>
 filter(club_type %in% c("Black Label", "White Label")) |>
 mutate(band = cut(score_k, bands, labels = band_labels)) |>
 group_by(club_type, band) |>
 summarise(members = n(), exp_5yr = mean(next5), .groups = "drop") |>
  # Figure 1: five-year spend by first-year score band, one line per club.
  ggplot(aes(x = band, y = exp_5yr, color = club_type, group = club_type)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3.5) +
  geom_text(aes(label = dollar(exp_5yr, accuracy = 1)), vjust = -1.1, size = 3.6,
            show.legend = FALSE) +
  scale_y_continuous(labels = dollar, limits = c(0, 10000)) +
  scale_color_manual(values = c("Black Label" = "#99000D", "White Label" = "#D9822B")) +
  labs(title = "Figure 1. Higher first-year scores mean more spending over the next five years",
       subtitle = "Average spend in the 5 years after a member's first year, by first-year score",
       x = "First-year score",
       y = "Average spend in years 2-6", color = NULL) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top", panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold"), plot.title.position = "plot")

# Hit rate: of the top 20% by first-year score, 46% became top-20%
# spenders over 5 years (chance = 20%, so 2.3x). They brought in 40% of
# all 5-year spend.
y1 |>
 mutate(top_score = score_k >= quantile(score_k, 0.8),
        top_value = next5   >= quantile(next5, 0.8)) |>
 summarise(hit_rate = mean(top_value[top_score]),
           share_of_future_spend = sum(next5[top_score]) / sum(next5))

# Figure B1: waffle chart of the hit rate. Of 100 members picked at random,
# 20 become top-20% spenders; of 100 picked by first-year score, 46 do.
grid <- expand_grid(y = 10:1, x = 1:10) |> mutate(id = row_number())
waffle <- bind_rows(
  grid |> mutate(method = "Picked at random: 20 of 100", filled = id <= 20),
  grid |> mutate(method = "Picked by our first-year score: 46 of 100", filled = id <= 46)
) |>
  mutate(fill_group = case_when(
    !filled                      ~ "empty",
    str_detect(method, "random") ~ "random",
    TRUE                         ~ "score"))

ggplot(waffle, aes(x, y, fill = fill_group)) +
  geom_tile(color = "white", linewidth = 1.5) +
  facet_wrap(~ method) +
  coord_equal() +
  scale_fill_manual(values = c(random = "#CDA864",   # gold for random
                               score  = "#99000D",   # red for our score
                               empty  = "grey88"),
                    guide = "none") +
  theme_void(base_size = 13) +
  theme(strip.text = element_text(face = "bold", size = 14, lineheight = 1.2,
                                  margin = margin(b = 10)),
        panel.spacing = unit(2, "lines"),
        plot.margin = margin(15, 15, 15, 15))

# Stability: first-year vs two-year score, rank correlation 0.886.
y2 <- score_first_years(2)
inner_join(select(y1, customer_number, s1 = score_k),
          select(y2, customer_number, s2 = score_k), by = "customer_number") |>
 summarise(stability = cor(s1, s2, method = "spearman"))

##########################################################################
# C.5 Risk score and its back-test
##########################################################################

# Pretend it is July 31, 2025; score everyone active then, using only
# orders up to that date; then check who cancelled by July 31, 2026.
risk_at <- function(cutoff) {
 members |>
   filter(start_date <= cutoff, left == 0 | last_cancel_date > cutoff) |>
   select(customer_number, start_date, left, last_cancel_date) |>
   inner_join(orders |> filter(order_date <= cutoff) |>
                group_by(customer_number) |>
                summarise(last_order = max(order_date),
                          spend_12m  = sum(wine_revenue[order_date > cutoff - 365], na.rm = TRUE),
                          .groups = "drop"),
              by = "customer_number") |>
   mutate(days_since = as.numeric(cutoff - last_order),
          years      = as.numeric(cutoff - start_date) / 365.25,
          # Higher = more likely to cancel: long gap since last order
          # (45%), low recent spend (40%), short tenure (15%).
          risk_raw   = 0.45 * pr(days_since) + 0.40 * (1 - pr(spend_12m)) +
                       0.15 * (1 - pr(years)),
          risk_score = round(100 * pr(risk_raw)))
}

bt <- risk_at(as_date("2025-07-31")) |>
 mutate(cancelled_next_year = left == 1 & !is.na(last_cancel_date) &
          last_cancel_date <= as_date("2026-07-31"))

nrow(bt); mean(bt$cancelled_next_year)        # 5,374 members; 7.5% cancelled

# Figure 2: 1.2% (0-20) up to 19.3% (81-100), about 16x.
bt |>
 mutate(risk_group = cut(risk_score, bands, labels = band_labels)) |>
 group_by(risk_group) |>
 summarise(members = n(), cancel_rate = mean(cancelled_next_year))

# AUC = chance a random canceller scores above a random stayer (0.77).
auc <- function(score, outcome) {
 r <- rank(score); n1 <- sum(outcome); n0 <- sum(!outcome)
 (sum(r[outcome]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
auc(bt$risk_score, bt$cancelled_next_year)

# Today's risk score for current members (used with the clusters).
current_risk <- risk_at(data_end) |> filter(left == 0) |>
 select(customer_number, risk_score)

##########################################################################
# C.6 K-means clustering: five kinds of members
##########################################################################

km_data <- members |>
 filter(number_orders > 0, club_type != "Unknown",
        annual_spend_as_customer >= 0) |>
 mutate(orders_per_year = number_orders / customer_years) |>
 drop_na(annual_spend_as_customer, orders_per_year, customer_years, p_engagement)
nrow(km_data)   # 10,000 members

# Inputs: behavior only (the score is left out on purpose, so we can test
# afterwards whether behavior-based groups also differ in score).
# log1p() tames the long right tail of spend and orders; scale() gives
# each input mean 0 and SD 1 so no single unit dominates the distance.
km_input <- km_data |>
 transmute(spend  = log1p(annual_spend_as_customer),
           orders = log1p(orders_per_year),
           years  = customer_years,
           engage = p_engagement) |>
 scale()

# Elbow plot: total within-cluster spread for k = 2..8. The drop flattens
# after k = 5, so five groups.
set.seed(42)
elbow <- tibble(k = 2:8) |>
 mutate(within_ss = map_dbl(k, ~ kmeans(km_input, .x, nstart = 25)$tot.withinss))

# Figure B10: elbow plot. Up to k = 5 each extra group cuts the spread a
# lot; after 5 the drops are small, so five groups.
ggplot(elbow, aes(k, within_ss)) +
  geom_line(linewidth = 1, color = "#99000D") +
  geom_point(size = 3, color = "#99000D") +
  scale_x_continuous(breaks = 2:8) +
  labs(title = "Elbow plot",
       x = "Number of clusters (k)", y = "Within-cluster spread") +
  theme_minimal(base_size = 13)

set.seed(42)
km <- kmeans(km_input, centers = 5, nstart = 25)   # 25 random starts

cluster_names <- c("1" = "Engaged big spenders", "2" = "Engaged newcomers",
                  "3" = "Loyal veterans", "4" = "Fading members",
                  "5" = "Quiet buyers")
km_data <- km_data |>
 mutate(cluster = factor(km$cluster),
        name = cluster_names[as.character(cluster)])
# NOTE: k-means numbers clusters arbitrarily. If the R version or data
# changes, check the profile table below before applying the names.

# Table 3 of the report.
km_data |>
 left_join(current_risk, by = "customer_number") |>
 group_by(name) |>
 summarise(members = n(),
           median_profile = median(profile_score),
           spend_per_year = median(annual_spend_as_customer),
           years = median(customer_years),
           ever_cancelled = mean(left == 1),
           # risk_score exists only for current members (NA otherwise)
           high_risk_now  = mean(risk_score >= 80, na.rm = TRUE)) |>
 arrange(desc(median_profile))
# Figures B2-B6: one chart per group, showing how it differs from the
# average member. Because scale() set every input to mean 0 and SD 1,
# each group's mean on the scaled inputs reads as standard deviations
# from the average member (0); these equal km$centers. Spend and orders
# were log1p()'d first, so +1 is one SD of log-spend or log-orders.
#
# In plain words: 0 is the typical Law Estate member.
# Each bar shows how far a group sits from that typical member, on one
# shared scale, so spending, orders, tenure and engagement fit on one
# chart (dollars and years can't share an axis). Rule of thumb:
#   about 0          = typical
#   0.5 above/below  = somewhat different
#   1 above/below    = clearly different
#   2 above/below    = far from typical (rare)
# Example: Loyal veterans are +1.9 on years as member but near 0 on
# engagement and orders. They have been members far longer than most,
# but they buy and visit about as often as anyone else.
# Avoid exact percentages such as "+1 = top 16%": that only holds for
# bell-shaped data, and spending isn't bell-shaped.
group_vs_avg <- km_data |>
  bind_cols(as_tibble(km_input)) |>
  group_by(name) |>
  summarise(across(c(engage, orders, spend, years), mean)) |>
  pivot_longer(-name, names_to = "measure", values_to = "vs_average") |>
  mutate(measure = recode(measure, engage = "Engagement",
                          orders = "Orders a year", spend = "Spend a year",
                          years = "Years as member"),
         measure = factor(measure, levels = c("Engagement", "Orders a year",
                                              "Spend a year", "Years as member")))

# Same y-axis on every chart so the five groups can be compared by eye.
y_lim <- range(c(group_vs_avg$vs_average, 0)) * 1.2

plot_group <- function(group) {
  group_vs_avg |>
    filter(name == group) |>
    ggplot(aes(x = measure, y = vs_average, fill = vs_average > 0)) +
    geom_col(width = 0.6, show.legend = FALSE) +
    geom_hline(yintercept = 0, color = "grey40") +
    geom_text(aes(label = sprintf("%+.1f", vs_average),
                  vjust = ifelse(vs_average > 0, -0.5, 1.5)),
              fontface = "bold", size = 3.5) +
    scale_fill_manual(values = c(`TRUE` = "#99000D", `FALSE` = "#C9A27E")) +
    scale_y_continuous(limits = y_lim) +
    labs(title = group,
         subtitle = "Compared with the average member (0). Dark red = above average, tan = below.",
         x = NULL, y = "Std. deviations from average") +
    theme_minimal(base_size = 12) +
    theme(panel.grid.minor = element_blank(),
          plot.title = element_text(face = "bold"))
}

# Draw each group's chart in the order of Figures B2-B6 and save it.
b_order <- c("Engaged big spenders", "Loyal veterans", "Engaged newcomers",
             "Quiet buyers", "Fading members")
walk2(b_order, 2:6, \(g, i) {
  p <- plot_group(g)
  print(p)
  ggsave(paste0("Figure_B", i, ".png"), p, width = 7, height = 4, dpi = 300)
})

# Figure B7: range of Profile scores within each group (ridge plot).
library(ggridges)
ridge_data <- km_data |>
  mutate(name = fct_reorder(name, profile_score, median, na.rm = TRUE))
medians <- ridge_data |>
  group_by(name) |>
  summarise(med = median(profile_score, na.rm = TRUE))

ggplot(ridge_data, aes(x = profile_score, y = name, fill = name)) +
  geom_density_ridges(scale = 1.6, color = "white", linewidth = 0.6, alpha = 0.9,
                      quantile_lines = TRUE, quantiles = 2,   # line at the median
                      bandwidth = 4) +
  geom_text(data = medians, aes(x = 104, y = name, label = paste0("Median ", round(med))),
            inherit.aes = FALSE, hjust = 0, vjust = -0.6, size = 4, color = "#3B0F1C") +
  scale_fill_manual(values = c("Fading members"       = "#FBD39A",
                               "Quiet buyers"         = "#F4A85E",
                               "Engaged newcomers"    = "#E87A45",
                               "Loyal veterans"       = "#C8382C",
                               "Engaged big spenders" = "#99000D"),
                    guide = "none") +
  scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 25)) +
  coord_cartesian(clip = "off") +
  labs(title = "Each kind of member has its own range of Profile scores",
       subtitle = "Distribution of Profile score within each group. Line = median",
       x = "Profile score (0-100)", y = NULL) +
  theme_minimal(base_size = 13) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        plot.margin = margin(15, 90, 10, 10))   # room for the median labels

# Figure B8: value x risk bubble chart. One bubble per group:
# x = share of current members at high risk (Risk score 80+),
# y = median Profile score, size = number of current members.
# The action boxes (Protect, Celebrate, Grow and keep) were added by hand.
combo <- km_data |>
  inner_join(current_risk, by = "customer_number")   # current members only

bubble <- combo |>
  group_by(name) |>
  summarise(members   = n(),
            profile   = median(profile_score),
            high_risk = mean(risk_score >= 80),
            n_high    = sum(risk_score >= 80))
bubble   # check: newcomers ~1,976 members, ~30% / ~600 high risk

ggplot(bubble, aes(x = high_risk, y = profile)) +
  geom_vline(xintercept = 0.20, linetype = "dashed", color = "grey60") +  # 20% = average share
  geom_point(aes(size = members, color = name), alpha = 0.9) +
  geom_text(aes(label = paste0(name, "\n", percent(high_risk, accuracy = 1), " high risk")),
            hjust = -0.25, size = 3.6, lineheight = 0.9, color = "#3B0F1C") +
  scale_size(range = c(6, 20), guide = "none") +
  scale_color_manual(values = c("Engaged big spenders" = "#99000D",
                                "Loyal veterans"       = "#7E2E45",
                                "Engaged newcomers"    = "#E87A45",
                                "Quiet buyers"         = "#E9A23B",
                                "Fading members"       = "#8C9BAA"),
                     guide = "none") +
  scale_x_continuous(labels = percent, limits = c(0, 0.6)) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(title = "Each kind of member needs a different action",
       subtitle = "Typical current member in each group. Bubble size = number of members",
       x = "% of the group at high risk of cancelling (risk score 80+)",
       y = "Profile score (median)") +
  theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", color = "#3B0F1C"),
        plot.title.position = "plot")

##########################################################################
# C.7 Our top 505 vs. Law Estate's A2 list
##########################################################################

# Law's "Top 100" is in practice every current member of the six A2 clubs
# (505 people). Rank current members by Profile score (ties broken by the
# Current, then the Lifetime score), take the top 505 and compare the lists.
current <- members |> filter(left == 0) |> mutate(a2 = str_detect(club, "^A2"))
ours <- current |>
  arrange(desc(profile_score), desc(score), desc(lifetime_score)) |>
  slice_head(n = 505)

groups <- current |>
  mutate(group = case_when(
    customer_number %in% ours$customer_number & a2 ~ "Both",
    customer_number %in% ours$customer_number      ~ "Only on our list",
    a2                                             ~ "Only on Law's list",
    TRUE                                           ~ "Neither"))
count(groups, group)   # Both 218 (43% of 505); 287 only on each list

# The 287 members on each list but not on the other.
two <- groups |>
  filter(group %in% c("Only on our list", "Only on Law's list")) |>
  mutate(orders_per_year = number_orders / customer_years)

# Table B1: median percentile on each score component
# (0 = lowest member, 100 = highest).
table_b1 <- two |>
  group_by(group) |>
  summarise(spend      = median(p_spend,      na.rm = TRUE) * 100,
            engagement = median(p_engagement, na.rm = TRUE) * 100,
            frequency  = median(p_frequency,  na.rm = TRUE) * 100,
            recency    = median(p_recency,    na.rm = TRUE) * 100,
            tenure     = median(p_tenure,     na.rm = TRUE) * 100)
table_b1

# Notes under Table B1 and Section 3.3: in-person pickup (47% vs 14%),
# tastings attended (about 3.5 times as many), members outside California
# (53 vs 150), and members who order about twice a year or less, that is,
# only their two club shipments (42% of A2-only members).
two |>
  group_by(group) |>
  summarise(pickup          = mean(coalesce(pickup == "Y", FALSE)),
            tastings        = median(tastings, na.rm = TRUE),
            outside_ca      = sum(state != "CA", na.rm = TRUE),
            club_only       = mean(orders_per_year <= 2.2, na.rm = TRUE),
            orders_per_year = median(orders_per_year, na.rm = TRUE),
            annual_spend    = median(annual_spend_as_customer, na.rm = TRUE))

# Figure B9: Table B1 as a bar chart, in the same order as the table.
table_b1 |>
  select(group, `Annual wine spend` = spend, Engagement = engagement,
         `Order frequency` = frequency, `Recency of last order` = recency,
         Tenure = tenure) |>
  pivot_longer(-group, names_to = "component", values_to = "percentile") |>
  mutate(component = factor(component, levels = c("Annual wine spend", "Engagement",
                              "Order frequency", "Recency of last order", "Tenure")),
         group = factor(group, levels = c("Only on our list", "Only on Law's list"))) |>
  ggplot(aes(x = component, y = percentile, fill = group)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_text(aes(label = round(percentile)), position = position_dodge(width = 0.8),
            vjust = -0.4, fontface = "bold", size = 3.5) +
  scale_fill_manual(values = c("Only on our list" = "#6B2D3E",
                               "Only on Law's list" = "#E0B07A"),
                    labels = c("Only on our list (287)", "Only on Law's list (287)"),
                    name = NULL) +
  scale_y_continuous(limits = c(0, 105), breaks = seq(0, 100, 25)) +
  labs(x = NULL, y = "Median percentile among all members") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", panel.grid.minor = element_blank())
