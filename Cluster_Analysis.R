### K-Means ###-------


library(tidyverse); library(readxl); library(janitor); library(scales)

members <- members |>
  mutate(club_type = case_when(
    str_detect(club, regex("black", ignore_case = TRUE)) ~ "Black Label",
    str_detect(club, regex("white", ignore_case = TRUE)) ~ "White Label",
    str_detect(club, regex("grandfathered", ignore_case = TRUE)) ~ "Grandfathered",
    TRUE ~ "Unknown"))

km_data <- members |>
  filter(number_orders > 0, club_type != "Unknown") |>#keeps members with at least one order
  mutate(orders_per_year = number_orders / customer_years) |>
  filter(annual_spend_as_customer>=0) |>
  select(customer_number, club_type, left, score, profile_score, lifetime_score,
         annual_spend_as_customer, orders_per_year, customer_years, p_engagement) |>
  drop_na(annual_spend_as_customer, orders_per_year, customer_years, p_engagement)

nrow(km_data)

#scale everything 
km_input <- km_data |>
  transmute(spend   = log1p(annual_spend_as_customer),
            orders  = log1p(orders_per_year),
            years   = customer_years,
            engage  = p_engagement) |>
  scale()

#choose how many clusters
set.seed(42)
elbow <- tibble(k = 2:8) |>
  mutate(within_ss = map_dbl(k, ~ kmeans(km_input, centers = .x, nstart = 25)$tot.withinss))

ggplot(elbow, aes(k, within_ss)) +
  geom_line(linewidth = 1, color = "#99000D") +
  geom_point(size = 3, color = "#99000D") +
  scale_x_continuous(breaks = 2:8) +
  labs(title = "Elbow plot: where adding clusters stops helping much",
       x = "Number of clusters (k)", y = "Within-cluster spread") +
  theme_minimal(base_size = 13)

#the elbow = 5 because up to 5 each cluster helps a lot but after 5 the drops are pretty small
set.seed(42)
k <- 5
km <- kmeans(km_input, centers = k, nstart = 25)

km_data <- km_data |> mutate(cluster = factor(km$cluster))
count(km_data, cluster)

# ---------- 5. Describe each cluster ----------
cluster_profile <- km_data |>
  group_by(cluster) |>
  summarise(members        = n(),
            median_spend   = median(annual_spend_as_customer),
            orders_per_yr  = median(orders_per_year),
            median_years   = median(customer_years),
            engagement     = mean(p_engagement),
            profile_score  = mean(profile_score, na.rm = TRUE),
            lifetime_score = mean(lifetime_score, na.rm = TRUE),
            cancel_rate    = mean(left == 1, na.rm = TRUE),
            share_black    = mean(club_type == "Black Label"))
cluster_profile

# ---------- 6. Chart: how each cluster differs from average ----------
km_data |>
  bind_cols(as_tibble(km_input)) |>
  group_by(cluster) |>
  summarise(across(c(spend, orders, years, engage), mean)) |>
  pivot_longer(-cluster, names_to = "measure", values_to = "vs_average") |>
  mutate(measure = recode(measure, spend = "Spend per year", orders = "Orders per year",
                          years = "Years as customer", engage = "Engagement")) |>
  ggplot(aes(x = measure, y = vs_average, fill = vs_average > 0)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  geom_hline(yintercept = 0, color = "grey40") +
  facet_wrap(~ cluster, labeller = label_both) +
  scale_fill_manual(values = c(`TRUE` = "#99000D", `FALSE` = "#FEB24C")) +
  labs(title = "How each cluster differs from the average member",
       subtitle = "0 is the average member",
       x = NULL, y = "Std. deviations from average") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1),
        panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold"), plot.title.position = "plot")

# ---------- 7. Same score, different cluster ----------
profile_score_clusters <- km_data |>
  mutate(profile_band = cut(profile_score, c(-1, 20, 40, 60, 80, 100),
                            labels = c("0–20", "21–40", "41–60", "61–80", "81–100"))) |>
  count(profile_band, cluster) |>
  pivot_wider(names_from = cluster, values_from = n, names_prefix = "cluster_", values_fill = 0)



library(tidyverse); library(scales)

# 1. Your cluster names (edit these to whatever you named them)
cluster_names <- c("1" = "Engaged big spenders",
                   "2" = "Engaged newcomers",
                   "3" = "Loyal veterans",
                   "4" = "Fading members",
                   "5" = "Quiet buyers")

# 2. Reshape the profile table for the chart
heat <- cluster_profile |>
  mutate(name = paste0(cluster, ". ", cluster_names[as.character(cluster)])) |>
  select(name,
         `Profile score`     = profile_score,
         `Spend per year`    = median_spend,
         `Orders per year`   = orders_per_yr,
         `Years as customer` = median_years,
         Engagement          = engagement) |>
  pivot_longer(-name, names_to = "measure", values_to = "value") |>
  group_by(measure) |>
  mutate(shade = rescale(value)) |>          # 0 = lowest in that column, 1 = highest
  ungroup() |>
  mutate(label = case_when(
    measure == "Spend per year"    ~ dollar(value, accuracy = 1),
    measure == "Engagement"        ~ percent(value, accuracy = 1),
    measure == "Profile score"     ~ as.character(round(value)),
    TRUE                           ~ as.character(round(value, 1))),
    measure = factor(measure, levels = c("Profile score", "Spend per year", "Orders per year",
                                         "Years as customer", "Engagement")),
    name = fct_rev(factor(name)))


# 3. Draw it
ggplot(heat, aes(x = measure, y = name, fill = shade)) +
  geom_tile(color = "white", linewidth = 2) +
  geom_text(aes(label = label, color = shade > 0.6), size = 4.5, fontface = "bold",
            show.legend = FALSE) +
  scale_fill_gradient(low = "#FFF3D6", high = "#99000D",
                      breaks = c(0, 1), labels = c("Lowest group", "Highest group"),
                      name = NULL,
                      guide = guide_colorbar(barwidth = unit(8, "cm"), barheight = unit(0.4, "cm"),
                                             ticks = FALSE)) +
  scale_color_manual(values = c(`TRUE` = "white", `FALSE` = "#3B0F1C")) +
  scale_x_discrete(position = "top") +
  labs(title = "Five kinds of members",
       subtitle = "Typical member in each group",
       x = NULL, y = NULL) +
  theme_minimal(base_size = 13) +
  theme(panel.grid = element_blank(),
        legend.position = "bottom",
        legend.text = element_text(size = 10.5, color = "grey30"),
        axis.text.x = element_text(face = "bold", color = "#3B0F1C"),
        axis.text.y = element_text(size = 12.5, color = "#3B0F1C"),
        plot.title = element_text(face = "bold", size = 16),
        plot.title.position = "plot")



ggplot(heat, aes(x = measure, y = name, fill = shade)) +
  geom_tile(color = "white", linewidth = 2) +
  geom_text(aes(label = label, color = shade > 0.6), size = 4.5, fontface = "bold",
            show.legend = FALSE) +
  scale_fill_gradient(low = "#FFF3D6", high = "#99000D",
                      breaks = c(0, 1), labels = c("Lowest group", "Highest group"),
                      name = NULL,
                      guide = guide_colorbar(barwidth = unit(8, "cm"), barheight = unit(0.4, "cm"),
                                             ticks = FALSE)) +
  scale_color_manual(values = c(`TRUE` = "white", `FALSE` = "#3B0F1C")) +
  scale_x_discrete(position = "top") +
  labs(title = "Five kinds of members",
       subtitle = "Typical member in each group",
       x = NULL, y = NULL) +
  theme_minimal(base_size = 13) +
  theme(panel.grid = element_blank(),
        legend.position = "bottom",
        legend.text = element_text(size = 10.5, color = "grey30"),
        axis.text.x = element_text(face = "bold", color = "#3B0F1C"),
        axis.text.y = element_text(size = 12.5, color = "#3B0F1C"),
        plot.title = element_text(face = "bold", size = 16),
        plot.title.position = "plot")

#Ridge plot  
library(ggridges)

cluster_names <- c("1" = "Engaged big spenders", "2" = "Engaged newcomers",
                   "3" = "Loyal veterans", "4" = "Fading members", "5" = "Quiet buyers")

ridge_data <- km_data |>
  mutate(name = cluster_names[as.character(cluster)],
         name = fct_reorder(name, profile_score, median))   # lowest median at the bottom

medians <- ridge_data |>
  group_by(name) |>
  summarise(med = median(profile_score, na.rm = TRUE))

ggplot(ridge_data, aes(x = profile_score, y = name, fill = name)) +
  geom_density_ridges(scale = 1.6, color = "white", linewidth = 0.6, alpha = 0.9,
                      quantile_lines = TRUE, quantiles = 2,          # line at the median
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
       subtitle = "Distribution of Profile score within each cluster. Line = median",
       x = "Profile score (0–100)", y = NULL) +
  theme_minimal(base_size = 13) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        axis.text.y = element_text(face = "bold", color = "#3B0F1C", vjust = 0),
        plot.title = element_text(face = "bold", color = "#3B0F1C"),
        plot.title.position = "plot",
        plot.margin = margin(15, 90, 10, 10))   # room on the right for the median labels





