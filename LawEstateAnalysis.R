library(tidyverse)   # loads dplyr, readr, ggplot2, lubridate, etc.
library(readxl)      # for Excel files
install.packages("janitor")
library(janitor)     # for clean_names()

members <- Wine_Analysis_before_collapse |>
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
write_rds(members, "~/Downloads/members_clean.rds")
#if you want to save it

# ============================================================
# Law Estate – Member Segmentation (run AFTER LawEstateAnalysis.R)
# Uses: members (with score, profile_score, lifetime_score)
# ============================================================
library(tidyverse)
library(scales)

ref_date <- as_date("2026-07-31")   # same end-of-data date as the main script

# ---------- 1. Build segment columns ----------
seg <- members |>
  filter(!is.na(score)) |>                     # drop the blank Excel rows
  mutate(
    # --- Age ---
    age = floor(as.numeric(ref_date - birth_date) / 365.25),
    age_group = cut(age,
                    breaks = c(-Inf, 39, 54, 64, 74, Inf),
                    labels = c("Under 40", "40-54", "55-64", "65-74", "75+")),
    
    # --- Geography (Law Estate is in Paso Robles, SLO County) ---
    zip5 = str_pad(str_sub(as.character(zip), 1, 5), 5, pad = "0"),
    zip3 = as.numeric(str_sub(zip5, 1, 3)),
    geography = case_when(
      is.na(zip3)                ~ NA_character_,
      zip3 == 934                ~ "Local (SLO County)",
      between(zip3, 900, 961)    ~ "Nearby (Rest of CA)",
      TRUE                       ~ "Out of State"
    ),
    geography = factor(geography,
                       levels = c("Local (SLO County)", "Nearby (Rest of CA)", "Out of State")),
    
    # --- Club type ---
    club_type = case_when(
      str_detect(club, regex("waitlist", ignore_case = TRUE))       ~ "Waitlist",
      str_detect(club, regex("allocation", ignore_case = TRUE))     ~ "Allocation",
      str_detect(club, regex("grandfathered", ignore_case = TRUE))  ~ "Grandfathered",
      str_detect(club, regex("12", ignore_case = TRUE))             ~ "12-Bottle",
      str_detect(club, regex("6", ignore_case = TRUE))              ~ "6-Bottle",
      TRUE                                                          ~ "Other"
    )
  )

# Quick sanity checks
count(seg, age_group)
count(seg, geography)
count(seg, club_type)

# ---------- 2. Segment summary table ----------
seg_summary <- seg |>
  filter(!is.na(age_group), !is.na(geography)) |>
  group_by(age_group, geography) |>
  summarise(
    members        = n(),
    avg_score      = mean(score, na.rm = TRUE),
    avg_profile    = mean(profile_score, na.rm = TRUE),
    avg_lifetime   = mean(lifetime_score, na.rm = TRUE),
    pct_cancelled  = mean(true_status == "Cancelled", na.rm = TRUE),
    .groups = "drop"
  )

seg_summary |> arrange(desc(avg_score)) |> print(n = Inf)

# ---------- 3. VISUAL 1: Heatmap – Age x Geography ----------
# Where are the highest-value members? (number in each tile = member count)
ggplot(seg_summary, aes(x = geography, y = age_group, fill = avg_score)) +
  geom_tile(color = "white", linewidth = 1) +
  geom_text(aes(label = paste0(round(avg_score), "\n(n=", members, ")")),
            size = 3.5, color = "white", fontface = "bold") +
  scale_fill_gradient(low = "#C9A9B5", high = "#5C1A33", name = "Avg Score") +
  labs(
    title    = "Member Value by Age and Location",
    subtitle = "Average overall score; tile label shows score and member count",
    x = NULL, y = "Age Group"
  ) +
  theme_minimal(base_size = 13) +
  theme(panel.grid = element_blank(),
        plot.title = element_text(face = "bold"))

ggsave("~/Downloads/heatmap_age_geo.png", width = 9, height = 6, dpi = 300)

# ---------- 4. VISUAL 2: Profile vs Lifetime quadrant ----------
# Each bubble = one segment. Top-right = high current value AND long-term value.
# Top-left = strong lifetime history but slipping now (retention risk).
# Bottom-right = newer high spenders (grow these).
quad <- seg |>
  filter(!is.na(age_group)) |>
  group_by(age_group, club_type) |>
  summarise(
    members      = n(),
    avg_profile  = mean(profile_score, na.rm = TRUE),
    avg_lifetime = mean(lifetime_score, na.rm = TRUE),
    .groups = "drop"
  ) |>
  filter(members >= 25)          # hide tiny segments so the chart isn't noisy

mid_p <- mean(seg$profile_score,  na.rm = TRUE)
mid_l <- mean(seg$lifetime_score, na.rm = TRUE)

ggplot(quad, aes(x = avg_profile, y = avg_lifetime,
                 size = members, color = club_type)) +
  geom_vline(xintercept = mid_p, linetype = "dashed", color = "grey50") +
  geom_hline(yintercept = mid_l, linetype = "dashed", color = "grey50") +
  geom_point(alpha = 0.8) +
  geom_text(aes(label = age_group), size = 3, color = "black", vjust = -1.4,
            show.legend = FALSE) +
  annotate("text", x = Inf, y = Inf,  label = "Champions",      hjust = 1.1, vjust = 1.5, fontface = "bold") +
  annotate("text", x = -Inf, y = Inf, label = "Loyal but Fading", hjust = -0.1, vjust = 1.5, fontface = "bold") +
  annotate("text", x = Inf, y = -Inf, label = "Rising Stars",   hjust = 1.1, vjust = -1, fontface = "bold") +
  annotate("text", x = -Inf, y = -Inf, label = "Low Engagement", hjust = -0.1, vjust = -1, fontface = "bold") +
  scale_size_continuous(range = c(3, 14), name = "Members") +
  labs(
    title    = "Current vs. Lifetime Value by Segment",
    subtitle = "Profile score = current value | Lifetime score = long-term value | dashed lines = overall average",
    x = "Avg Profile Score", y = "Avg Lifetime Score", color = "Club Type"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

ggsave("~/Downloads/quadrant_segments.png", width = 10, height = 7, dpi = 300)

# ---------- 5. VISUAL 3 (optional): Score distribution by geography ----------
seg |>
  filter(!is.na(geography)) |>
  ggplot(aes(x = geography, y = score, fill = geography)) +
  geom_boxplot(alpha = 0.8, outlier.alpha = 0.2, show.legend = FALSE) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 4, color = "black") +
  scale_fill_manual(values = c("#5C1A33", "#9C4A6A", "#C9A9B5")) +
  labs(title = "Score Distribution by Location",
       subtitle = "Diamond = mean", x = NULL, y = "Overall Score") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

# ============================================================
# Heatmaps: Overall, Profile, and Lifetime Score by Age x Location
# Run after LawEstateSegments.R (uses the `seg` data frame)
# ============================================================

# ---------- 1. Reusable heatmap function ----------
make_heatmap <- function(data, score_col, plot_title, plot_subtitle, file_name) {
  
  summary_df <- data |>
    filter(!is.na(age_group), !is.na(geography)) |>
    group_by(age_group, geography) |>
    summarise(
      members   = n(),
      avg_value = mean({{ score_col }}, na.rm = TRUE),
      .groups = "drop"
    ) |>
    # white text on dark tiles, dark text on light tiles
    mutate(text_color = if_else(avg_value >= median(avg_value), "white", "grey20"))
  
  p <- ggplot(summary_df, aes(x = geography, y = age_group, fill = avg_value)) +
    geom_tile(color = "white", linewidth = 1) +
    geom_text(aes(label = paste0(round(avg_value), "\n(n=", members, ")"),
                  color = text_color),
              size = 3.5, fontface = "bold") +
    scale_color_identity() +
    scale_fill_distiller(palette = "YlOrRd", direction = 1, name = "Avg Score") +
    labs(title = plot_title, subtitle = plot_subtitle,
         x = NULL, y = "Age Group") +
    theme_minimal(base_size = 13) +
    theme(panel.grid = element_blank(),
          plot.title = element_text(face = "bold"))
  
  ggsave(file.path("~/Downloads", file_name), p, width = 9, height = 6, dpi = 300)
  p
}

# ---------- 2. Overall score ----------
make_heatmap(
  seg, score,
  plot_title    = "Overall Member Value by Age and Location",
  plot_subtitle = "Average Current score (all six components); tile shows score and member count",
  file_name     = "heatmap_overall_score.png"
)

# ---------- 3. Profile score ----------
make_heatmap(
  seg, profile_score,
  plot_title    = "Annual Member Value by Age and Location",
  plot_subtitle = "Average profile score (annual spend, frequency, engagement); tile shows score and member count",
  file_name     = "heatmap_profile_score.png"
)

# ---------- 4. Lifetime score ----------
make_heatmap(
  seg, lifetime_score,
  plot_title    = "Lifetime Member Value by Age and Location",
  plot_subtitle = "Average lifetime score (total spend, tenure, frequency); tile shows score and member count",
  file_name     = "heatmap_lifetime_score.png"
)
# ============================================================
# Heatmap: Combined Score by Age x Location
# Combined = average of Overall (current), Profile, and Lifetime scores
# Run after LawEstateAnalysis.R and LawEstateSegments.R
# ============================================================
library(tidyverse)

if (!exists("seg")) stop("Run LawEstateAnalysis.R and LawEstateSegments.R first to create `seg`.")

# ---------- 1. Combined score for each member ----------
seg <- seg |>
  mutate(
    combined_score = rowMeans(cbind(score, profile_score, lifetime_score),
                              na.rm = TRUE)
  )

# ---------- 2. Average by age x location ----------
combined_summary <- seg |>
  filter(!is.na(age_group), !is.na(geography)) |>
  group_by(age_group, geography) |>
  summarise(
    members      = n(),
    avg_combined = mean(combined_score, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(text_color = if_else(avg_combined >= median(avg_combined),
                              "white", "grey20"))

# ---------- 3. Heatmap ----------
p <- ggplot(combined_summary,
            aes(x = geography, y = age_group, fill = avg_combined)) +
  geom_tile(color = "white", linewidth = 1) +
  geom_text(aes(label = paste0(round(avg_combined), "\n(n=", members, ")"),
                color = text_color),
            size = 3.5, fontface = "bold") +
  scale_color_identity() +
  scale_fill_distiller(palette = "YlOrRd", direction = 1,
                       name = "Combined\nScore") +
  labs(
    title    = "Combined Member Value by Age and Location",
    subtitle = "Combined Score = (Current Score + Profile Score + Lifetime Score) / 3",
    caption  = paste(
      "Current = all six scoring components  |  Profile = annual spend, frequency, engagement",
      "|  Lifetime = total spend, tenure, frequency",
      "\nEach tile shows the average combined score and the number of members in that group."
    ),
    x = NULL, y = "Age Group"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid    = element_blank(),
    plot.title    = element_text(face = "bold"),
    plot.subtitle = element_text(face = "italic"),
    plot.caption  = element_text(hjust = 0, size = 9, color = "grey30")
  )

print(p)

ggsave("~/Downloads/heatmap_combined_score.png", p, width = 10, height = 6.5, dpi = 300)

# ============================================================
# Boxplot: Combined Score Distribution by Location
# Combined = average of Overall (current), Profile, and Lifetime scores
# Run after LawEstateAnalysis.R and LawEstateSegments.R
# ============================================================
library(tidyverse)

if (!exists("seg")) stop("Run LawEstateAnalysis.R and LawEstateSegments.R first to create `seg`.")

# ---------- 1. Combined score for each member ----------
seg <- seg |>
  mutate(
    combined_score = rowMeans(cbind(score, profile_score, lifetime_score),
                              na.rm = TRUE)
  )

# ---------- 2. Add member counts to the location labels ----------
box_data <- seg |>
  filter(!is.na(geography)) |>
  add_count(geography) |>
  mutate(geo_label = paste0(geography, "\n(n = ", scales::comma(n), ")"),
         geo_label = fct_reorder(geo_label, as.numeric(geography)))

# ---------- 3. Boxplot ----------
p <- ggplot(box_data, aes(x = geo_label, y = combined_score, fill = geography)) +
  geom_boxplot(alpha = 0.85, outlier.alpha = 0.3, show.legend = FALSE) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 4,
               color = "black", show.legend = FALSE) +
  scale_fill_manual(values = c("#B2182B", "#F4A261", "#F9D77E")) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(
    title    = "Combined Score Distribution by Location",
    subtitle = "Combined Score = (Current Score + Profile Score + Lifetime Score) / 3   |   Diamond = mean",
    caption  = paste(
      "Current = all six scoring components  |  Profile = annual spend, frequency, engagement",
      "|  Lifetime = total spend, tenure, frequency"
    ),
    x = NULL, y = "Combined Score"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title    = element_text(face = "bold"),
    plot.subtitle = element_text(face = "italic"),
    plot.caption  = element_text(hjust = 0, size = 9, color = "grey30")
  )

print(p)

ggsave("~/Downloads/boxplot_combined_score.png", p, width = 10, height = 6.5, dpi = 300)








# ============================================================
# Boxplots: Current, Profile, and Lifetime Score by Location
# One panel per score, one box per location
# Run after the segmentation section of LawEstateAnalysis.R (uses `seg`)
# ============================================================
library(tidyverse)

if (!exists("seg")) stop("Run the segmentation section of LawEstateAnalysis.R first to create `seg`.")

# ---------- 1. Reshape: one row per member per score ----------
score_long <- seg |>
  filter(!is.na(geography)) |>
  select(geography, score, profile_score, lifetime_score) |>
  pivot_longer(c(score, profile_score, lifetime_score),
               names_to = "score_type", values_to = "value") |>
  filter(!is.na(value)) |>
  mutate(
    score_type = recode(score_type,
                        score          = "Current",
                        profile_score  = "Profile",
                        lifetime_score = "Lifetime"),
    score_type = factor(score_type, levels = c("Current", "Profile", "Lifetime")),
    region = recode(geography,
                    "Local (SLO County)"  = "Local",
                    "Nearby (Rest of CA)" = "Rest\nof CA",
                    "Out of State"        = "Out of\nstate")
  )

# Means for the diamond labels
score_means <- score_long |>
  group_by(score_type, region) |>
  summarise(mean_value = mean(value), .groups = "drop")

# ---------- 2. Faceted boxplot ----------
p <- ggplot(score_long, aes(x = region, y = value, fill = region)) +
  geom_boxplot(alpha = 0.85, outlier.alpha = 0.3, width = 0.65,
               show.legend = FALSE) +
  geom_point(data = score_means, aes(y = mean_value),
             shape = 18, size = 4, color = "black", show.legend = FALSE) +
  geom_text(data = score_means, aes(y = mean_value, label = round(mean_value)),
            nudge_x = 0.42, size = 3.5, fontface = "bold") +
  facet_wrap(~ score_type, nrow = 1) +
  scale_fill_manual(values = c("#B2182B", "#F4A261", "#F9D77E")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25)) +
  labs(
    title    = "Members farther away score lower on every measure",
    subtitle = "Member score (0–100) by region   |   Diamond and number = mean",
    caption  = paste(
      "Current = all six scoring components  |  Profile = annual spend, frequency, engagement",
      "|  Lifetime = total spend, tenure, frequency"
    ),
    x = NULL, y = "Score"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title         = element_text(face = "bold", size = 16),
    strip.text         = element_text(face = "bold", size = 14),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    panel.spacing      = unit(1.5, "lines"),
    plot.caption       = element_text(hjust = 0, size = 9, color = "grey30")
  )

print(p)

ggsave("~/Downloads/boxplot_scores_by_location.png", p, width = 11, height = 6, dpi = 300)




# ============================================================
# Boxplots: Current, Profile, and Lifetime Score by Location
# One panel per score, one box per location
# Run after the segmentation section of LawEstateAnalysis.R (uses `seg`)
# ============================================================
library(tidyverse)

if (!exists("seg")) stop("Run the segmentation section of LawEstateAnalysis.R first to create `seg`.")

# ---------- 1. Reshape: one row per member per score ----------
score_long <- seg |>
  filter(!is.na(geography)) |>
  select(geography, score, profile_score, lifetime_score) |>
  pivot_longer(c(score, profile_score, lifetime_score),
               names_to = "score_type", values_to = "value") |>
  filter(!is.na(value)) |>
  mutate(
    score_type = case_when(
      score_type == "score"          ~ "Current",
      score_type == "profile_score"  ~ "Profile",
      score_type == "lifetime_score" ~ "Lifetime"
    ),
    score_type = factor(score_type, levels = c("Current", "Profile", "Lifetime")),
    region = case_when(
      geography == "Local (SLO County)"  ~ "Local",
      geography == "Nearby (Rest of CA)" ~ "Rest\nof CA",
      geography == "Out of State"        ~ "Out of\nstate"
    ),
    region = factor(region, levels = c("Local", "Rest\nof CA", "Out of\nstate"))
  )

# Means for the diamond labels
score_means <- score_long |>
  group_by(score_type, region) |>
  summarise(mean_value = mean(value), .groups = "drop")

# ---------- 2. Faceted boxplot ----------
p <- ggplot(score_long, aes(x = region, y = value, fill = region)) +
  geom_boxplot(alpha = 0.85, outlier.alpha = 0.3, width = 0.65,
               show.legend = FALSE) +
  geom_point(data = score_means, aes(y = mean_value),
             shape = 18, size = 4, color = "black", show.legend = FALSE) +
  geom_text(data = score_means, aes(y = mean_value, label = round(mean_value)),
            nudge_x = 0.42, size = 3.5, fontface = "bold") +
  facet_wrap(~ score_type, nrow = 1) +
  scale_fill_manual(values = c("#B2182B", "#F4A261", "#F9D77E")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25)) +
  labs(
    title    = "Members farther away score lower on every measure",
    subtitle = "Member score (0–100) by region   |   Diamond and number = mean",
    caption  = paste(
      "Current = all six scoring components  |  Profile = annual spend, frequency, engagement",
      "|  Lifetime = total spend, tenure, frequency"
    ),
    x = NULL, y = "Score"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title         = element_text(face = "bold", size = 16),
    strip.text         = element_text(face = "bold", size = 14),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    panel.spacing      = unit(1.5, "lines"),
    plot.caption       = element_text(hjust = 0, size = 9, color = "grey30")
  )

print(p)

ggsave("~/Downloads/boxplot_scores_by_location.png", p, width = 11, height = 6, dpi = 300)

# ============================================================
# Heatmaps by Age Group only (no location)
# One heatmap each for Current, Profile, and Lifetime score
# Run after the segmentation section of LawEstateAnalysis.R (uses `seg`)
# ============================================================
library(tidyverse)

if (!exists("seg")) stop("Run the segmentation section of LawEstateAnalysis.R first to create `seg`.")

# ---------- 1. Reusable function ----------
make_age_heatmap <- function(data, score_col, score_name, score_desc, file_name) {
  
  summary_df <- data |>
    filter(!is.na(age_group)) |>
    group_by(age_group) |>
    summarise(
      members   = n(),
      avg_value = mean({{ score_col }}, na.rm = TRUE),
      .groups = "drop"
    ) |>
    # white text on dark tiles, dark text on light tiles
    mutate(text_color = if_else(avg_value >= median(avg_value), "white", "grey20"))
  
  p <- ggplot(summary_df, aes(x = age_group, y = 1, fill = avg_value)) +
    geom_tile(color = "white", linewidth = 1.5) +
    geom_text(aes(label = paste0(round(avg_value), "\n(n=", scales::comma(members), ")"),
                  color = text_color),
              size = 4.5, fontface = "bold") +
    scale_color_identity() +
    scale_fill_distiller(palette = "YlOrRd", direction = 1,
                         name = paste0(score_name, "\nScore")) +
    labs(
      title    = paste(score_name, "Score by Age Group"),
      subtitle = paste0(score_name, " Score = ", score_desc,
                        "   |   Tile shows average score and member count"),
      x = "Age Group", y = NULL
    ) +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid    = element_blank(),
      axis.text.y   = element_blank(),
      plot.title    = element_text(face = "bold"),
      plot.subtitle = element_text(face = "italic")
    )
  
  print(p)
  ggsave(file.path("~/Downloads", file_name), p, width = 10, height = 3.5, dpi = 300)
  invisible(p)
}

# ---------- 2. Current score ----------
make_age_heatmap(
  seg, score,
  score_name = "Current",
  score_desc = "all six scoring components",
  file_name  = "heatmap_age_current.png"
)

# ---------- 3. Profile score ----------
make_age_heatmap(
  seg, profile_score,
  score_name = "Profile",
  score_desc = "annual spend, frequency, engagement",
  file_name  = "heatmap_age_profile.png"
)

# ---------- 4. Lifetime score ----------
make_age_heatmap(
  seg, lifetime_score,
  score_name = "Lifetime",
  score_desc = "total spend, tenure, frequency",
  file_name  = "heatmap_age_lifetime.png"
)


# ============================================================
# Boxplots: Current, Lifetime, and Profile Score by Age Group
# One panel per score, one horizontal box per age group
# Run after the segmentation section of LawEstateAnalysis.R (uses `seg`)
# ============================================================
library(tidyverse)

if (!exists("seg")) stop("Run the segmentation section of LawEstateAnalysis.R first to create `seg`.")

# ---------- 1. Reshape: one row per member per score ----------
age_long <- seg |>
  filter(!is.na(age_group)) |>
  select(age_group, score, profile_score, lifetime_score) |>
  pivot_longer(c(score, lifetime_score, profile_score),
               names_to = "score_type", values_to = "value") |>
  filter(!is.na(value)) |>
  mutate(
    score_type = case_when(
      score_type == "score"          ~ "Current Score",
      score_type == "lifetime_score" ~ "Lifetime Score",
      score_type == "profile_score"  ~ "Profile Score"
    ),
    score_type = factor(score_type,
                        levels = c("Current Score", "Lifetime Score", "Profile Score")),
    age_group = fct_rev(age_group)          # youngest at the top
  )

# Member counts for the y-axis labels
age_counts <- seg |>
  filter(!is.na(age_group)) |>
  count(age_group)

age_labels <- setNames(
  paste0(age_counts$age_group, "\n(n = ", scales::comma(age_counts$n), ")"),
  age_counts$age_group
)

# ---------- 2. Faceted horizontal boxplot ----------
p <- ggplot(age_long, aes(x = value, y = age_group, fill = age_group)) +
  geom_boxplot(width = 0.6, outlier.alpha = 0.3, outlier.color = "grey50",
               show.legend = FALSE) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 2.8,
               fill = "white", color = "black", show.legend = FALSE) +
  facet_wrap(~ score_type, nrow = 1) +
  scale_fill_manual(values = c(
    "Under 40" = "#FED976",
    "40-54"    = "#FEB24C",
    "55-64"    = "#FD8D3C",
    "65-74"    = "#E31A1C",
    "75+"      = "#B10026"
  )) +
  scale_y_discrete(labels = age_labels) +
  scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 25)) +
  labs(
    title    = "Score distribution by age group",
    subtitle = "Current and cancelled members. Diamond = mean",
    x = "Score (0-100)", y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.spacing      = unit(1.2, "lines"),
    strip.text         = element_text(size = 11),
    plot.title         = element_text(size = 15)
  )

print(p)

ggsave("~/Downloads/boxplot_scores_by_age.png", p, width = 11, height = 7, dpi = 300)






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

