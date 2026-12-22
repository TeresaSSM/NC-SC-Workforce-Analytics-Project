setwd("C:/Users/teres/Desktop/Files/Data work/Workforce analysis")
library(tidyverse)
library(lubridate)
library(patchwork)
library(gt)
library(gtExtras)

DEW_raw<-read.csv("SC_NC_ETA203.csv")
summary(DEW_raw)

#Main question: What industries were most highly impacted by the pandemic?
#Subquestion: Have these industries recovered evenly?

## Data Cleaning and Formatting ##

#Filter to dates of interest and create date category (Pre-Pandemic, Pandemic, Post-Pandemic)
DEW_clean<-DEW_raw%>%
  mutate(rptdate = mdy(rptdate))%>%
  filter(population == "P",
    rptdate >= as.Date("2017-01-01"),
    rptdate <= as.Date("2025-04-30")) %>%
  mutate(period = case_when(
      rptdate < as.Date("2020-03-01") ~ "Pre-pandemic",
      rptdate < as.Date("2023-05-01") ~ "Pandemic",
      TRUE ~ "Post-pandemic"))
# Verify counts; 100 months of data per state
DEW_clean%>%
  count(st)  

# Verify that there are no duplicates
DEW_clean%>%
  count(st, rptdate) %>%
  filter(n > 1)

# Pivot from wide to long; excluding data points where industry is unknown
colnames(DEW_clean)

industry_cols <- c("agriculture", "mining", "utilities", "construction", "manufacturing",
  "wholesale", "retail", "tranportation", "information", "finance",
  "real_estate", "prof_sci_tech", "mgmt_companies", "admin_support",
  "education", "healthcare", "arts_ent", "accom_food", "public_admin")
  
DEW_long<- DEW_clean%>%
  pivot_longer(cols = all_of(industry_cols),
  names_to = "industry",
  values_to = "monthly_count")%>%
  mutate(industry = recode(industry, "tranportation" = "transportation"))

# Fig 1: Overview plot showing the insured unemployment claims over time
DEW_long %>%
  group_by(st, rptdate, period) %>%
  summarise(total_claims = sum(monthly_count, na.rm = TRUE), .groups = "drop") %>%
  ggplot(aes(x = rptdate, y = total_claims, color = st)) +
  geom_line(linewidth = 1.5) +
  labs(title = "Monthly Insured Unemployment: NC vs. SC",
    subtitle = "Summed across all categories (2017–2025)",
    x = NULL, y = "Monthly claims", color = "State") +
  scale_color_manual(values = c("NC"= "#BF0A30", "SC" = "#002868"))+
  scale_y_continuous(labels = scales::label_comma()) +
  theme_minimal()

## Establish objects for downstream ##

industry_averages <- DEW_long %>%
  group_by(st, industry, period) %>%
  summarise( avg_monthly_count = mean(monthly_count),
    .groups = "drop")

industry_comparison <- industry_averages %>%
  pivot_wider(names_from = period,
    values_from = avg_monthly_count)

industry_comparison <- industry_comparison %>%
  mutate(pandemic_change_pct =
      (Pandemic - `Pre-pandemic`) / `Pre-pandemic` * 100,
    
    post_vs_baseline_pct =
      (`Post-pandemic` - `Pre-pandemic`) /
      `Pre-pandemic` * 100)

## Q1: Which industries changed the most during the pandemic? 
top_10_impacted_industries_list <- industry_comparison %>%
  group_by(st) %>%
  slice_max(order_by = pandemic_change_pct,
    n = 10,
    with_ties = FALSE) %>%
  pull(industry) %>%
  unique()

top_impacted<-industry_comparison %>%
  filter(industry %in% top_10_impacted_industries_list) %>%
  arrange(industry, st)

## Q2: Which industries experienced the most recovery (return to baseline)?
industry_comparison %>%
  mutate(distance_from_baseline = abs(post_vs_baseline_pct)) %>%
  arrange(distance_from_baseline) %>%
  select(st,
    industry,
    post_vs_baseline_pct)

## Fig 2: Which industries were most impacted? ##

top_impacted %>%
  mutate(industry = reorder(industry, pandemic_change_pct, FUN = max)) %>%
  ggplot(aes(x = pandemic_change_pct, y = industry, color = st)) +
  geom_line(aes(group = industry), color = "gray75", linewidth = 1) +
  geom_point(size = 3) +
  scale_x_continuous(labels = function(x) paste0(x, "%")) +
  labs(title = "Industries Most Highly Impacted in NC and SC",
    x = "% Change",
    y = NULL,
    color = "State") +
  scale_color_manual(values = c("NC"= "#BF0A30", "SC" = "#002868"))+
  theme_minimal()


## Fig 3: Which industries recovered the most? ##
industry_comparison%>%
  ggplot(  aes(x = reorder(industry, post_vs_baseline_pct),
    y = post_vs_baseline_pct,
    fill = st)) +
  geom_col(position = "dodge") +
  coord_flip() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Post-Pandemic Insured Unemployment vs. Baseline",
    subtitle = "Percentage difference from pre-pandemic average",
    x = "Industry",
    y = "Difference from baseline (%)",
    fill = "State") +
  scale_fill_manual(values = c("NC"= "#BF0A30", "SC" = "#002868"))+
  theme_minimal()
