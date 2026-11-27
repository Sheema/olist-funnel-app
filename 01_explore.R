# ------------------------------------------------------------
# Olist Marketing Funnel – data exploration
# Author: Sheema
# Purpose: load the two Olist files and check data quality
# ------------------------------------------------------------

# Step 1: load the package and read the two files
library(dplyr)

setwd("/cloud/project/olist-funnel-app")   # change this to wherever your folder is

leads <- read.csv("data/olist_marketing_qualified_leads_dataset.csv",
                  stringsAsFactors = FALSE)
deals <- read.csv("data/olist_closed_deals_dataset.csv",
                  stringsAsFactors = FALSE)

dim(leads)
dim(deals)
head(leads)

# Step 2: look inside the closed deals
str(deals)

# How complete is each column? (% of rows that are filled in)
filled <- sapply(deals, function(x) mean(!is.na(x) & x != ""))
round(filled * 100)

# Step 3: drop the mostly-empty columns
deals <- deals %>%
  select(-has_company, -has_gtin, -average_stock, -declared_product_catalog_size)

dim(deals)

# What share of declared revenue values are exactly 0?
mean(deals$declared_monthly_revenue == 0)

# drop declared revenue (95% zeros = not reported)
deals <- deals %>%
  select(-declared_monthly_revenue)


# Step 4: join the leads and deals into one table
funnel <- leads %>%
  left_join(deals, by = "mql_id") %>%
  mutate(converted = !is.na(won_date))

dim(funnel)
table(funnel$converted)

# which marketing channels bring leads that actually convert?
# Step 5: conversion rate by lead origin
funnel %>%
  group_by(origin) %>%
  summarise(leads = n(),
            won   = sum(converted),
            rate  = round(mean(converted) * 100, 1)) %>%
  arrange(desc(rate))

# Step 6: tidy the origin column
funnel <- funnel %>%
  mutate(origin = ifelse(origin == "", "unknown", origin),
         origin = ifelse(origin %in% c("display", "other_publicities", "other"),
                         "other", origin))

# Re-run the conversion table
funnel %>%
  group_by(origin) %>%
  summarise(leads = n(),
            won   = sum(converted),
            rate  = round(mean(converted) * 100, 1)) %>%
  arrange(desc(rate))

# FINDING (Step 6):
# Paid and organic search bring the most leads and convert above
# the 10.5% average, while social and email bring many leads that
# rarely convert.

# Step 7: convert dates and calculate days to close
funnel <- funnel %>%
  mutate(first_contact_date = as.Date(first_contact_date),
         won_date           = as.Date(won_date),
         days_to_close      = as.numeric(won_date - first_contact_date))

summary(funnel$days_to_close)


# Step 7b: handle impossible (negative) values
sum(funnel$days_to_close < 0, na.rm = TRUE)

funnel <- funnel %>%
  mutate(days_to_close = ifelse(days_to_close < 0, NA, days_to_close))

summary(funnel$days_to_close)

# DATA NOTE: 1 deal had a won date before first contact (negative days);
# their days_to_close was set to NA.

# Histogram 
par(mar = c(4, 4, 2, 1))
hist(funnel$days_to_close, breaks = 50,
     main = "Days from first contact to closed deal",
     xlab = "Days")

# FINDING (Step 7):
# A typical deal closes in about 2 weeks (median 14 days), but a few
# very slow deals (up to 427 days) pull the average up to 48 days.

# Step 8: median days to close, by origin (converted leads only)
funnel %>%
  filter(converted) %>%
  group_by(origin) %>%
  summarise(won         = n(),
            median_days = median(days_to_close, na.rm = TRUE)) %>%
  arrange(median_days)

# FINDING (Step 8):
# Social is the weakest channel on both measures: it converts at about
# half the average rate (5.6%), and its deals take twice as long to
# close (median 30 days vs. 14 overall). Direct traffic closes fastest
# (10 days), likely because these leads already knew Olist.

# Step 9: profile of the won customers
won <- funnel %>%
  filter(converted)

won %>% count(business_segment, sort = TRUE)
won %>% count(lead_type, sort = TRUE)
won %>% count(business_type, sort = TRUE)
won %>% count(lead_behaviour_profile, sort = TRUE)

# FINDING (Step 9):
# The typical won customer is an online, medium-sized reseller.
# Online lead types make up ~72% of wins and resellers ~70%.
# The top 6 segments (led by home decor and health & beauty) account
# for 57% of deals. "Cat" (steady) is the most common behaviour profile.

# Step 10: tidy the deal category columns
funnel <- funnel %>%
  mutate(
    lead_behaviour_profile = case_when(
      lead_behaviour_profile == ""        ~ "unknown",
      grepl(",", lead_behaviour_profile)  ~ "mixed",
      TRUE                                ~ lead_behaviour_profile),
    lead_type     = ifelse(lead_type == "", "unknown", lead_type),
    business_type = ifelse(business_type == "", "unknown", business_type))

# Rebuild the won table from the cleaned funnel
won <- funnel %>%
  filter(converted)

# Check the result
won %>% count(lead_behaviour_profile, sort = TRUE)

# Step 11: keep the top 8 segments, group the rest as "other"
top_segments <- won %>%
  count(business_segment, sort = TRUE) %>%
  slice(1:8) %>%
  pull(business_segment)

top_segments   # print the 8 names

funnel <- funnel %>%
  mutate(segment_group = case_when(
    is.na(business_segment)             ~ NA_character_,
    business_segment %in% top_segments  ~ business_segment,
    TRUE                                ~ "other"))

# Rebuild won and check
won <- funnel %>%
  filter(converted)

won %>% count(segment_group, sort = TRUE)

# Step 12: save the cleaned data for the Shiny app
saveRDS(funnel, "data/funnel_clean.rds")


