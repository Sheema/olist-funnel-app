# ------------------------------------------------------------
# Olist Marketing Funnel – decision tree for fast vs slow deals
# Author: Sheema
# Purpose: find which customer traits predict a fast close
# ------------------------------------------------------------

# load packages and the cleaned data
library(dplyr)
library(rpart)
library(rpart.plot)

setwd("/cloud/project/olist-funnel-app")

funnel <- readRDS("data/funnel_clean.rds")

# Keep won deals with a valid closing time, and label them fast / slow
won <- funnel %>%
  filter(converted, !is.na(days_to_close)) %>%
  mutate(speed = ifelse(days_to_close <= 14, "fast", "slow"),
         speed = factor(speed))

dim(won)
table(won$speed)

# grow a decision tree
set.seed(42)

tree <- rpart(speed ~ segment_group + lead_type + business_type +
                lead_behaviour_profile + origin,
              data    = won,
              method  = "class",
              control = rpart.control(maxdepth = 3, cp = 0.01))

png("tree.png", width = 1400, height = 900)
rpart.plot(tree)
dev.off()

# FINDING:
# The decision tree's first split is behavior profile: "wolf" and mixed
# leads are 70% slow. Among the rest, social leads are 68% slow.
# Segment, lead type and business type were not used by the tree,
# so how a lead behaves predicts speed better than what it sells.

#  train / test split
set.seed(42)
train_rows <- sample(nrow(won), size = round(0.8 * nrow(won)))

train <- won[train_rows, ]
test  <- won[-train_rows, ]

tree_train <- rpart(speed ~ segment_group + lead_type + business_type +
                      lead_behaviour_profile + origin,
                    data    = train,
                    method  = "class",
                    control = rpart.control(maxdepth = 3, cp = 0.01))

pred <- predict(tree_train, newdata = test, type = "class")

table(Predicted = pred, Actual = test$speed)
mean(pred == test$speed)

# FINDING:
# On 20% held-out test data, the tree is 57.7% accurate vs a 51.8%
# baseline (always guessing "fast"). When it predicts "slow" it is right
# 63% of the time, but it catches only 30% of slow deals. The model is
# useful as an early warning for a small group of leads, not as a
# precise predictor.