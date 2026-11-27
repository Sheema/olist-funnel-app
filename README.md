# Olist Lead Funnel Explorer

An interactive R Shiny app exploring how 8,000 businesses moved from first
contact to signed customer at Olist, a Brazilian e-commerce marketplace.
Built as the final project for Introduction to Data Science.

**Live app:** [xxx]

## What the app does

- **About:** the data, my motivation, methods, findings and limitations.
- **Funnel:** conversion rate and time to close by marketing channel, with
  date and channel filters.
- **Fast vs. slow deals:** a decision tree (rpart) that predicts whether a
  won deal closes within 14 days. A slider changes the tree depth so you can
  see the effect on training and test accuracy (overfitting).

## Data

[Marketing Funnel by Olist](https://www.kaggle.com/datasets/olistbr/marketing-funnel-olist)
on Kaggle:

- `data/olist_marketing_qualified_leads_dataset.csv`: 8,000 leads
- `data/olist_closed_deals_dataset.csv`: 842 closed deals
- `data/funnel_clean.rds`: the cleaned, joined table used by the app
  (created by `01_explore.R`)

## Run it yourself

In R or RStudio:

```r
install.packages(c("shiny", "dplyr", "rpart", "rpart.plot", "ggplot2"))
shiny::runGitHub("olist-funnel-app", "Sheema")
```

## Files

| File | Purpose |
|---|---|
| `app.R` | The Shiny app |
| `01_explore.R` | Data loading, cleaning and exploration |
| `02_fast_close_tree.R` | Decision tree development and testing |
| `manifest.json` | Package list for deployment on Posit Connect Cloud |
