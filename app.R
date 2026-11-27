# ------------------------------------------------------------
# Olist Lead Funnel Explorer – Shiny app
# Author: Sheema
# ------------------------------------------------------------

library(shiny)
library(dplyr)
library(rpart)
library(rpart.plot)
library(ggplot2)

# Load the cleaned data (made by 01_explore.R)
funnel <- readRDS("data/funnel_clean.rds")

# funnel data with readable channel names, for the Funnel tab
funnel_view <- funnel %>%
  mutate(Channel = gsub("_", " ", origin))

channel_list <- sort(unique(funnel_view$Channel))

#summary table by channel, for the About tab
channel_summary <- funnel_view %>%
  group_by(Channel) %>%
  summarise(Leads       = n(),
            Won         = sum(converted),
            rate        = mean(converted) * 100,
            median_days = median(days_to_close, na.rm = TRUE)) %>%
  arrange(desc(rate)) %>%
  mutate(`Conversion rate`      = paste0(round(rate, 1), "%"),
         `Median days to close` = median_days) %>%
  select(Channel, Leads, Won, `Conversion rate`, `Median days to close`)

# tree depth results (from testing depths 1-5 in the app)
depth_results <- data.frame(
  Depth    = 1:5,
  Rules    = c(2, 4, 7, 9, 12),
  Training = c("56.0%", "59.1%", "60.3%", "62.1%", "64.2%"),
  Test     = c("56.5%", "56.5%", "56.5%", "54.8%", "54.8%")
)

# Won deals, labelled fast/slow, with readable column names
won <- funnel %>%
  filter(converted, !is.na(days_to_close)) %>%
  mutate(speed = factor(ifelse(days_to_close <= 14, "fast", "slow"))) %>%
  rename(Profile      = lead_behaviour_profile,
         Channel      = origin,
         Segment      = segment_group,
         LeadType     = lead_type,
         BusinessType = business_type) %>%
  mutate(across(c(Profile, Channel, Segment, LeadType, BusinessType),
                ~ gsub("_", " ", .x)))

# Split once: 80% training, 20% test
set.seed(42)
train_rows <- sample(nrow(won), size = round(0.8 * nrow(won)))
train <- won[train_rows, ]
test  <- won[-train_rows, ]

# Wrap long split labels onto several lines
wrap_labels <- function(x, labs, digits, varlen, faclen) {
  labs <- gsub(",", ", ", labs)
  sapply(labs, function(l) paste(strwrap(l, width = 30), collapse = "\n"))
}


# ---- UI----
# navbarPage gives a menu bar with one tab per tabPanel
ui <- navbarPage(
  "Olist Lead Funnel Explorer",
  
  # ---- Tab 1: About ----
  tabPanel("About",
           fluidRow(
             column(8, offset = 2,
                    
                    h3("About this project"),
                    p("This app follows 8,000 businesses from their first contact with",
                      "Olist, a Brazilian e-commerce marketplace, to becoming a customer.",
                      "It shows which marketing channels bring in customers, and uses a",
                      "decision tree to find which customer traits predict a fast deal."),
                    
                    # ---- Question 1 ----
                    h3("What data did I collect?"),
                    p("I used the Marketing Funnel by Olist dataset, a public, anonymized",
                      "dataset published by Olist on Kaggle. Olist helps small businesses",
                      "sell their products on large online marketplaces. Its customers",
                      "are therefore businesses (sellers), and it wins them through a",
                      "sales funnel:"),
                    tags$ul(
                      tags$li(strong("Marketing qualified leads (8,000 rows):"),
                              "businesses that filled in a contact form between June 2017",
                              "and June 2018, with the date of first contact, the landing",
                              "page, and the marketing channel that brought them in."),
                      tags$li(strong("Closed deals (842 rows):"),
                              "the leads that signed up, with the date the deal was won,",
                              "the business segment, lead type, business type, and a",
                              "behavior profile assigned by the sales team.")
                    ),
                    p("I joined the two files on the lead ID, so every lead is marked as",
                      "converted or not."),
                    
                    # ---- Question 2 ----
                    h3("Motivation"),
                    p("I work in customer success at a company that sells scientific",
                      "instruments to research labs, and I work closely with our",
                      "commercial team. One question that comes up often is which types",
                      "of leads actually turn into sales. The answer helps marketing and",
                      "sales decide where to focus their efforts, and which leads to",
                      "treat as qualified. Like Olist, we win customers through a funnel,",
                      "so this dataset let me explore that question with real B2B data",
                      "and see how data science can support those decisions. I’m also",
                      "interested in product management, where decisions about products",
                      "and markets depend on knowing which customers buy, how fast they",
                      "decide, and who needs more support. This project was a way to",
                      "practice turning customer data into that kind of insight."),
                    
                    # ---- Question 3 ----
                    h3("How I analyzed the data"),
                    p("I followed the data science life cycle:"),
                    tags$ol(
                      tags$li(strong("Collect:"), "downloaded the two CSV files from Kaggle",
                              "and joined them into one table."),
                      tags$li(strong("Clean:"), "removed five columns that were unusable",
                              "(four were over 90% empty, and declared revenue was 95%",
                              "zeros); labelled blank channels and profiles as 'unknown';",
                              "grouped small channels and segments into 'other'.",),
                      tags$li(strong("Explore:"), "calculated the conversion rate and the",
                              "median days to close for each marketing channel, and",
                              "profiled the won customers by segment, type and behavior."),
                      tags$li(strong("Model:"), "labelled each won deal as 'fast' (closed",
                              "within 14 days, the median) or 'slow', and trained a",
                              "decision tree (R package rpart) to predict this from",
                              "behavior profile, channel, segment, lead type and business",
                              "type."),
                      tags$li(strong("Evaluate:"), "trained the tree on a random 80% of",
                              "deals and tested it on the other 20%, comparing tree depths",
                              "1 to 5 against a baseline of always guessing 'fast'."),
                      tags$li(strong("Communicate:"), "built this Shiny app so users can",
                              "filter the funnel and change the tree depth themselves.")
                    ),
                    
                    # ---- Question 4 ----
                    h3("Findings"),
                    
                    h4("1. Search brings customers; social brings volume"),
                    p("Overall, 10.5% of leads became customers. Paid and organic search",
                      "brought the most leads and converted above average. Social media",
                      "brought 1,350 leads, but only 5.6% converted, and those deals took",
                      "the longest to close (median 30 days). Email converted worst (3%)."),
                    tableOutput("about_table"),
                    helpText("'Unknown' leads convert well, but the channel was not",
                             "recorded, so this may not be a fair comparison."),
                    
                    h4("2. Most deals close quickly, a few take very long"),
                    p("The typical deal closed in 14 days, but a small number took over",
                      "a year, pulling the average up to 48 days."),
                    plotOutput("about_hist", height = "320px"),
                    
                    h4("3. Behavior predicts speed better than business type"),
                    p("The decision tree's first and most important question was the",
                      "behavior profile: 'wolf' and mixed-profile leads were 71% slow.",
                      "Among the rest, leads from social media or email were mostly slow.",
                      "Business segment, lead type and business type did not improve",
                      "predictions on new deals."),
                    
                    h4("4. A simple tree works best"),
                    p("The tree was right 56.5% of the time on unseen deals, compared",
                      "with 51.8% for always guessing 'fast'. Deeper trees fit the",
                      "training deals better but did worse on the test deals, a sign of",
                      "overfitting, so depth 2 is the recommended setting."),
                    tableOutput("depth_table"),
                    
                    h4("What this means in practice"),
                    tags$ul(
                      tags$li("Focus marketing effort on search, which brings both many",
                              "leads and good conversion."),
                      tags$li("Expect social-media leads to need a longer, more nurturing",
                              "sales process."),
                      tags$li("Leads with a 'wolf' profile (detail-oriented) may close",
                              "faster if they are given thorough information early.")
                    ),
                    
                    
                    # ---- References ----
                    h4("References"),
                    tags$ul(
                      tags$li("Olist. Marketing Funnel by Olist.",
                              tags$a("Kaggle",
                                     href = "https://www.kaggle.com/datasets/olistbr/marketing-funnel-olist")),
                      tags$li("Therneau, T. M. & Atkinson, E. J. An Introduction to",
                              "Recursive Partitioning Using the RPART Routines.",
                              tags$a("CRAN vignette",
                                     href = "https://cran.r-project.org/web/packages/rpart/vignettes/longintro.pdf")),
                      tags$li("Milborrow, S. rpart.plot: Plot 'rpart' Models.",
                              tags$a("CRAN",
                                     href = "https://cran.r-project.org/web/packages/rpart.plot/"))
                    ),
                    
                    p(strong("AI Usage Disclosure:"),
                      "I consulted Claude to clarify concepts, help write and debug code,",
                      "and suggest wording, which I reviewed and edited. I used Grammarly",
                      "for grammar correction. The final submission reflects my",
                      "independent analysis.",
                      style = "margin-top: 20px; color: grey;"),
                    
                    br(), br()
             )
           )
  ),
  

  # ---- Tab 2: Funnel ----
  tabPanel("Funnel",
           h2("From lead to customer"),
           
           sidebarLayout(
             sidebarPanel(
               dateRangeInput("dates", "First contact between:",
                              start = min(funnel$first_contact_date),
                              end   = max(funnel$first_contact_date),
                              min   = min(funnel$first_contact_date),
                              max   = max(funnel$first_contact_date)),
               checkboxGroupInput("channels", "Marketing channels:",
                                  choices  = channel_list,
                                  selected = channel_list),
               helpText("Untick channels or narrow the dates to see how the",
                        "numbers change.")
             ),
             
             mainPanel(
               p("Between June 2017 and June 2018, 8,000 businesses filled in a",
                 "contact form to sell on Olist. This page shows how many became",
                 "customers, and which marketing channels brought them in."),
               
               fluidRow(
                 column(3, wellPanel(h5("Leads"),           h3(textOutput("kpi_leads")))),
                 column(3, wellPanel(h5("Customers won"),   h3(textOutput("kpi_won")))),
                 column(3, wellPanel(h5("Conversion rate"), h3(textOutput("kpi_rate")))),
                 column(3, wellPanel(h5("Median days to close"), h3(textOutput("kpi_days"))))
               ),
               
               h4("Conversion rate by channel"),
               plotOutput("conv_plot", height = "380px"),
               helpText("Dashed line = overall conversion rate for the current",
                        "selection. n = number of leads from that channel.",
                        "'Unknown' (grey) means the channel was not recorded."),
               
               hr(),
               h4("How fast do deals close, by channel?"),
               plotOutput("days_plot", height = "380px"),
               helpText("Median days from first contact to signed deal, for won",
                        "customers only. Dashed line = overall median.",
                        "Channels with few wins (small n) can swing a lot.")
             )
           )
  ),
  
  # ---- Tab 3: Fast vs. slow deals ----
  tabPanel("Fast vs. slow deals",
           h2("What makes a deal close fast?"),
           
           sidebarLayout(
             sidebarPanel(
               sliderInput("depth", "Tree depth:",
                           min = 1, max = 5, value = 2),
               helpText("Deeper trees ask more questions. They fit the training",
                        "deals better, but can start memorizing noise."),
               hr(),
               h4("Accuracy"),
               textOutput("train_acc"),
               textOutput("test_acc"),
               p("Baseline (always guess 'fast'): 51.8%", style = "color: grey;")
             ),
             
             mainPanel(
               p("Olist won 841 sellers between 2017 and 2018. About half signed",
                 "within 14 days ('fast'); the rest took longer ('slow'). This",
                 "decision tree looks for the customer traits that best separate",
                 "fast deals from slow ones."),
               
               uiOutput("summary"),
               
               plotOutput("tree_plot", height = "550px"),
               
               wellPanel(
                 h4("How to read the tree"),
                 tags$ul(
                   tags$li("Start at the top box, which holds all deals."),
                   tags$li("Each split asks a question about the deal; the answer",
                           "is written on each branch."),
                   tags$li("In each box: the word is the prediction, the number is",
                           "the share of slow deals, and the % is the share of all",
                           "deals that end up there."),
                   tags$li("Blue boxes are mostly fast, orange boxes mostly slow.",
                           "Darker means more certain.")
                 )
               ),
               
               #h4("The rules in plain words"),
               tableOutput("rules"),
               
               hr(),
               h3("How the decision tree works"),
               
               p("The tree learns from past deals by asking a series of yes/no",
                 "questions, such as 'Is the profile wolf or mixed?'. At each step it",
                 "picks the question that best separates fast deals from slow ones,",
                 "so that each resulting group is as close as possible to all-fast",
                 "or all-slow."),
               p("It keeps asking new questions inside each group until it reaches",
                 "the maximum depth set by the slider, or until a new question",
                 "would barely help. A new deal is then sorted down the questions",
                 "and gets the most common outcome of the final box it lands in."),
                 p("To test the tree, the deals were randomly divided into two",
                   "groups before training. The tree learned its rules from 80% of the",
                   "deals (the training set). The remaining 20% (the test set) were",
                   "kept aside and used only afterwards, to see how well those rules",
                   "predict deals the tree has never seen, just as it would have to",
                   "with new customers."),
                 p("This is why the sidebar shows two accuracy numbers. As the tree",
                   "gets deeper, training accuracy keeps rising because the tree learns",
                   "more details about the training deals. Test accuracy,",
                   "however, stops improving after one or two levels and then drops",
                   "slightly. The extra rules are not finding real patterns. They only",
                   "lead to overfitting, and it is why a simple tree (depth 2) is the",
                   "best choice here.")
             )
           )
  )
)


# ---- Server ----
server <- function(input, output) {
  
  # Grow the tree once per slider change
  tree <- reactive({
    rpart(speed ~ Profile + Channel + Segment + LeadType + BusinessType,
          data    = train,
          method  = "class",
          control = rpart.control(maxdepth = input$depth, cp = 0.001))
  })
  
  # Accuracy on training and test data
  train_accuracy <- reactive({
    mean(predict(tree(), newdata = train, type = "class") == train$speed)
  })
  test_accuracy <- reactive({
    mean(predict(tree(), newdata = test, type = "class") == test$speed)
  })
  
  output$train_acc <- renderText({
    paste0("Training: ", round(train_accuracy() * 100, 1), "%")
  })
  output$test_acc <- renderText({
    paste0("Test: ", round(test_accuracy() * 100, 1), "%")
  })
  
  # Live summary sentence
  output$summary <- renderUI({
    n_rules <- sum(tree()$frame$var == "<leaf>")
    gain    <- round((test_accuracy() - 0.518) * 100, 1)
    compare <- ifelse(gain >= 0,
                      paste(gain, "points better than"),
                      paste(abs(gain), "points worse than"))
    p(strong(paste0("At depth ", input$depth, " the tree uses ", n_rules,
                    " rules. On deals it has never seen, it is right ",
                    round(test_accuracy() * 100, 1), "% of the time, ",
                    compare, " guessing.")))
  })
  
  # The tree diagram
  output$tree_plot <- renderPlot({
    rpart.plot(tree(), type = 4, box.palette = "BuOr",
               split.fun = wrap_labels)
  })
  
  # The rules as a table
  output$rules <- renderTable({
    r <- as.data.frame(rpart.rules(tree(), cover = TRUE))
    conditions <- apply(r[, 2:(ncol(r) - 1)], 1, paste, collapse = " ")
    conditions <- gsub("\\s+", " ", trimws(conditions))
    conditions <- sub("^when ", "", conditions)
    slow <- as.numeric(r[, 1])
    
    data.frame("Deals where..."  = conditions,
               "Chance of slow"  = paste0(round(slow * 100), "%"),
               "Verdict"         = ifelse(slow >= 0.5, "Mostly slow", "Mostly fast"),
               "Share of deals"  = r[, ncol(r)],
               check.names = FALSE)
  })
  
  # 
  
  # Leads matching the chosen dates and channels
  funnel_filtered <- reactive({
    validate(need(length(input$channels) > 0,
                  "Please select at least one channel."))
    funnel_view %>%
      filter(first_contact_date >= input$dates[1],
             first_contact_date <= input$dates[2],
             Channel %in% input$channels)
  })
  
  # KPI numbers
  output$kpi_leads <- renderText({
    format(nrow(funnel_filtered()), big.mark = ",")
  })
  output$kpi_won <- renderText({
    sum(funnel_filtered()$converted)
  })
  output$kpi_rate <- renderText({
    paste0(round(mean(funnel_filtered()$converted) * 100, 1), "%")
  })
  output$kpi_days <- renderText({
    d <- median(funnel_filtered()$days_to_close, na.rm = TRUE)
    ifelse(is.na(d), "–", paste(d, "days"))
  })
  
  # Conversion rate by channel (bar chart)
  output$conv_plot <- renderPlot({
    by_channel <- funnel_filtered() %>%
      group_by(Channel) %>%
      summarise(leads = n(),
                rate  = mean(converted) * 100)
    
    overall <- mean(funnel_filtered()$converted) * 100
    
    ggplot(by_channel, aes(x = reorder(Channel, rate), y = rate,
                           fill = Channel == "unknown")) +
      geom_col() +
      scale_fill_manual(values = c("FALSE" = "#2C7FB8", "TRUE" = "grey70"),
                        guide = "none") +
      geom_hline(yintercept = overall, linetype = "dashed", colour = "grey40") +
      geom_text(aes(label = paste0(round(rate, 1), "%  (n = ", leads, ")")),
                hjust = -0.1, size = 4.5) +
      coord_flip() +
      expand_limits(y = max(by_channel$rate) * 1.35) +
      labs(x = NULL, y = "Conversion rate (%)") +
      theme_minimal(base_size = 15)
  })
  
  # Median days to close by channel (bar chart)
  output$days_plot <- renderPlot({
    by_channel <- funnel_filtered() %>%
      filter(converted, !is.na(days_to_close)) %>%
      group_by(Channel) %>%
      summarise(won         = n(),
                median_days = median(days_to_close))
    
    validate(need(nrow(by_channel) > 0, "No won deals in this selection."))
    
    overall <- median(funnel_filtered()$days_to_close, na.rm = TRUE)
    
    ggplot(by_channel, aes(x = reorder(Channel, -median_days), y = median_days,
                           fill = Channel == "unknown")) +
      geom_col() +
      scale_fill_manual(values = c("FALSE" = "#2C7FB8", "TRUE" = "grey70"),
                        guide = "none") +
      geom_hline(yintercept = overall, linetype = "dashed", colour = "grey40") +
      geom_text(aes(label = paste0(median_days, " days  (n = ", won, ")")),
                hjust = -0.1, size = 4.5) +
      coord_flip() +
      expand_limits(y = max(by_channel$median_days) * 1.4) +
      labs(x = NULL, y = "Median days to close") +
      theme_minimal(base_size = 15)
  })
  
  # ===== About tab =====
  output$about_table <- renderTable({
    channel_summary
  })
  
  output$depth_table <- renderTable({
    depth_results
  })
  
  output$about_hist <- renderPlot({
    funnel_view %>%
      filter(converted, !is.na(days_to_close)) %>%
      ggplot(aes(x = days_to_close)) +
      geom_histogram(binwidth = 7, fill = "#2C7FB8", colour = "white") +
      geom_vline(xintercept = 14, linetype = "dashed", colour = "grey40") +
      labs(x = "Days from first contact to signed deal (dashed line = median)",
           y = "Number of deals") +
      theme_minimal(base_size = 14)
  })
}


# ---- Run the app ----
shinyApp(ui, server)

# FINDING (tree depth):
# Depth 1 (one question: is the profile wolf or mixed?) already reaches the
# best test accuracy, 56.5%, the same as depths 2 and 3. Deeper trees keep
# raising training accuracy (56.0% -> 64.2%) while test accuracy stays flat
# and then dips to 54.8%, a clear sign of overfitting.
# Behavior profile is the only trait that reliably predicts speed on new deals.
# Depth 2 is the app default: same test accuracy, plus the "social = slow" rule,
# which agrees with Step 8. The test set is small (168 deals), so differences
# of 1-2 points (about 3 deals) should not be over-interpreted.