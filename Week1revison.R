library(tidyverse)
library(janitor)
library(psych)
library(effectsize)
library(broom)

customers <- read_csv("MM333_customer_marketing.csv", show_col_types = FALSE) |>
  clean_names()

customers |> glimpse()
customers |> names()
customers |> summary()
customers |> summarise(
  rows = n(),
  missing_values = sum(is.na(across(everything())))
)

# shows all variables classes 

customers |> summarise(across(everything(), class))

#checks for duplicates

customers |>
  count(customer_id) |>
  filter(n > 1)

#Changes Variable classes 

customers <- customers %>% mutate(campaign = factor(campaign, levels =
c("Control", "Campaign")), loyalty_status = factor(loyalty_status, levels = c("Standard", "Silver", "Gold")))

#Calculates Descriptive Analytics

customers %>%
  group_by(campaign) %>%
  summarise(
    n = n(),
    mean_spend = mean(monthly_spend_gbp, na.rm = TRUE),
    sd_spend = sd(monthly_spend_gbp, na.rm = TRUE),
    median_spend = median(monthly_spend_gbp, na.rm = TRUE),
    min_spend = min(monthly_spend_gbp, na.rm = TRUE),
    max_spend = max(monthly_spend_gbp, na.rm = TRUE)
    )

# Visualises the outcome

ggplot(customers, aes(x = campaign, y = monthly_spend_gbp, fill = campaign)) +
  geom_boxplot(alpha = 0.7, show.legend = FALSE) +
  geom_jitter(width = 0.1, alpha = 0.25, show.legend = FALSE) +
  labs(
    x = "Campaign exposure",
    y = "Monthly spending (£)",
    title = "Monthly spending by campaign exposure"
  ) +
  theme_minimal()

#Inspect Distributions 

ggplot(customers, aes(x = monthly_spend_gbp)) +
  geom_histogram(bins = 20, colour = "white") +
  facet_wrap(~ campaign) +
  theme_minimal()

#Use Q–Q plots:

ggplot(customers, aes(sample = monthly_spend_gbp)) +
  stat_qq() +
  stat_qq_line() +
  facet_wrap(~ campaign) +
  theme_minimal()

# Use a formal variance check only as supporting evidence:

customers |>
  summarise(
    variance_campaign = var(monthly_spend_gbp[campaign == "Campaign"], na.rm = TRUE),
    variance_control = var(monthly_spend_gbp[campaign == "Control"], na.rm = TRUE)
  )

#Option A: Welch's Independent-samples t-test

#Population Variances

t_test_result <- t.test(
  monthly_spend_gbp ~ campaign,
  data = customers,
  var.equal = FALSE,
  alternative = "two.sided"
  )
t_test_result

#Calculate a Standardised effect size:

effectsize::cohens_d(
  monthly_spend_gbp ~ campaign,
  data = customers,
  pooled_sd = FALSE
)

#Tidy the test result

broom::tidy(t_test_result)

#Option B: Mann- Whitney U test

#If the assumptions for a mean comparison are seriously compromised, use:

wilcox.test(
  monthly_spend_gbp ~ campaign,
  data = customers,
  exact = FALSE,
  alternative = "two.sided"
  )

# Fit a multiple linear regression model predicting monthly spending 

model_1 <- lm(
  monthly_spend_gbp ~ campaign + website_visits + loyalty_status + age,
  data = customers
)
summary(model_1)

#Create a tidy coefficent table:

broom::tidy(model_1, conf.int = TRUE)

#Regression Diagnostics 

par(mfrow = c(2, 2))
plot(model_1)
par(mfrow = c(1, 1))


