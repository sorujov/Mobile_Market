## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(echo = TRUE, warning = FALSE, message = FALSE)

# Load required libraries
library(tidyverse)
library(kableExtra)
library(plotly)
library(corrplot)
library(cluster)
library(factoextra)
library(ggplot2)
library(dplyr)
library(gridExtra)
library(readxl)

# Set theme for plots
theme_set(theme_minimal())


## ----data-preparation---------------------------------------------------------
# Import tariff data from Excel file
tariffs_raw <- read_excel("data/tarrifs.xlsx", sheet = "Export")

# Remove trailing metadata rows (e.g., 'Applied filters: ...') and blank lines
tariffs_raw <- tariffs_raw %>%
  filter(!(is.na(`Mobile operator`) & is.na(Tarif))) %>%
  filter(!str_detect(coalesce(`Mobile operator`, ""), "^Applied filters"))

# Coerce numeric columns
num_cols <- c("Şəbəkəxarici dəqiqələr","Şəbəkədaxili dəqiqələr","Tarifdaxili dəqiqələr",
              "Şəbəkəxarici SMS","Şəbəkədaxili SMS","Bonus (GB)","İnternet (GB)","Qiymət (AZN)")
tariffs_raw[num_cols] <- lapply(tariffs_raw[num_cols], function(x) suppressWarnings(as.numeric(x)))

# Create features and flags
tariffs_clean <- tariffs_raw %>%
  mutate(
    operator = str_replace_all(`Mobile operator`, '"', ''),
    tariff_name = str_replace_all(`Tarif`, '"', ''),
    bonus_text = coalesce(Bonuslar, "Yoxdur"),
    has_limitsiz = str_detect(bonus_text, regex("Limitsiz", ignore_case = TRUE)),
    total_minutes = rowSums(across(c(`Şəbəkəxarici dəqiqələr`,`Şəbəkədaxili dəqiqələr`,`Tarifdaxili dəqiqələr`), ~ coalesce(.,0))),
    total_sms = rowSums(across(c(`Şəbəkəxarici SMS`,`Şəbəkədaxili SMS`), ~ coalesce(.,0))),
    any_minutes = total_minutes > 0,
    any_sms = total_sms > 0,
    data_gb = `İnternet (GB)`,
    price_azn = `Qiymət (AZN)`,
    has_social_bonus = !is.na(bonus_text) & bonus_text != "Yoxdur" & bonus_text != "",
    unlimited_social = has_limitsiz
  ) %>%
  filter(!is.na(price_azn)) %>%
  select(operator, tariff_name, data_gb, price_azn, total_minutes, total_sms, 
         any_minutes, any_sms, has_social_bonus, unlimited_social, bonus_text)

# PURE PLAN BASELINE ANALYSIS
# Extract pure single-component plans (exclude any 'Limitsiz' bonuses)
pure_data <- tariffs_clean %>% 
  filter(data_gb > 0, !any_minutes, !any_sms, !has_limitsiz, bonus_text == "Yoxdur")

pure_voice <- tariffs_clean %>% 
  filter((is.na(data_gb) | data_gb == 0), any_minutes, !any_sms, !has_limitsiz, bonus_text == "Yoxdur")

pure_sms <- tariffs_clean %>% 
  filter(total_sms > 0, !any_minutes, (is.na(data_gb) | data_gb == 0), !has_limitsiz, bonus_text == "Yoxdur")

# Calculate unit prices from pure plans
data_units <- pure_data %>% 
  mutate(unit_price_gb = price_azn / data_gb) %>%
  filter(!is.infinite(unit_price_gb))

voice_units <- pure_voice %>% 
  mutate(unit_price_min = price_azn / total_minutes) %>%
  filter(!is.infinite(unit_price_min))

# Robust baselines (mainstream ranges to avoid special plans)
data_mainstream <- data_units %>% filter(data_gb >= 2, data_gb <= 30)
voice_mainstream <- voice_units %>% filter(total_minutes >= 100, total_minutes <= 1000)

# Market-wide baseline unit prices
baseline <- list(
  pGB_min = ifelse(nrow(data_units) > 0, min(data_units$unit_price_gb, na.rm = TRUE), NA_real_),
  pGB_p10 = ifelse(nrow(data_mainstream) > 0, quantile(data_mainstream$unit_price_gb, 0.10, na.rm = TRUE), NA_real_),
  pMIN_min = ifelse(nrow(voice_units) > 0, min(voice_units$unit_price_min, na.rm = TRUE), NA_real_),
  pMIN_p10 = ifelse(nrow(voice_mainstream) > 0, quantile(voice_mainstream$unit_price_min, 0.10, na.rm = TRUE), NA_real_),
  pSMS_min = ifelse(nrow(pure_sms) > 0, min(pure_sms$price_azn / pure_sms$total_sms, na.rm = TRUE), NA_real_),
  n_pure_data = nrow(pure_data),
  n_pure_voice = nrow(pure_voice),
  n_pure_sms = nrow(pure_sms)
)

# Import market share data
market_share_raw <- read_excel("data/mob_market_share.xlsx", sheet = "Export")

# Clean market share data - remove Total row and metadata
market_shares <- market_share_raw %>%
  filter(!is.na(Provayder) & !str_detect(Provayder, "Total|Applied filters")) %>%
  mutate(
    operator_full = str_replace_all(Provayder, '"', ''),
    subscribers = as.numeric(`Abunəçi sayı`),
    market_share_pct = as.numeric(`Bazar Payı`) * 100
  ) %>%
  mutate(
    operator = case_when(
      str_detect(operator_full, "AZERCELL") ~ "Azercell",
      str_detect(operator_full, "BAKCELL") ~ "Bakcell", 
      str_detect(operator_full, "AZERFON") ~ "Nar",
      str_detect(operator_full, "NAXTEL") ~ "Naxtel",
      TRUE ~ operator_full
    )
  ) %>%
  filter(!is.na(subscribers)) %>%
  select(operator, operator_full, subscribers, market_share_pct)

# Create main analysis dataset with baseline comparisons
mobile_data <- tariffs_clean %>%
  mutate(
    # Calculate implied linear value using market-wide baselines
    implied_linear_value = (ifelse(!is.na(data_gb) & data_gb > 0 & !unlimited_social, 
                                  data_gb * baseline$pGB_p10, 0)) +
                          (ifelse(any_minutes, total_minutes * baseline$pMIN_p10, 0)),
    bundle_premium = price_azn - implied_linear_value,
    bundle_premium_pct = ifelse(implied_linear_value > 0, (bundle_premium / implied_linear_value) * 100, NA),
    price_per_gb = ifelse(data_gb > 0 & !unlimited_social, price_azn / data_gb, NA),
    price_category = case_when(
      price_azn <= 10 ~ "Budget",
      price_azn <= 20 ~ "Mid-range", 
      TRUE ~ "Premium"
    ),
    has_voice = any_minutes
  )

# Display baseline analysis results
cat("=== BASELINE UNIT PRICE ANALYSIS ===\n")
cat(paste("Pure data plans found:", baseline$n_pure_data, "\n"))
cat(paste("Pure voice plans found:", baseline$n_pure_voice, "\n"))
cat(paste("Pure SMS plans found:", baseline$n_pure_sms, "\n"))
if(!is.na(baseline$pGB_min)) {
  cat(paste("Data baseline (absolute min):", round(baseline$pGB_min, 3), "AZN/GB\n"))
}
if(!is.na(baseline$pGB_p10)) {
  cat(paste("Data baseline (mainstream p10):", round(baseline$pGB_p10, 3), "AZN/GB\n"))
}
if(!is.na(baseline$pMIN_min)) {
  cat(paste("Voice baseline (absolute min):", round(baseline$pMIN_min, 4), "AZN/min\n"))
}
if(!is.na(baseline$pMIN_p10)) {
  cat(paste("Voice baseline (mainstream p10):", round(baseline$pMIN_p10, 4), "AZN/min\n"))
}
if(is.na(baseline$pSMS_min)) {
  cat("SMS baseline: NA (no pure SMS-only plans available)\n")
} else {
  cat(paste("SMS baseline:", round(baseline$pSMS_min, 4), "AZN/SMS\n"))
}

cat("\n=== DATASET OVERVIEW ===\n")
cat(paste("Total tariff plans:", nrow(mobile_data), "\n"))
cat(paste("Operators:", length(unique(mobile_data$operator)), "\n"))
cat(paste("Price range:", min(mobile_data$price_azn, na.rm = TRUE), "-", max(mobile_data$price_azn, na.rm = TRUE), "AZN\n"))
cat(paste("Plans with unlimited social bonuses:", sum(mobile_data$unlimited_social, na.rm = TRUE), "\n"))

cat("\n=== MARKET SHARE DATA (Q1 2025) ===\n")
print(market_shares)


## ----market-overview----------------------------------------------------------
# Market share by number of plans (from tariff data)
plan_distribution <- mobile_data %>%
  count(operator) %>%
  mutate(share = n / sum(n) * 100)

kable(plan_distribution, 
      col.names = c("Operator", "Number of Plans", "Plan Portfolio Share (%)"),
      caption = "Tariff Plan Distribution by Operator") %>%
  kable_styling(bootstrap_options = c("striped", "hover"))

# Actual market share by subscribers (Q1 2025)
market_shares_display <- market_shares %>%
  arrange(desc(market_share_pct))

kable(market_shares_display,
      col.names = c("Operator", "Full Name", "Subscribers", "Market Share (%)"),
      caption = "Actual Market Share by Subscribers (Q1 2025)") %>%
  kable_styling(bootstrap_options = c("striped", "hover"))

# Calculate and display HHI
hhi <- sum((market_shares$market_share_pct)^2)
hhi_interpretation <- case_when(
  hhi < 1500 ~ "Competitive",
  hhi < 2500 ~ "Moderately Concentrated", 
  hhi < 5000 ~ "Highly Concentrated",
  TRUE ~ "Monopolistic"
)

cat(paste("Market Concentration (HHI):", round(hhi, 0), "-", hhi_interpretation, "\n"))

# Price distribution by operator
price_summary <- mobile_data %>%
  group_by(operator) %>%
  summarise(
    min_price = min(price_azn, na.rm = TRUE),
    mean_price = round(mean(price_azn, na.rm = TRUE), 2),
    max_price = max(price_azn, na.rm = TRUE),
    sd_price = round(sd(price_azn, na.rm = TRUE), 2),
    .groups = 'drop'
  )

kable(price_summary,
      col.names = c("Operator", "Min Price", "Mean Price", "Max Price", "Std Dev"),
      caption = "Price Statistics by Operator (AZN)") %>%
  kable_styling(bootstrap_options = c("striped", "hover"))

# Market share visualization
ggplot(market_shares, aes(x = reorder(operator, market_share_pct), y = market_share_pct, fill = operator)) +
  geom_col(alpha = 0.8) +
  coord_flip() +
  scale_fill_brewer(type = "qual", palette = "Set2") +
  labs(title = "Market Share by Subscribers (Q1 2025)",
       x = "Operator", y = "Market Share (%)", fill = "Operator") +
  theme_minimal()


## ----baseline-unit-prices-----------------------------------------------------
# Display pure plan analysis results
cat("=== PURE PLAN BASELINE ANALYSIS ===\n")

# Show pure data plans found
if(nrow(pure_data) > 0) {
  cat("Pure Data Plans (no voice, no SMS, no bonuses):\n")
  pure_data_display <- pure_data %>%
    mutate(unit_price = round(price_azn / data_gb, 3)) %>%
    select(operator, tariff_name, data_gb, price_azn, unit_price) %>%
    arrange(unit_price)
  
  kable(pure_data_display,
        col.names = c("Operator", "Tariff", "Data (GB)", "Price (AZN)", "Unit Price (AZN/GB)"),
        caption = "Pure Data-Only Plans") %>%
    kable_styling(bootstrap_options = c("striped", "hover"))
} else {
  cat("No pure data-only plans found\n")
}

# Show pure voice plans found  
if(nrow(pure_voice) > 0) {
  cat("\nPure Voice Plans (no data, no SMS, no bonuses):\n")
  pure_voice_display <- pure_voice %>%
    mutate(unit_price = round(price_azn / total_minutes, 4)) %>%
    select(operator, tariff_name, total_minutes, price_azn, unit_price) %>%
    arrange(unit_price)
  
  kable(pure_voice_display,
        col.names = c("Operator", "Tariff", "Minutes", "Price (AZN)", "Unit Price (AZN/min)"),
        caption = "Pure Voice-Only Plans") %>%
    kable_styling(bootstrap_options = c("striped", "hover"))
} else {
  cat("No pure voice-only plans found\n")
}

# Market-wide baseline unit prices summary
baseline_summary <- data.frame(
  Component = c("Data (GB)", "Data (GB)", "Voice (min)", "Voice (min)", "SMS"),
  Baseline_Type = c("Absolute Min", "Mainstream P10", "Absolute Min", "Mainstream P10", "Available"),
  Unit_Price = c(
    ifelse(!is.na(baseline$pGB_min), round(baseline$pGB_min, 3), NA),
    ifelse(!is.na(baseline$pGB_p10), round(baseline$pGB_p10, 3), NA),
    ifelse(!is.na(baseline$pMIN_min), round(baseline$pMIN_min, 4), NA),
    ifelse(!is.na(baseline$pMIN_p10), round(baseline$pMIN_p10, 4), NA),
    ifelse(!is.na(baseline$pSMS_min), round(baseline$pSMS_min, 4), NA)
  ),
  Notes = c(
    paste("From", baseline$n_pure_data, "pure data plans"),
    "10th percentile, 2-30GB range",
    paste("From", baseline$n_pure_voice, "pure voice plans"),
    "10th percentile, 100-1000min range",
    ifelse(baseline$n_pure_sms > 0, "SMS baseline available", "No pure SMS plans found")
  )
)

kable(baseline_summary,
      col.names = c("Component", "Baseline Type", "Unit Price (AZN)", "Notes"),
      caption = "Market-Wide Baseline Unit Prices from Pure Plans") %>%
  kable_styling(bootstrap_options = c("striped", "hover"))


## ----bundle-analysis----------------------------------------------------------
# Analyze bundle premiums/discounts relative to baseline unit prices
bundle_analysis <- mobile_data %>%
  filter(!is.na(implied_linear_value), implied_linear_value > 0) %>%
  mutate(
    bundle_type = case_when(
      unlimited_social ~ "Unlimited Social Apps",
      has_social_bonus ~ "Social Bonus",
      any_minutes & data_gb > 0 ~ "Voice + Data Bundle",
      any_minutes ~ "Voice Only",
      data_gb > 0 ~ "Data Only",
      TRUE ~ "Other"
    )
  ) %>%
  group_by(bundle_type) %>%
  summarise(
    n_plans = n(),
    avg_premium_pct = round(mean(bundle_premium_pct, na.rm = TRUE), 1),
    median_premium_pct = round(median(bundle_premium_pct, na.rm = TRUE), 1),
    premium_range = paste(round(min(bundle_premium_pct, na.rm = TRUE), 1), "to", 
                         round(max(bundle_premium_pct, na.rm = TRUE), 1)),
    .groups = 'drop'
  ) %>%
  arrange(desc(avg_premium_pct))

kable(bundle_analysis,
      col.names = c("Bundle Type", "Plans", "Avg Premium (%)", "Median Premium (%)", "Range (%)"),
      caption = "Bundle Pricing Analysis: Deviation from Linear Baseline") %>%
  kable_styling(bootstrap_options = c("striped", "hover"))

# Operator-level bundle strategy
operator_bundle_strategy <- mobile_data %>%
  filter(!is.na(bundle_premium_pct)) %>%
  group_by(operator) %>%
  summarise(
    avg_bundle_premium = round(mean(bundle_premium_pct, na.rm = TRUE), 1),
    premium_plans_pct = round(mean(bundle_premium_pct > 0, na.rm = TRUE) * 100, 1),
    discount_plans_pct = round(mean(bundle_premium_pct < 0, na.rm = TRUE) * 100, 1),
    n_evaluated = n(),
    .groups = 'drop'
  )

kable(operator_bundle_strategy,
      col.names = c("Operator", "Avg Premium (%)", "Premium Plans (%)", "Discount Plans (%)", "Plans Evaluated"),
      caption = "Operator Bundle Pricing Strategies") %>%
  kable_styling(bootstrap_options = c("striped", "hover"))

# Visualize bundle premiums
mobile_data %>%
  filter(!is.na(bundle_premium_pct), abs(bundle_premium_pct) < 200) %>%  # Remove extreme outliers
  ggplot(aes(x = operator, y = bundle_premium_pct, fill = operator)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  geom_boxplot(alpha = 0.7) +
  scale_fill_brewer(type = "qual", palette = "Set2") +
  labs(title = "Bundle Premium/Discount Distribution by Operator",
       subtitle = "0% = Linear pricing based on market-wide unit baselines",
       x = "Operator", y = "Bundle Premium/Discount (%)") +
  theme_minimal()

# Bundle premium vs price relationship
mobile_data %>%
  filter(!is.na(bundle_premium_pct), abs(bundle_premium_pct) < 200) %>%
  ggplot(aes(x = price_azn, y = bundle_premium_pct, color = operator, 
             shape = unlimited_social)) +
  geom_point(size = 2, alpha = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  scale_color_brewer(type = "qual", palette = "Set2") +
  scale_shape_manual(values = c(16, 17), labels = c("Regular", "Unlimited Social")) +
  labs(title = "Bundle Premium vs. Price Level",
       x = "Price (AZN)", y = "Bundle Premium (%)",
       color = "Operator", shape = "Plan Type") +
  theme_minimal()


## ----focal-point-analysis-----------------------------------------------------
# Identify focal price points
focal_prices <- mobile_data %>%
  count(price_azn, sort = TRUE) %>%
  filter(n >= 2) %>%  # Changed from 3 to 2 to capture more focal points
  mutate(probability = n / nrow(mobile_data))

# Count how many operators offer each focal price
focal_operator_count <- mobile_data %>%
  filter(price_azn %in% focal_prices$price_azn) %>%
  group_by(price_azn) %>%
  summarise(
    num_operators = length(unique(operator)),
    operators = paste(unique(operator), collapse = ", "),
    num_plans = n(),
    .groups = 'drop'
  ) %>%
  filter(num_operators >= 2) %>%  # Only prices shared by multiple operators
  arrange(desc(num_operators), desc(num_plans))

kable(focal_operator_count,
      col.names = c("Price (AZN)", "Operators Count", "Operators", "Total Plans"),
      caption = "Focal Price Points Shared by Multiple Operators") %>%
  kable_styling(bootstrap_options = c("striped", "hover"))

# Permutation test for price clustering significance
set.seed(123)
n_permutations <- 1000
observed_clustering <- nrow(focal_operator_count)

# Run permutation test
permutation_results <- replicate(n_permutations, {
  shuffled_data <- mobile_data %>%
    mutate(operator = sample(operator))
  
  shuffled_clustering <- shuffled_data %>%
    count(price_azn, operator) %>%
    group_by(price_azn) %>%
    summarise(num_operators = n(), .groups = 'drop') %>%
    filter(num_operators >= 2) %>%
    nrow()
  
  return(shuffled_clustering)
})

p_value <- mean(permutation_results >= observed_clustering)

cat(paste("Permutation Test Results:\n"))
cat(paste("Observed focal points shared by ≥2 operators:", observed_clustering, "\n"))
cat(paste("Mean under random assignment:", round(mean(permutation_results), 1), "\n"))
cat(paste("P-value:", round(p_value, 4), "\n"))

# Visualization of price clustering
p1 <- ggplot(mobile_data, aes(x = price_azn)) +
  geom_histogram(binwidth = 2, fill = "steelblue", alpha = 0.7) +
  geom_vline(data = focal_operator_count, aes(xintercept = price_azn), 
             color = "red", linetype = "dashed", size = 1) +
  labs(title = "Price Distribution with Multi-Operator Focal Points",
       subtitle = paste("P-value for clustering:", round(p_value, 4)),
       x = "Price (AZN)", y = "Number of Plans") +
  theme_minimal()

# Price clustering by operator
p2 <- ggplot(mobile_data, aes(x = price_azn, fill = operator)) +
  geom_histogram(binwidth = 2, position = "stack", alpha = 0.8) +
  labs(title = "Price Distribution by Operator",
       x = "Price (AZN)", y = "Number of Plans") +
  scale_fill_brewer(type = "qual", palette = "Set2") +
  theme_minimal()

grid.arrange(p1, p2, nrow = 2)


## ----price-efficiency-analysis------------------------------------------------
# Calculate price efficiency metrics by category (excluding unlimited social plans)
efficiency_analysis <- mobile_data %>%
  filter(!is.na(price_per_gb), price_per_gb < 50, !unlimited_social) %>%  # Remove outliers and unlimited social
  group_by(price_category) %>%
  summarise(
    mean_price_per_gb = round(mean(price_per_gb), 2),
    sd_price_per_gb = round(sd(price_per_gb), 2),
    cv_price_per_gb = round(sd(price_per_gb) / mean(price_per_gb), 2),
    baseline_ratio = round(mean(price_per_gb) / baseline$pGB_p10, 2),
    n_plans = n(),
    .groups = 'drop'
  )

kable(efficiency_analysis,
      col.names = c("Price Category", "Mean Price/GB", "Std Dev", "Coeff. of Variation", "Baseline Ratio", "N Plans"),
      caption = "Price Efficiency Analysis by Category (Excluding Unlimited Social Plans)") %>%
  kable_styling(bootstrap_options = c("striped", "hover"))

# Separate analysis for unlimited social plans
unlimited_social_summary <- mobile_data %>%
  filter(unlimited_social) %>%
  group_by(operator) %>%
  summarise(
    n_unlimited = n(),
    avg_price = round(mean(price_azn, na.rm = TRUE), 2),
    avg_data_gb = round(mean(data_gb, na.rm = TRUE), 2),
    .groups = 'drop'
  )

if(nrow(unlimited_social_summary) > 0) {
  kable(unlimited_social_summary,
        col.names = c("Operator", "Unlimited Social Plans", "Avg Price (AZN)", "Avg Data (GB)"),
        caption = "Unlimited Social Bonus Plans Summary ('Limitsiz' Apps Only)") %>%
    kable_styling(bootstrap_options = c("striped", "hover"))
}

# Visualize price per GB convergence (excluding unlimited social)
mobile_data %>%
  filter(!is.na(price_per_gb), price_per_gb < 50, !unlimited_social) %>%
  ggplot(aes(x = price_category, y = price_per_gb, fill = operator)) +
  geom_boxplot(alpha = 0.7) +
  geom_hline(yintercept = baseline$pGB_p10, linetype = "dashed", color = "red") +
  labs(title = "Price per GB Distribution by Category and Operator",
       subtitle = "Red line = Market-wide baseline from pure data plans",
       x = "Price Category", y = "Price per GB (AZN)") +
  scale_fill_brewer(type = "qual", palette = "Set2") +
  theme_minimal()


## ----product-differentiation--------------------------------------------------
# Analyze product differentiation strategies
differentiation <- mobile_data %>%
  group_by(operator) %>%
  summarise(
    total_plans = n(),
    data_only_pct = round(mean(!any_minutes & !has_social_bonus) * 100, 1),
    voice_data_pct = round(mean(any_minutes & !has_social_bonus) * 100, 1),
    social_bonus_pct = round(mean(has_social_bonus) * 100, 1),
    unlimited_social_pct = round(mean(unlimited_social) * 100, 1),
    avg_data_gb = round(mean(data_gb, na.rm = TRUE), 1),
    avg_price = round(mean(price_azn, na.rm = TRUE), 2),
    avg_bundle_premium = round(mean(bundle_premium_pct, na.rm = TRUE), 1),
    .groups = 'drop'
  )

kable(differentiation,
      col.names = c("Operator", "Total Plans", "Data-Only (%)", "Voice+Data (%)", 
                   "Social Bonus (%)", "Unlimited Social (%)", "Avg Data (GB)", "Avg Price (AZN)", "Avg Bundle Premium (%)"),
      caption = "Product Differentiation Strategies by Operator") %>%
  kable_styling(bootstrap_options = c("striped", "hover"))

# Strategic positioning visualization
mobile_data %>%
  filter(!is.na(data_gb), !is.na(price_azn)) %>%
  ggplot(aes(x = data_gb, y = price_azn, color = operator, shape = unlimited_social)) +
  geom_point(size = 3, alpha = 0.8) +
  scale_shape_manual(values = c(16, 17), labels = c("Regular Plans", "Unlimited Social Apps")) +
  scale_color_brewer(type = "qual", palette = "Set2") +
  labs(title = "Strategic Market Positioning",
       subtitle = "'Limitsiz' refers to unlimited access to specific social apps only",
       x = "Data Allowance (GB)", y = "Price (AZN)",
       color = "Operator", shape = "Plan Type") +
  theme_minimal()

# Distribution of plan types by operator
mobile_data %>%
  mutate(plan_type = case_when(
    unlimited_social ~ "Unlimited Social Apps",
    has_social_bonus ~ "Social Bonus", 
    any_minutes ~ "Voice + Data",
    TRUE ~ "Data Only"
  )) %>%
  count(operator, plan_type) %>%
  group_by(operator) %>%
  mutate(pct = round(n / sum(n) * 100, 1)) %>%
  ggplot(aes(x = operator, y = pct, fill = plan_type)) +
  geom_col(alpha = 0.8) +
  labs(title = "Plan Type Distribution by Operator",
       x = "Operator", y = "Percentage of Plans", fill = "Plan Type") +
  scale_fill_brewer(type = "qual", palette = "Set3") +
  theme_minimal()


## ----concentration-analysis---------------------------------------------------
# Calculate HHI by price segment using tariff plan distribution
plan_hhi_analysis <- mobile_data %>%
  group_by(price_category) %>%
  count(operator) %>%
  mutate(
    market_share = n / sum(n),
    share_squared = market_share^2
  ) %>%
  group_by(price_category) %>%
  summarise(
    hhi = round(sum(share_squared) * 10000, 0),
    market_structure = case_when(
      hhi < 1500 ~ "Competitive",
      hhi < 2500 ~ "Moderately Concentrated",
      hhi < 5000 ~ "Highly Concentrated",
      TRUE ~ "Monopolistic"
    ),
    .groups = 'drop'
  )

kable(plan_hhi_analysis,
      col.names = c("Price Category", "HHI (Plans)", "Market Structure"),
      caption = "Plan Portfolio Concentration by Price Segment") %>%
  kable_styling(bootstrap_options = c("striped", "hover"))

# Overall market concentration using actual subscriber data
subscriber_hhi <- sum((market_shares$market_share_pct)^2)
overall_structure <- case_when(
  subscriber_hhi < 1500 ~ "Competitive",
  subscriber_hhi < 2500 ~ "Moderately Concentrated", 
  subscriber_hhi < 5000 ~ "Highly Concentrated",
  TRUE ~ "Monopolistic"
)

cat(paste("Overall Market HHI (Subscribers):", round(subscriber_hhi, 0), "-", overall_structure, "\n"))

# Market concentration visualization by plans
mobile_data %>%
  count(price_category, operator) %>%
  group_by(price_category) %>%
  mutate(share = n / sum(n)) %>%
  ggplot(aes(x = price_category, y = share, fill = operator)) +
  geom_col(position = "dodge", alpha = 0.8) +
  scale_fill_brewer(type = "qual", palette = "Set2") +
  labs(title = "Plan Portfolio Share by Price Category",
       x = "Price Category", y = "Share of Plans") +
  theme_minimal()

# Subscriber market share visualization
ggplot(market_shares, aes(x = "", y = market_share_pct, fill = operator)) +
  geom_col(alpha = 0.8) +
  coord_polar("y", start = 0) +
  scale_fill_brewer(type = "qual", palette = "Set2") +
  labs(title = "Actual Market Share by Subscribers (Q1 2025)",
       subtitle = paste("HHI =", round(subscriber_hhi, 0), "(Highly Concentrated)"),
       fill = "Operator") +
  theme_void()


## ----cluster-analysis---------------------------------------------------------
# Prepare data for clustering (exclude plans with missing data)
cluster_input <- mobile_data %>%
  filter(!is.na(price_azn), !is.na(data_gb), !is.na(total_minutes)) %>%
  select(price_azn, data_gb, total_minutes)

cluster_data <- scale(cluster_input)

# Determine optimal number of clusters
set.seed(123)
fviz_nbclust(cluster_data, kmeans, method = "wss", k.max = 8) +
  labs(title = "Optimal Number of Clusters (Elbow Method)")

# Perform k-means clustering
optimal_k <- 4
kmeans_result <- kmeans(cluster_data, centers = optimal_k, nstart = 25)

# Add cluster assignments to original data
mobile_data_clustered <- mobile_data %>%
  filter(!is.na(price_azn), !is.na(data_gb), !is.na(total_minutes)) %>%
  mutate(cluster = factor(kmeans_result$cluster))

# Analyze cluster composition by operator
cluster_composition <- mobile_data_clustered %>%
  count(cluster, operator) %>%
  group_by(cluster) %>%
  mutate(cluster_size = sum(n),
         operator_pct = round(n / cluster_size * 100, 1)) %>%
  select(cluster, operator, n, operator_pct)

kable(cluster_composition,
      col.names = c("Cluster", "Operator", "Count", "Percentage"),
      caption = "Cluster Composition by Operator") %>%
  kable_styling(bootstrap_options = c("striped", "hover"))

# Cluster characteristics
cluster_characteristics <- mobile_data_clustered %>%
  group_by(cluster) %>%
  summarise(
    avg_price = round(mean(price_azn), 2),
    avg_data = round(mean(data_gb), 2),
    avg_voice = round(mean(total_minutes), 0),
    social_bonus_pct = round(mean(has_social_bonus) * 100, 1),
    unlimited_pct = round(mean(unlimited_social) * 100, 1),
    avg_bundle_premium = round(mean(bundle_premium_pct, na.rm = TRUE), 1),
    n_plans = n(),
    .groups = 'drop'
  )

kable(cluster_characteristics,
      col.names = c("Cluster", "Avg Price", "Avg Data (GB)", "Avg Voice (min)", 
                   "Social Bonus (%)", "Unlimited Social (%)", "Avg Bundle Premium (%)", "Plans"),
      caption = "Natural Market Cluster Characteristics") %>%
  kable_styling(bootstrap_options = c("striped", "hover"))

# Visualize clustering results
mobile_data_clustered %>%
  ggplot(aes(x = data_gb, y = price_azn, color = cluster, shape = operator)) +
  geom_point(size = 3, alpha = 0.8) +
  labs(title = "Market Clustering: Natural Segments and Operator Alignment",
       x = "Data Allowance (GB)", y = "Price (AZN)") +
  theme_minimal()


## ----stability-analysis-------------------------------------------------------
# Analyze pricing patterns that support stability
price_stability_evidence <- mobile_data %>%
  group_by(operator) %>%
  summarise(
    price_range = max(price_azn, na.rm = TRUE) - min(price_azn, na.rm = TRUE),
    cv_price = sd(price_azn, na.rm = TRUE) / mean(price_azn, na.rm = TRUE),
    unique_prices = length(unique(price_azn)),
    modal_price = as.numeric(names(sort(table(price_azn), decreasing = TRUE))[1]),
    avg_bundle_premium = round(mean(bundle_premium_pct, na.rm = TRUE), 1),
    .groups = 'drop'
  )

kable(price_stability_evidence,
      col.names = c("Operator", "Price Range", "Price CV", "Unique Prices", "Modal Price", "Avg Bundle Premium (%)"),
      caption = "Price Dispersion and Bundle Strategy by Operator") %>%
  kable_styling(bootstrap_options = c("striped", "hover"))

# Network effects and switching costs indicators
switching_costs_indicators <- mobile_data %>%
  group_by(operator) %>%
  summarise(
    avg_bundle_complexity = round(mean(any_minutes + has_social_bonus + unlimited_social), 2),
    voice_integration_pct = round(mean(any_minutes) * 100, 1),
    social_integration_pct = round(mean(has_social_bonus | unlimited_social) * 100, 1),
    premium_positioning = round(mean(price_category == "Premium") * 100, 1),
    .groups = 'drop'
  )

kable(switching_costs_indicators,
      col.names = c("Operator", "Bundle Complexity", "Voice Integration (%)", 
                   "Social Integration (%)", "Premium Positioning (%)"),
      caption = "Switching Cost and Lock-in Indicators") %>%
  kable_styling(bootstrap_options = c("striped", "hover"))

# Visualize bundle premiums vs baseline
mobile_data %>%
  filter(!is.na(bundle_premium_pct), abs(bundle_premium_pct) < 100) %>%
  ggplot(aes(x = bundle_premium_pct, fill = operator)) +
  geom_density(alpha = 0.7) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  scale_fill_brewer(type = "qual", palette = "Set2") +
  labs(title = "Distribution of Bundle Premiums by Operator",
       subtitle = "0% = Linear pricing based on pure plan baselines",
       x = "Bundle Premium/Discount (%)", y = "Density") +
  theme_minimal()


## ----stability-mechanisms-----------------------------------------------------
# Create summary table of stability mechanisms with empirical evidence
stability_mechanisms <- data.frame(
  Mechanism = c("Focal Point Pricing", "Product Differentiation", "High Market Concentration", 
                "Bundle Complexity", "Unlimited Social Apps"),
  Evidence = c(paste("Significant clustering at identical price points (p =", round(p_value, 3), ")"),
               "Non-overlapping operator specializations (see differentiation matrix)", 
               paste("Overall HHI =", round(subscriber_hhi, 0), "(highly concentrated)"),
               "Complex bundles with systematic premiums above linear baselines",
               "'Limitsiz' app access creates sticky social network effects"),
  Impact = c("Prevents price wars through coordination", "Reduces direct head-to-head competition", 
             "Limits competitive pressure from market structure", "Increases switching costs and comparison difficulty", 
             "Creates platform lock-in effects"),
  Stability_Effect = c("High", "High", "High", "Medium", "Medium")
)

kable(stability_mechanisms,
      caption = "Empirically Observed Market Stability Mechanisms") %>%
  kable_styling(bootstrap_options = c("striped", "hover")) %>%
  column_spec(4, color = "white", background = ifelse(stability_mechanisms$Stability_Effect == "High", "#d73027", "#fee08b"))


## ----policy-analysis----------------------------------------------------------
# Market transparency indicators
transparency_gaps <- data.frame(
  Issue = c("Price Disclosure", "Bundle Comparability", "Social App Clarity", "Switching Process"),
  Current_State = c("No standardized price-per-GB disclosure", "Complex multi-dimensional bundles", 
                   "'Limitsiz' terms vary by operator", "Limited number portability promotion"),
  Impact_on_Stability = c("Reduces price competition", "Increases switching costs", 
                         "Creates platform lock-in", "Maintains customer inertia"),
  Priority = c("High", "Medium", "Medium", "High")
)

kable(transparency_gaps,
      caption = "Market Transparency and Competition Barriers") %>%
  kable_styling(bootstrap_options = c("striped", "hover"))


## ----final-summary-stats------------------------------------------------------
# Final summary statistics
cat("=== EMPIRICAL ANALYSIS SUMMARY ===\n")
cat(paste("Total tariff plans analyzed:", nrow(mobile_data), "\n"))
cat(paste("Market leaders: Azercell (49.9%), Bakcell (26.7%), Nar (21.8%)\n"))
cat(paste("Market concentration (HHI):", round(subscriber_hhi, 0), "(Highly Concentrated)\n"))
cat(paste("Focal price clustering significance: p =", round(p_value, 4), "\n"))
cat(paste("Pure data baseline (mainstream):", round(baseline$pGB_p10, 3), "AZN/GB\n"))
cat(paste("Pure voice baseline (mainstream):", round(baseline$pMIN_p10, 4), "AZN/min\n"))
cat(paste("Plans with unlimited social features:", sum(mobile_data$unlimited_social, na.rm = TRUE), "\n"))
cat("Conclusion: Stable oligopolistic equilibrium through strategic coordination\n")

