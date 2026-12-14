# ---------------------------------------------------------------
# price-to-income.R
# Slide "It takes YEARS of income to buy a home"
#
# Question: how many years of income does a typical Taipei home cost?
#   years of income = median home price / household income
#
# Data:
#   - Home prices: cleaning/taipei_homes_clean.csv, made by
#     cleaning/cleaning.R from 實價登錄 (actual sale prices),
#     Taipei purchase contracts, Q4 2025 to Q3 2026: 8,066 sales
#   - Income: Taipei City Government, Survey of Family Income and
#     Expenditure 2025. Average disposable income per household
#     in Taipei = NT$1,554,600
#   - Check: the Ministry of the Interior's own number for Taipei
#     (Q1 2026) is 14.72 years
#
# How to run: open DSML_FINAL.Rproj first, so R starts in the
# project folder. Then click "Source".
# ---------------------------------------------------------------

library(tidyverse)


# ---- Step 1. Load the clean data ------------------------------

Homes = read_csv("cleaning/taipei_homes_clean.csv", show_col_types = FALSE)
nrow(Homes)   # 8,066 sales

dir.create("Slide 1/slide1-outputs", showWarnings = FALSE)


# ---- Step 2. The headline number ------------------------------

income = 1554600   # average household disposable income in Taipei, 2025 (NT$)

Summary = Homes %>%
  summarize(
    sales           = n(),
    median_price    = median(total_price),
    years_of_income = median_price / income
  )

Summary
# The median home sold for NT$22.6 million.
# 22.6 million / 1.55 million = about 14.5 years of income.
# The Ministry of the Interior's own number for Taipei is 14.72 years,
# so "about 15 years" is backed up by the data.


# ---- Step 3. Is it the same in every quarter? -----------------

Homes %>%
  group_by(quarter) %>%
  summarize(
    sales           = n(),
    median_price    = median(total_price),
    years_of_income = median_price / income
  )


# ---- Step 4. Years of income by district ----------------------

By_district = Homes %>%
  group_by(district) %>%
  summarize(
    sales           = n(),
    median_price    = median(total_price),
    years_of_income = median_price / income
  ) %>%
  arrange(desc(years_of_income))

By_district

# Da'an compared with Wanhua: about 2 times as many years
max(By_district$years_of_income) / min(By_district$years_of_income)


# ---- Step 5. Chart for the slide ------------------------------

ggplot(By_district, aes(x = years_of_income, y = reorder(district, years_of_income))) +
  geom_vline(xintercept = Summary$years_of_income, linetype = "dashed",
             color = "#e07a3f", linewidth = 0.8) +
  geom_col(fill = "#2c4763", width = 0.72) +
  geom_text(aes(label = round(years_of_income, 1)), hjust = 1.25,
            color = "white", size = 3.6, fontface = "bold") +
  annotate("text", x = Summary$years_of_income, y = nrow(By_district) + 0.75, hjust = -0.04,
           label = paste("All Taipei:", round(Summary$years_of_income, 1), "years"),
           color = "#e07a3f", size = 3.6, fontface = "bold") +
  scale_y_discrete(expand = expansion(add = c(0.6, 1.2))) +   # room for the label on top
  labs(
    title    = "Years of household income to buy the median home",
    subtitle = "Actual sale prices, Taipei, Q4 2025 - Q3 2026",
    x        = NULL,
    y        = NULL,
    caption  = "Median sale price / Taipei average household disposable income (NT$1.55M, 2025)"
  ) +
  theme_minimal(base_size = 12) +
  theme(panel.grid = element_blank(),
        axis.text.x = element_blank())

# Transparent background, so it sits on the slide color
ggsave("Slide 1/slide1-outputs/fig_years_of_income_by_district.png",
       width = 6.5, height = 5.5, dpi = 300, bg = "transparent")


# ---- Step 6. Save the tables ----------------------------------

write_csv(Summary, "Slide 1/slide1-outputs/years_of_income_summary.csv")
write_csv(By_district, "Slide 1/slide1-outputs/years_of_income_by_district.csv")
