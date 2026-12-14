# Slide 2: Data & Method - cleaning funnel
library(tidyverse)

# Sales left after each step of cleaning/cleaning.R
Funnel = tibble(
  step = c("0. All Taipei purchase contracts",
           "1. Remove land-only and parking-only sales",
           "2. Remove non-residential use (shops, offices)",
           "3. Keep high-rise, mid-rise, walk-up only",
           "4. Remove contracts with more than one home",
           "5. Remove special deals (pre-sale, relatives, defects ...)",
           "6. Remove parking sold without its own price",
           "7a. Remove missing values",
           "7b. Remove units under 15 m²",
           "7c. Remove buildings finished after the sale"),
  sales = c(22595, 18217, 14923, 14711, 14522, 8878, 8183, 8115, 8110, 8066)
)

# Keep the steps in order (top to bottom)
Funnel = Funnel %>% mutate(step = factor(step, levels = rev(step)))

ggplot(Funnel, aes(x = sales, y = step)) +
  geom_col(fill = "#2c4763") +
  geom_text(aes(label = format(sales, big.mark = ",")), hjust = 1.15, color = "white", size = 3.5) +
  labs(title = "From 22,595 contracts to 8,066 comparable apartments",
       x = "Sales left", y = NULL) +
  theme_minimal()

ggsave("Slide 5/slide5-outputs/fig_cleaning_funnel.png",
       width = 8, height = 5, dpi = 300, bg = "transparent")
