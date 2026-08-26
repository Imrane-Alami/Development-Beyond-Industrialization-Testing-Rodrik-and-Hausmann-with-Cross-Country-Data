# ============================================================
# 02_complexity.R
# Hausmann side: the Economic Complexity Index and its link to income
# Runs on the example trade data bundled in the economiccomplexity package.
# (Real BACI trade data plugs in the exact same way — see note at the bottom.)
# ============================================================

library(economiccomplexity)
library(tidyverse)

# ------------------------------------------------------------
# 1. The example data
# ------------------------------------------------------------
# Trade matrix: which country exports which product, and how much
head(world_trade_avg_1998_to_2000)   # columns: country, product, value

# Per-capita GDP for the same countries
head(world_gdp_avg_1998_to_2000)     # columns: country, value

# ------------------------------------------------------------
# 2. Balassa Index (Revealed Comparative Advantage)
# ------------------------------------------------------------
# Is a country a competitive exporter of a given product? (RCA > 1 = yes)
bi <- balassa_index(world_trade_avg_1998_to_2000)

# ------------------------------------------------------------
# 3. Complexity measures: ECI (countries) and PCI (products)
# ------------------------------------------------------------
com <- complexity_measures(bi, method = "eigenvalues")

eci <- com$complexity_index_country   # Economic Complexity Index, per country
pci <- com$complexity_index_product   # Product Complexity Index, per product

# The most and least complex economies
sort(eci, decreasing = TRUE) |> head(10)
sort(eci) |> head(10)

# ------------------------------------------------------------
# 4. Does complexity go with income? (Hausmann's core claim)
# ------------------------------------------------------------
# Put the ECI vector into a tidy table
eci_df <- tibble(country = names(eci), eci = as.numeric(eci))

# GDP table
gdp_df <- as_tibble(world_gdp_avg_1998_to_2000) |>
  rename(gdp_pc = value)

# Merge the two and take the log of income
cx <- eci_df |>
  inner_join(gdp_df, by = "country") |>
  mutate(log_gdp = log(gdp_pc))

# Correlation between complexity and income (should be positive)
cor(cx$eci, cx$log_gdp)

# Plot: more complex economies tend to be richer
ggplot(cx, aes(x = eci, y = log_gdp)) +
  geom_point(alpha = 0.5, colour = "grey40") +
  geom_smooth(method = "lm", colour = "steelblue", linewidth = 1.2) +
  labs(title = "Economic complexity and income",
       subtitle = "Countries that export more complex goods are richer (1998-2000)",
       x = "Economic Complexity Index (ECI)",
       y = "Log GDP per capita") +
  theme_minimal()

ggsave("complexity_income.png", width = 8, height = 5, dpi = 300)

# ------------------------------------------------------------
# 5. (Optional) Proximity — the basis of the "product space"
# ------------------------------------------------------------
# How related are products, based on which countries co-export them?
pro <- proximity(bi)
# pro$proximity_country and pro$proximity_product are the proximity matrices
# used later to build the product space network and relatedness density.

# ============================================================
# NEXT STEP: the growth test (needs real, multi-year trade data)
# ============================================================
# The example data above is a single 1998-2000 average, so it shows the
# LEVEL relationship (complex economies are richer) but not the GROWTH test.
# With real BACI data covering many years, the logic is:
#   1. compute ECI for each country in a base year (e.g. 2005)
#   2. compute each country's GDP-per-capita growth over 2005-2020 (WDI)
#   3. regress subsequent growth on base-year ECI, controlling for
#      base-year income  ->  a positive ECI coefficient supports Hausmann