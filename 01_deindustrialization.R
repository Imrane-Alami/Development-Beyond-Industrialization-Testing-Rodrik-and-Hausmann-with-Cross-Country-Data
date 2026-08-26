View(ETD_230918)
summary(ETD_230918)
install.packages(c("tidyverse", "WDI", "economiccomplexity"))
names(ETD_230918) 


library(tidyverse)

# 1. Check what the 'var' column contains (employment vs value added)
unique(ETD_230918$var)

# 2. Keep only employment rows, and compute the manufacturing share
manuf <- ETD_230918 %>%
  filter(var == "EMP") %>%                        # employment rows only
  mutate(manuf_emp_share = 100 * Manufacturing / Total) %>%
  select(country, cnt, year, manuf_emp_share)

# 3. Inspect the result
head(manuf)
summary(manuf$manuf_emp_share)



library(WDI)

# 1. Download GDP per capita (constant 2015 US$) for all countries, all years
gdp <- WDI(indicator = "NY.GDP.PCAP.KD", start = 1990, end = 2023)

# 2. Keep and rename the columns we need
gdp <- gdp %>%
  select(cnt = iso3c, year, gdp_pc = NY.GDP.PCAP.KD)

# 3. Merge GDP into our manufacturing table (matching on country code + year)
panel <- manuf %>%
  inner_join(gdp, by = c("cnt", "year")) %>%
  mutate(log_gdp = log(gdp_pc)) %>%     # log income, as in Rodrik's specification
  drop_na()                             # drop rows with missing values

# 4. Inspect
head(panel)
summary(panel)
library(tidyverse)

# The manufacturing "hump": share vs income across all countries
ggplot(panel, aes(x = log_gdp, y = manuf_emp_share)) +
  geom_point(alpha = 0.3, colour = "grey40") +                 # each country-year
  geom_smooth(method = "lm",
              formula = y ~ x + I(x^2),                         # fit a curve (quadratic)
              colour = "steelblue", linewidth = 1.2) +
  labs(title = "The manufacturing hump",
       subtitle = "Manufacturing employment share vs income, developing countries 1990-2018",
       x = "Log GDP per capita (constant 2015 US$)",
       y = "Manufacturing employment share (%)") +
  theme_minimal()
# Split the period into three decades
panel <- panel %>%
  mutate(period = case_when(
    year <= 1999 ~ "1990s",
    year <= 2009 ~ "2000s",
    TRUE         ~ "2010s"
  ))

# One hump per period, overlaid
ggplot(panel, aes(x = log_gdp, y = manuf_emp_share, colour = period)) +
  geom_smooth(method = "lm",
              formula = y ~ x + I(x^2),
              se = FALSE, linewidth = 1.2) +
  labs(title = "Is the manufacturing peak shifting?",
       subtitle = "Manufacturing hump by decade",
       x = "Log GDP per capita (constant 2015 US$)",
       y = "Manufacturing employment share (%)",
       colour = "Period") +
  theme_minimal()
