library(tidyverse)

# Weighted quantile (p = 0.5 is the median, 0.25 is the bottom quarter line)
w_quant <- function(x, w, p) {
  o <- order(x); x <- x[o]; w <- w[o]
  x[which(cumsum(w) / sum(w) >= p)[1]]
}

# 1. Read the data. Keep adults.
cps <- read_csv("cps_00011.csv") |>
  filter(AGE >= 25, AGE <= 64, YEAR >= 2020) |>
  mutate(
    income_year = YEAR - 1,
    INCWAGE     = na_if(INCWAGE, 99999999),   # codes that mean "no data"
    UHRSWORKLY  = na_if(UHRSWORKLY, 999),
    EITCRED     = na_if(EITCRED, 9999)
  )

# 2. Put all dollar amounts in 2025 dollars
cps <- cps |>
  mutate(
    to2025 = CPI99 / CPI99[income_year == 2025][1],
    across(c(INCWAGE, EITCRED, SPMSNAP, SPMTOTRES), ~ .x * to2025)
  )

# 3. Wage workers only, and their hourly wage
workers <- cps |>
  filter(CLASSWLY %in% 20:28, WKSWORK1 > 0, UHRSWORKLY > 0, INCWAGE > 0) |>
  mutate(hours = WKSWORK1 * UHRSWORKLY,
         wage  = INCWAGE / hours) |>
  filter(wage >= 3, wage <= 500)             # drop impossible wages

workers <- workers |>
  group_by(income_year) |>
  mutate(bottom = wage <= w_quant(wage, ASECWT, 0.25)) |>
  ungroup()

# 5a. The 25th percentile wage in each year (all workers)
p25 <- workers |>
  group_by(income_year) |>
  summarise(wage = w_quant(wage, ASECWT, 0.25))

# 5b. Averages for the bottom quarter, one row per year
low <- workers |>
  filter(bottom) |>
  group_by(income_year) |>
  summarise(
    hours     = weighted.mean(hours, ASECWT, na.rm = TRUE),
    earnings  = weighted.mean(INCWAGE, ASECWT, na.rm = TRUE),
    eitc      = weighted.mean(EITCRED, ASECWT, na.rm = TRUE),
    snap      = weighted.mean(SPMSNAP, ASECWT, na.rm = TRUE),
    resources = weighted.mean(SPMTOTRES, ASECWT, na.rm = TRUE)
  ) |>
  left_join(p25, by = "income_year")
print(low)

# 6. Index everything so 2019 = 100
low_index <- low |>
  mutate(across(-income_year, ~ 100 * .x / first(.x)))

# 7. Chart 1: wage vs hours vs yearly earnings
low_index |>
  pivot_longer(c(wage, hours, earnings), names_to = "measure") |>
  ggplot(aes(income_year, value, colour = measure)) +
  geom_hline(yintercept = 100, linetype = "dashed") +
  geom_line(linewidth = 1.2) +
  labs(title = "Low-wage workers: wage, hours and earnings",
       subtitle = "Wage = 25th percentile; hours and earnings = bottom quarter of wage workers\n2025 dollars, 2019 = 100",
       x = "Income year", y = "Index") +
  theme_minimal(base_size = 14)
ggsave("chart1.png", width = 9, height = 5.5, bg = "white")

# 8. Chart 2: earnings vs EITC, SNAP and total resources
low_index |>
  pivot_longer(c(earnings, eitc, snap, resources), names_to = "measure") |>
  mutate(measure = recode(measure,
                          earnings  = "Paycheck",
                          eitc      = "Work tax credit (EITC)",
                          snap      = "Food help (SNAP)",
                          resources = "Total household money")) |>
  ggplot(aes(income_year, value, colour = measure)) +
  geom_hline(yintercept = 100, linetype = "dashed") +
  geom_line(linewidth = 1.2) +
  labs(title = "Did higher earnings become more total resources?",
       subtitle = "Average per bottom-quarter worker, 2025 dollars, 2017 = 100",
       x = "Income year", y = "Index", colour = NULL) +
  theme_minimal(base_size = 14)
ggsave("chart2.png", width = 9, height = 5.5, bg = "white")



library(sf)
library(tigris)

# 1. Run the first script. It makes the `workers` table and the w_quant() function.


# 2. For each state: total household resources of its bottom quarter, 2022 vs 2025
state_change <- workers |>
  filter(income_year %in% c(2022, 2025)) |>
  group_by(STATEFIP, income_year) |>
  mutate(bottom_state = wage <= w_quant(wage, ASECWT, 0.25)) |>
  filter(bottom_state) |>
  summarise(resources = weighted.mean(SPMTOTRES / (SPMTHRESH * to2025),
                                      ASECWT, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = income_year, values_from = resources, names_prefix = "y") |>
  mutate(change = 100 * (y2025 / y2022 - 1),
         GEOID  = sprintf("%02d", STATEFIP))

# 3. State shapes (lower 48 plus DC; Alaska and Hawaii left out), then add the numbers
states_sf <- states(cb = TRUE, resolution = "20m") |>
  filter(GEOID %in% state_change$GEOID, !STUSPS %in% c("AK", "HI")) |>
  st_transform(5070) |>                      # a standard US map projection
  left_join(state_change, by = "GEOID")

# 4. Draw the map
ggplot(states_sf) +
  geom_sf(aes(fill = change), colour = "white", linewidth = 0.3) +
  scale_fill_gradient2(low = "#b2182b", mid = "grey90", high = "#2166ac",
                       midpoint = 0, name = "% change",
                       limits = c(-20, 20), oob = scales::squish) +
  labs(title = "Change in total household resources of low-wage workers, 2022 to 2025",
       subtitle = "Resources divided by the poverty line, bottom quarter of each state's wage workers",
       caption = "Source: IPUMS CPS-ASEC. Alaska and Hawaii not shown. Most differences are within the margin of error.") +
  theme_void(base_size = 14)
ggsave("chart3_map.png", width = 10, height = 6, bg = "white")