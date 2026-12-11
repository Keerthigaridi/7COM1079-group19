# analysis.R
# 7COM1079 Team Research and Development Project - Group 19
# Dataset: ds093 Causes of death, file 7
# RQ: Is there a correlation between the death rate from non-communicable
#     diseases and the death rate from communicable diseases across
#     countries in 2019?
# Run with: Rscript analysis.R > Rscript.log 2>&1

library(tidyverse)

# 1. Load the data -----------------------------------------------------------
deaths <- read_csv("7- death-rate-from-communicable-vs-non-communicable-diseases.csv",
                   show_col_types = FALSE)

# 2. Give the columns short names (column 4 = non-communicable rate,
#    column 5 = communicable rate; both age-standardised per 100,000 people)
names(deaths) <- c("entity", "code", "year", "ncd_rate", "comm_rate",
                   "population", "continent")

# 3. Clean the data ----------------------------------------------------------
# Continent is only filled in on one row per country, so copy it to all rows
deaths <- deaths %>%
  group_by(entity) %>%
  fill(continent, .direction = "downup") %>%
  ungroup()

# Keep 2019 and real countries only. Countries have a 3-letter ISO code;
# regions such as "World" have no code or an OWID_ code.
deaths_2019 <- deaths %>%
  filter(year == 2019, nchar(code) == 3) %>%
  drop_na(ncd_rate, comm_rate)

cat("Number of countries:", nrow(deaths_2019), "\n\n")

# 4. Descriptive statistics --------------------------------------------------
deaths_2019 %>%
  summarise(across(c(comm_rate, ncd_rate),
                   list(mean = mean, median = median, sd = sd,
                        min = min, max = max))) %>%
  pivot_longer(everything(), names_to = "statistic", values_to = "value") %>%
  print(n = Inf)

# Medians by continent
deaths_2019 %>%
  group_by(continent) %>%
  summarise(countries = n(),
            median_comm = median(comm_rate),
            median_ncd = median(ncd_rate)) %>%
  print()

# Shared look for all figures: one bar colour and a thin border
bar_colour <- "steelblue"
fig_theme <- theme_minimal() +
  theme(plot.background = element_rect(fill = "white", colour = "grey40",
                                        linewidth = 0.8),
        plot.margin = margin(10, 15, 10, 10))

# 5. Supplementary figures: histograms with a normal curve -------------------
fig2 <- ggplot(deaths_2019, aes(x = comm_rate)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 50,
                 fill = bar_colour, colour = "white") +
  stat_function(fun = dnorm,
                args = list(mean = mean(deaths_2019$comm_rate),
                            sd = sd(deaths_2019$comm_rate)),
                colour = "red", linewidth = 1) +
  expand_limits(x = c(-200, 1200)) +
  labs(title = "Distribution of communicable disease death rates, 2019",
       x = "Communicable disease deaths per 100,000 people (age-standardised)",
       y = "Density") +
  fig_theme
ggsave("fig2_hist_communicable.png", plot = fig2,
       width = 8, height = 5, dpi = 300, bg = "white")

fig3 <- ggplot(deaths_2019, aes(x = ncd_rate)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 50,
                 fill = bar_colour, colour = "white") +
  stat_function(fun = dnorm,
                args = list(mean = mean(deaths_2019$ncd_rate),
                            sd = sd(deaths_2019$ncd_rate)),
                colour = "red", linewidth = 1) +
  expand_limits(x = c(0, 1600)) +
  labs(title = "Distribution of non-communicable disease death rates, 2019",
       x = "Non-communicable disease deaths per 100,000 people (age-standardised)",
       y = "Density") +
  fig_theme
ggsave("fig3_hist_noncommunicable.png", plot = fig3,
       width = 8, height = 5, dpi = 300, bg = "white")

# 6. Main figure: scatter plot -----------------------------------------------
fig1 <- ggplot(deaths_2019, aes(x = comm_rate, y = ncd_rate)) +
  geom_point(aes(colour = continent), size = 2, alpha = 0.8) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              colour = "black", linewidth = 0.8) +
  expand_limits(x = c(0, 1200), y = c(0, 1600)) +
  labs(title = "Communicable vs non-communicable disease death rates by country, 2019",
       x = "Communicable disease deaths per 100,000 people (age-standardised)",
       y = "Non-communicable disease deaths\nper 100,000 people (age-standardised)",
       colour = "Continent") +
  fig_theme
ggsave("fig1_scatter.png", plot = fig1,
       width = 8, height = 5, dpi = 300, bg = "white")

# 7. Hypothesis test ---------------------------------------------------------
# H0: rho = 0, H1: rho != 0. Spearman is used because neither variable is
# normally distributed (see the histograms). Two-tailed, alpha = 0.05.
result <- cor.test(deaths_2019$comm_rate, deaths_2019$ncd_rate,
                   method = "spearman")
print(result)

if (result$p.value < 0.05) {
  cat("p-value is below 0.05, so H0 is rejected.\n")
} else {
  cat("p-value is not below 0.05, so H0 is not rejected.\n")
}
