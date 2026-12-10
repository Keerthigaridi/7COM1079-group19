library(tidyverse)

deaths <- read_csv("7- death-rate-from-communicable-vs-non-communicable-diseases.csv",
                   show_col_types = FALSE)

names(deaths) <- c("entity", "code", "year", "ncd_rate", "comm_rate",
                   "population", "continent")

deaths <- deaths %>%
  group_by(entity) %>%
  fill(continent, .direction = "downup") %>%
  ungroup()

deaths_2019 <- deaths %>%
  filter(year == 2019, nchar(code) == 3) %>%
  drop_na(ncd_rate, comm_rate)

cat("Number of countries:", nrow(deaths_2019), "\n\n")

deaths_2019 %>%
  summarise(across(c(comm_rate, ncd_rate),
                   list(mean = mean, median = median, sd = sd,
                        min = min, max = max))) %>%
  pivot_longer(everything(), names_to = "statistic", values_to = "value") %>%
  print(n = Inf)

deaths_2019 %>%
  group_by(continent) %>%
  summarise(countries = n(),
            median_comm = median(comm_rate),
            median_ncd = median(ncd_rate)) %>%
  print()
