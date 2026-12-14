# Grouped version of donoranaliz.R for submission
# 1) acquiring the tidy data
# 2) exploratory coding
# 3) code directly supporting the claims in Part B

options(stringsAsFactors = FALSE)

library("ggplot2")
library("MASS")
library("readxl")
library("dplyr")
library("tidyr")
library("janitor")
library("tibble")

# Use GODT_downloads.xlsx when it is in the working directory; otherwise choose it manually.
data_path <- if (file.exists("GODT_downloads.xlsx")) "GODT_downloads.xlsx" else file.choose()

# ============================================================
# 1. ACQUIRING THE TIDY DATA
# ============================================================

godt_raw <- read_excel(data_path, sheet = "Database") %>%
  clean_names() %>%
  rename(year = reportyear) %>%
  mutate(
    region = trimws(region),
    country = trimws(country),
    year = as.integer(year),
    population = as.numeric(population)
  )

general_cols <- c(
  "total_actual_dd",
  "actual_dbd",
  "actual_dcd",
  "total_utilized_dd",
  "utilized_dbd",
  "utilized_dcd"
)

organ_cols <- c(
  "dd_kidney_tx",
  "ld_kidney_tx",
  "total_kidney_tx",
  "dd_liver_tx",
  "domino_liver_tx",
  "ld_liver_tx",
  "total_liver_tx",
  "total_heart_tx",
  "dd_lung_tx",
  "ld_lung_tx",
  "total_lung_tx",
  "pancreas_tx",
  "kidney_pancreas_tx",
  "small_bowel_tx"
)

general_key <- tribble(
  ~metric_raw,          ~count_group,       ~source_type,
  "total_actual_dd",    "actual_donors",   "total",
  "actual_dbd",         "actual_donors",   "dbd",
  "actual_dcd",         "actual_donors",   "dcd",
  "total_utilized_dd",  "utilized_donors", "total",
  "utilized_dbd",       "utilized_donors", "dbd",
  "utilized_dcd",       "utilized_donors", "dcd"
)

organ_key <- tribble(
  ~metric_raw,          ~organ,             ~source_type,
  "dd_kidney_tx",       "kidney",          "deceased",
  "ld_kidney_tx",       "kidney",          "living",
  "total_kidney_tx",    "kidney",          "total",
  "dd_liver_tx",        "liver",           "deceased",
  "domino_liver_tx",    "liver",           "domino",
  "ld_liver_tx",        "liver",           "living",
  "total_liver_tx",     "liver",           "total",
  "total_heart_tx",     "heart",           "total",
  "dd_lung_tx",         "lung",            "deceased",
  "ld_lung_tx",         "lung",            "living",
  "total_lung_tx",      "lung",            "total",
  "pancreas_tx",        "pancreas",        "total",
  "kidney_pancreas_tx", "kidney_pancreas", "total",
  "small_bowel_tx",     "small_bowel",     "total"
)

general_counts <- godt_raw %>%
  select(region, country, year, population, all_of(general_cols)) %>%
  pivot_longer(
    cols = all_of(general_cols),
    names_to = "metric_raw",
    values_to = "value"
  ) %>%
  left_join(general_key, by = "metric_raw") %>%
  mutate(value = as.numeric(value)) %>%
  filter(!is.na(value)) %>%
  select(region, country, year, population, count_group, source_type, value) %>%
  arrange(region, country, year, count_group, source_type)

organ_counts <- godt_raw %>%
  select(region, country, year, population, all_of(organ_cols)) %>%
  pivot_longer(
    cols = all_of(organ_cols),
    names_to = "metric_raw",
    values_to = "value"
  ) %>%
  left_join(organ_key, by = "metric_raw") %>%
  mutate(value = as.numeric(value)) %>%
  filter(!is.na(value)) %>%
  select(region, country, year, population, organ, source_type, value) %>%
  arrange(region, country, year, organ, source_type)

# Optional exports of the tidy tables
# write.csv(general_counts, "general_counts.csv", row.names = FALSE)
# write.csv(organ_counts, "organ_counts.csv", row.names = FALSE)


# ============================================================
# 2. EXPLORATORY CODING
# ============================================================

# 2A. Donor consistency checks: comparing reported totals with totals rebuilt from DBD + DCD.
donors <- general_counts %>%
  filter(count_group %in% c("actual_donors", "utilized_donors"))

donor_source_counts <- donors %>%
  count(count_group, source_type)

donor_check <- donors %>%
  group_by(region, country, year, count_group) %>%
  summarise(
    reported_total = sum(value[source_type == "total"], na.rm = TRUE),
    rebuilt_total = sum(value[source_type != "total"], na.rm = TRUE),
    n_total = sum(source_type == "total"),
    n_parts = sum(source_type != "total"),
    .groups = "drop"
  ) %>%
  arrange(count_group, year, country)

# 2B. Early utilization build using reported actual totals and rebuilt utilized totals.
actual_total_explore <- general_counts %>%
  filter(count_group == "actual_donors", source_type == "total") %>%
  transmute(region, country, year, population, actual_donors = value)

utilized_total_explore <- general_counts %>%
  filter(count_group == "utilized_donors", source_type != "total") %>%
  group_by(region, country, year, population) %>%
  summarise(utilized_donors = sum(value, na.rm = TRUE), .groups = "drop")

donor_total_explore <- actual_total_explore %>%
  left_join(
    utilized_total_explore,
    by = c("region", "country", "year", "population")
  ) %>%
  mutate(
    utilized_donors = if_else(is.na(utilized_donors), 0, utilized_donors),
    gap = actual_donors - utilized_donors,
    utilization_pct = if_else(actual_donors > 0, 100 * utilized_donors / actual_donors, NA_real_)
  )

utilization_bounds_explore <- donor_total_explore %>%
  summarise(
    min_util = min(utilization_pct, na.rm = TRUE),
    max_util = max(utilization_pct, na.rm = TRUE),
    mean_util = mean(utilization_pct, na.rm = TRUE)
  )

utilization_over_100_explore <- donor_total_explore %>%
  filter(utilization_pct > 100)

overall_explore <- donor_total_explore %>%
  group_by(year) %>%
  summarise(
    actual_global = sum(actual_donors, na.rm = TRUE),
    utilized_global = sum(utilized_donors, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(utilization_global_pct = 100 * utilized_global / actual_global)

donor_total2_explore <- donor_total_explore %>%
  left_join(overall_explore, by = "year") %>%
  mutate(deviation = utilization_pct - utilization_global_pct)

devi_explore <- donor_total2_explore %>%
  group_by(country) %>%
  summarise(
    n = sum(actual_donors, na.rm = TRUE),
    dist = mean(deviation^2, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(n > 50, dist > 0)

fit_explore <- MASS::rlm(log(dist) ~ log(n), data = devi_explore)

devi_explore <- devi_explore %>%
  mutate(resid = resid(fit_explore))

unusual_explore <- devi_explore %>%
  filter(resid > 1.1) %>%
  arrange(desc(resid))

plot_global_utilization_explore <- ggplot(overall_explore, aes(x = year, y = utilization_global_pct)) +
  geom_line() +
  labs(
    title = "Global donor utilization percentage over time",
    x = "Year",
    y = "Utilization percentage"
  )
plot_global_utilization_explore

plot_residuals_explore <- ggplot(devi_explore, aes(x = n, y = resid)) +
  geom_point() +
  scale_x_log10() +
  geom_hline(yintercept = 1.1, linetype = 2) +
  labs(
    title = "Countries with unusually different donor-utilization patterns",
    x = "Total actual donors",
    y = "Residual from robust model"
  )
plot_residuals_explore
# 2C. Source-specific exploration for DBD and DCD.
donor_dbd <- general_counts %>%
  filter(
    count_group %in% c("actual_donors", "utilized_donors"),
    source_type == "dbd",
    year >= 2013,
    year <= 2024
  ) %>%
  pivot_wider(
    names_from = count_group,
    values_from = value
  ) %>%
  mutate(
    gap = actual_donors - utilized_donors,
    utilization_pct = if_else(actual_donors > 0, 100 * utilized_donors / actual_donors, NA_real_)
  )

donor_dcd <- general_counts %>%
  filter(
    count_group %in% c("actual_donors", "utilized_donors"),
    source_type == "dcd",
    year >= 2013,
    year <= 2024
  ) %>%
  pivot_wider(
    names_from = count_group,
    values_from = value
  ) %>%
  mutate(
    gap = actual_donors - utilized_donors,
    utilization_pct = if_else(actual_donors > 0, 100 * utilized_donors / actual_donors, NA_real_)
  )

overall_dbd <- donor_dbd %>%
  group_by(year) %>%
  summarise(
    actual_global = sum(actual_donors, na.rm = TRUE),
    utilized_global = sum(utilized_donors, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(utilization_global_pct = 100 * utilized_global / actual_global)

donor_dbd2 <- donor_dbd %>%
  left_join(overall_dbd, by = "year") %>%
  mutate(deviation = utilization_pct - utilization_global_pct)

devi_dbd <- donor_dbd2 %>%
  filter(!is.na(utilization_pct)) %>%
  group_by(country) %>%
  summarise(
    n = sum(actual_donors, na.rm = TRUE),
    dist = mean(deviation^2, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(n > 50, dist > 0)

fit_dbd <- MASS::rlm(log(dist) ~ log(n), data = devi_dbd)

devi_dbd <- devi_dbd %>%
  mutate(resid = resid(fit_dbd)) %>%
  arrange(desc(resid))

overall_dcd <- donor_dcd %>%
  group_by(year) %>%
  summarise(
    actual_global = sum(actual_donors, na.rm = TRUE),
    utilized_global = sum(utilized_donors, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(utilization_global_pct = 100 * utilized_global / actual_global)

donor_dcd2 <- donor_dcd %>%
  left_join(overall_dcd, by = "year") %>%
  mutate(deviation = utilization_pct - utilization_global_pct)

devi_dcd <- donor_dcd2 %>%
  filter(!is.na(utilization_pct)) %>%
  group_by(country) %>%
  summarise(
    n = sum(actual_donors, na.rm = TRUE),
    dist = mean(deviation^2, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(n > 50, dist > 0)

fit_dcd <- MASS::rlm(log(dist) ~ log(n), data = devi_dcd)

devi_dcd <- devi_dcd %>%
  mutate(resid = resid(fit_dcd)) %>%
  arrange(desc(resid))

# 2D. Country and region exploration.
explore_focus_countries <- c(
  "South Africa",
  "Thailand",
  "Saudi Arabia",
  "Japan",
  "Iran (Islamic Republic of)",
  "China"
)

focus_series_explore <- donor_total2_explore %>%
  filter(country %in% explore_focus_countries)

plot_focus_countries_explore <- ggplot(focus_series_explore, aes(x = year, y = utilization_pct)) +
  geom_line() +
  geom_point(size = 1) +
  geom_line(
    data = overall_explore,
    aes(x = year, y = utilization_global_pct, group = 1),
    colour = "grey50",
    inherit.aes = FALSE
  ) +
  facet_wrap(~ country) +
  labs(
    title = "Selected countries compared with the global donor-utilization pattern",
    x = "Year",
    y = "Utilization percentage"
  )
plot_focus_countries_explore

country_summary_explore <- donor_total2_explore %>%
  filter(!is.na(utilization_pct)) %>%
  group_by(country) %>%
  summarise(
    years_observed = n(),
    total_actual = sum(actual_donors, na.rm = TRUE),
    mean_utilization = mean(utilization_pct, na.rm = TRUE),
    sd_utilization = sd(utilization_pct, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(mean_utilization, desc(years_observed), desc(total_actual))

region_summary_explore <- donor_total2_explore %>%
  filter(!is.na(utilization_pct)) %>%
  group_by(region, year) %>%
  summarise(
    actual_region = sum(actual_donors, na.rm = TRUE),
    utilized_region = sum(utilized_donors, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(utilization_region_pct = 100 * utilized_region / actual_region)

plot_region_utilization_explore <- ggplot(region_summary_explore, aes(x = year, y = utilization_region_pct)) +
  geom_line() +
  facet_wrap(~ region) +
  labs(
    title = "Regional donor utilization percentages over time",
    x = "Year",
    y = "Utilization percentage"
  )
plot_region_utilization_explore

country_region_summary_explore <- donor_total2_explore %>%
  filter(!is.na(utilization_pct)) %>%
  group_by(region, country) %>%
  summarise(mean_utilization = mean(utilization_pct, na.rm = TRUE), .groups = "drop")

plot_region_boxplot_explore <- ggplot(country_region_summary_explore, aes(x = region, y = mean_utilization)) +
  geom_boxplot() +
  coord_flip() +
  labs(
    title = "Distribution of average country donor utilization by region, 2013-2024",
    x = "Region",
    y = "Average utilization percentage"
  )
plot_region_boxplot_explore

# ============================================================
# 3. CODE FOR THE POINTS STATED IN THE PAPER (PART B)
# ============================================================

# 3A. Main paper dataset: total actual donors and total utilized donors, restricted to 2013-2024.
donor_total <- general_counts %>%
  filter(
    count_group %in% c("actual_donors", "utilized_donors"),
    source_type == "total",
    year >= 2013,
    year <= 2024
  ) %>%
  pivot_wider(
    names_from = count_group,
    values_from = value
  ) %>%
  mutate(
    gap = actual_donors - utilized_donors,
    utilization_pct = if_else(actual_donors > 0, 100 * utilized_donors / actual_donors, NA_real_)
  )

# Country-years with zero actual donors or missing donor totals are excluded here.
donor_final <- donor_total %>%
  filter(
    !is.na(actual_donors),
    !is.na(utilized_donors),
    actual_donors > 0,
    !is.na(utilization_pct)
  )

# 3B. Global yearly benchmark.
overall <- donor_final %>%
  group_by(year) %>%
  summarise(
    actual_global = sum(actual_donors, na.rm = TRUE),
    utilized_global = sum(utilized_donors, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(utilization_global_pct = 100 * utilized_global / actual_global)

donor_final <- donor_final %>%
  left_join(overall, by = "year") %>%
  mutate(deviation = utilization_pct - utilization_global_pct)

donor_final_coverage <- donor_final %>%
  count(year, name = "n_countries")

# 3C. Mean squared deviation by country and robust log-log model.
devi <- donor_final %>%
  group_by(country) %>%
  summarise(
    n = sum(actual_donors, na.rm = TRUE),
    dist = mean(deviation^2, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(n > 50, dist > 0)

fit <- MASS::rlm(log(dist) ~ log(n), data = devi)
plot(fit)

devi <- devi %>%
  mutate(resid = resid(fit)) %>%
  arrange(desc(resid))

unusual <- devi %>%
  filter(resid > 1.1)

unusual_selected <- donor_final %>%
  filter(country %in% c("Bulgaria", "Colombia", "Türkiye", "China", "Saudi Arabia", "Thailand"))

plot_global_utilization_paper <- ggplot(overall, aes(x = year, y = utilization_global_pct)) +
  geom_line() +
  geom_point(size = 1.2) +
  labs(
    title = "Global donor utilization percentage over time, 2013-2024",
    x = "Year",
    y = "Utilization percentage"
  )
plot_global_utilization_paper

plot_unusual_countries_paper <- ggplot(unusual_selected, aes(x = year, y = utilization_pct)) +
  geom_line() +
  geom_point(size = 1) +
  geom_line(
    data = overall,
    aes(x = year, y = utilization_global_pct, group = 1),
    colour = "grey50",
    inherit.aes = FALSE
  ) +
  facet_wrap(~ country) +
  labs(
    title = "Unusual countries compared with the global donor-utilization pattern",
    x = "Year",
    y = "Utilization percentage"
  )
plot_unusual_countries_paper

# 3D. Country-level summaries used to describe high, low, and unstable patterns.
country_gap <- donor_final %>%
  group_by(country) %>%
  summarise(
    total_actual = sum(actual_donors, na.rm = TRUE),
    mean_gap = mean(deviation, na.rm = TRUE),
    mean_utilization = mean(utilization_pct, na.rm = TRUE),
    years_observed = n(),
    .groups = "drop"
  ) %>%
  arrange(mean_gap)

country_summary <- donor_final %>%
  group_by(country) %>%
  summarise(
    years_observed = n(),
    total_actual = sum(actual_donors, na.rm = TRUE),
    total_utilized = sum(utilized_donors, na.rm = TRUE),
    mean_utilization = mean(utilization_pct, na.rm = TRUE),
    sd_utilization = sd(utilization_pct, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(devi %>% select(country, resid), by = "country") %>%
  arrange(desc(resid))

paper_focus_countries <- c(
  "France",
  "Germany",
  "China",
  "Japan",
  "Sri Lanka",
  "Türkiye",
  "Bulgaria",
  "Lebanon"
)

paper_focus_series <- donor_final %>%
  filter(country %in% paper_focus_countries)

plot_paper_focus_countries <- ggplot(paper_focus_series, aes(x = year, y = utilization_pct)) +
  geom_line() +
  geom_point(size = 1) +
  geom_line(
    data = overall,
    aes(x = year, y = utilization_global_pct, group = 1),
    colour = "grey50",
    inherit.aes = FALSE
  ) +
  facet_wrap(~ country) +
  labs(
    title = "Countries discussed in Part B compared with the global benchmark",
    x = "Year",
    y = "Utilization percentage"
  )
plot_paper_focus_countries

# 3E. Secondary check: deceased-sourced transplant activity per donor.
organ_deceased_year <- organ_counts %>%
  filter(source_type == "deceased", year >= 2013, year <= 2024) %>%
  group_by(region, country, year, population) %>%
  summarise(
    total_deceased_transplants = sum(value, na.rm = TRUE),
    .groups = "drop"
  )

donor_organ_deceased <- donor_final %>%
  left_join(
    organ_deceased_year,
    by = c("region", "country", "year", "population")
  ) %>%
  mutate(
    tx_per_actual_donor = if_else(actual_donors > 0,
                                  total_deceased_transplants / actual_donors,
                                  NA_real_),
    tx_per_utilized_donor = if_else(utilized_donors > 0,
                                    total_deceased_transplants / utilized_donors,
                                    NA_real_)
  )

yield_summary <- donor_organ_deceased %>%
  filter(country %in% unusual$country) %>%
  group_by(country) %>%
  summarise(
    mean_tx_per_actual = mean(tx_per_actual_donor, na.rm = TRUE),
    mean_tx_per_utilized = mean(tx_per_utilized_donor, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(unusual %>% select(country, resid), by = "country") %>%
  arrange(desc(resid))

selected_countries <- c(
  "Bulgaria",
  "Colombia",
  "Türkiye",
  "China",
  "Saudi Arabia",
  "Thailand"
)

unusual_selected <- donor_final %>%
  filter(country %in% selected_countries)

yield_summary <- donor_organ_deceased %>%
  filter(country %in% selected_countries) %>%
  group_by(country) %>%
  summarise(
    mean_tx_per_actual = mean(tx_per_actual_donor, na.rm = TRUE),
    mean_tx_per_utilized = mean(tx_per_utilized_donor, na.rm = TRUE),
    .groups = "drop"
  )

plot_paper_focus_yield <- donor_organ_deceased %>%
  filter(country %in% selected_countries) %>%
  ggplot(aes(x = year, y = tx_per_utilized_donor)) +
  geom_line() +
  geom_point(size = 1) +
  facet_wrap(~ country) +
  labs(
    title = "Deceased transplants per utilized donor in some countries",
    x = "Year",
    y = "Transplants per utilized donor"
  )

plot_paper_focus_yield


dbd_dcd_global <- overall_dbd %>%
  select(year, dbd_util = utilization_global_pct) %>%
  inner_join(
    overall_dcd %>% select(year, dcd_util = utilization_global_pct),
    by = "year"
  )


cor(dbd_dcd_global$dbd_util, dbd_dcd_global$dcd_util, use = "complete.obs")
cor.test(dbd_dcd_global$dbd_util, dbd_dcd_global$dcd_util, method = "pearson")
cor.test(dbd_dcd_global$dbd_util, dbd_dcd_global$dcd_util, method = "spearman")


ggplot(dbd_dcd_global, aes(x = dbd_util, y = dcd_util)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "Global DBD and DCD utilisation rates",
    x = "Global DBD utilisation (%)",
    y = "Global DCD utilisation (%)"
  )


dbd_dcd_global_long <- dbd_dcd_global %>%
  pivot_longer(
    cols = c(dbd_util, dcd_util),
    names_to = "donor_type",
    values_to = "utilization_pct"
  )

ggplot(dbd_dcd_global_long,
       aes(x = year, y = utilization_pct, linetype = donor_type)) +
  geom_line() +
  labs(
    title = "Global utilisation trends for DBD and DCD donors",
    x = "Year",
    y = "Utilisation (%)",
    linetype = "Donor type"
  )
