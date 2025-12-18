# =========================================================
# MSc Dissertation Project (GitHub-ready)
# Impact of Socioeconomic Factors on Schizophrenia Prevalence
# =========================================================

# ---------- Packages ----------
suppressPackageStartupMessages({
  library(tidyverse)
  library(maps)
  library(ggplot2)
  library(car)
  library(broom)
  library(stringr)
})

# ---------- Paths ----------
DATA_DIR   <- "data"
OUT_DIR    <- "outputs"
PLOT_DIR   <- file.path(OUT_DIR, "plots")
TABLE_DIR  <- file.path(OUT_DIR, "tables")

dir.create(OUT_DIR, showWarnings = FALSE)
dir.create(PLOT_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(TABLE_DIR, showWarnings = FALSE, recursive = TRUE)

WDI_PATH   <- file.path(DATA_DIR, "wdi.csv")
IHME_PATH  <- file.path(DATA_DIR, "ihme_gbd.csv")

# ---------- Read data ----------
wdi_raw <- readr::read_csv(WDI_PATH, show_col_types = FALSE)
ihme_raw <- readr::read_csv(IHME_PATH, show_col_types = FALSE)

# ---------- Select/rename WDI columns ----------
# Note: column names must match your WDI export exactly. If yours differ,
# update the backticked names below.

wdi <- wdi_raw %>%
  select(
    Country_name = `Country Name`,
    Year,
    PopulationTotal = `[mean] Population, total`,
    PopulationAges0_14 = `[mean] Population ages 0-14 (% of total population)`,
    PopulationAges15_64 = `[mean] Population ages 15-64 (% of total population)`,
    PopulationAges65Plus = `[mean] Population ages 65 and above (% of total population)`,
    PopulationGrowthAnnual = `[mean] Population growth (annual %)`,
    RuralPopulationPct = `[mean] Rural population (% of total population)`,
    UrbanPopulationPct = `[mean] Urban population (% of total population)`,
    AdolescentFertilityRate = `[mean] Adolescent fertility rate (births per 1,000 women ages 15-19)`,
    DeathRateCrude = `[mean] Death rate, crude (per 1,000 people)`,
    MortalityRateInfant = `[mean] Mortality rate, infant (per 1,000 live births)`,
    LifeExpectancy = `[mean] Life expectancy at birth, total (years)`,
    GDPPerCapita = `[mean] GDP per capita (constant 2015 US$)`,
    InflationGDPDeflator = `[mean] Inflation, GDP deflator: linked series (annual %)`,
    UnemploymentTotal = `[mean] Unemployment, total (% of total labor force) (modeled ILO estimate)`
  )

# ---------- Select/rename IHME columns ----------
# IHME columns typically include: location_name, year, sex_name, val
ihme <- ihme_raw %>%
  select(
    Country_name = location_name,
    Year = year,
    sex_name,
    schizophrenia_prevalence = val
  )

# ---------- Harmonise country names ----------
country_name_mapping <- c(
  "Bahamas, The" = "Bahamas",
  "Bolivia" = "Bolivia (Plurinational State of)",
  "Congo, Dem. Rep." = "Democratic Republic of the Congo",
  "Congo, Rep." = "Republic of the Congo",
  "Cote d'Ivoire" = "Ivory Coast",
  "Egypt, Arab Rep." = "Egypt",
  "Gambia, The" = "Gambia",
  "Iran, Islamic Rep." = "Iran",
  "Korea, Rep." = "South Korea",
  "Kyrgyz Republic" = "Kyrgyzstan",
  "Lao PDR" = "Laos",
  "St. Lucia" = "Saint Lucia",
  "St. Vincent and the Grenadines" = "Saint Vincent and the Grenadines",
  "Tanzania" = "United Republic of Tanzania",
  "Turkiye" = "Turkey",
  "United States" = "United States of America",
  "Vietnam" = "Viet Nam"
)

wdi <- wdi %>%
  mutate(
    Country_name = if_else(
      Country_name %in% names(country_name_mapping),
      unname(country_name_mapping[Country_name]),
      Country_name
    )
  )

# ---------- Merge ----------
merged <- wdi %>%
  left_join(ihme, by = c("Country_name", "Year")) %>%
  drop_na(schizophrenia_prevalence, sex_name)

# ---------- Split by sex ----------
male_data <- merged %>% filter(sex_name == "Male")
female_data <- merged %>% filter(sex_name == "Female")

# ---------- Time series (mean prevalence by year) ----------
male_agg <- male_data %>%
  group_by(Year) %>%
  summarise(schizophrenia_prevalence = mean(schizophrenia_prevalence, na.rm = TRUE), .groups = "drop")

female_agg <- female_data %>%
  group_by(Year) %>%
  summarise(schizophrenia_prevalence = mean(schizophrenia_prevalence, na.rm = TRUE), .groups = "drop")

p_male_ts <- ggplot(male_agg, aes(x = Year, y = schizophrenia_prevalence)) +
  geom_line() + geom_point() + theme_minimal() +
  ggtitle("Time Series of Schizophrenia Prevalence (Male)") +
  xlab("Year") + ylab("Mean Schizophrenia Prevalence")

p_female_ts <- ggplot(female_agg, aes(x = Year, y = schizophrenia_prevalence)) +
  geom_line() + geom_point() + theme_minimal() +
  ggtitle("Time Series of Schizophrenia Prevalence (Female)") +
  xlab("Year") + ylab("Mean Schizophrenia Prevalence")

ggsave(file.path(PLOT_DIR, "time_series_male.png"), p_male_ts, width = 9, height = 5, dpi = 300)
ggsave(file.path(PLOT_DIR, "time_series_female.png"), p_female_ts, width = 9, height = 5, dpi = 300)

# ---------- Gender comparison chart ----------
combined_data <- bind_rows(
  male_agg %>% mutate(Sex = "Male"),
  female_agg %>% mutate(Sex = "Female")
)

p_gender_bar <- ggplot(combined_data, aes(x = Year, y = schizophrenia_prevalence, fill = Sex)) +
  geom_col(position = "dodge") +
  theme_minimal() +
  labs(
    title = "Comparison of Mean Schizophrenia Prevalence by Gender",
    x = "Year", y = "Mean Schizophrenia Prevalence"
  )

ggsave(file.path(PLOT_DIR, "gender_comparison.png"), p_gender_bar, width = 10, height = 5, dpi = 300)

# ---------- Quintile map (country average) ----------
merged_summed <- merged %>%
  group_by(Country_name, Year) %>%
  summarise(val_sum = sum(schizophrenia_prevalence, na.rm = TRUE), .groups = "drop")

country_averages <- merged_summed %>%
  group_by(Country_name) %>%
  summarise(average_val = mean(val_sum, na.rm = TRUE), .groups = "drop") %>%
  mutate(quintile = ntile(average_val, 5))

world_map <- map_data("world")

world_data <- world_map %>%
  left_join(country_averages, by = c("region" = "Country_name")) %>%
  mutate(quintile = as.factor(quintile))

p_map <- ggplot(world_data) +
  geom_polygon(aes(long, lat, group = group, fill = quintile), color = "white", linewidth = 0.15) +
  scale_fill_viridis_d(name = "Quintile", na.value = "grey90") +
  theme_minimal() +
  labs(title = "Quintiles of Schizophrenia Prevalence by Country") +
  theme(legend.position = "bottom")

ggsave(file.path(PLOT_DIR, "quintile_map.png"), p_map, width = 12, height = 6, dpi = 300)

# ---------- Regression: stepped models ----------
step_vars <- list(
  Step1 = c("PopulationTotal"),
  Step2 = c("PopulationGrowthAnnual", "RuralPopulationPct"),
  Step3 = c("MortalityRateInfant"),
  Step4 = c("AdolescentFertilityRate"),
  Step5 = c("GDPPerCapita", "InflationGDPDeflator"),
  Step6 = c("UnemploymentTotal")
)

fit_step_models <- function(df) {
  # Store tidy outputs
  model_summaries <- tibble()
  adjr2 <- list()

  for (step in names(step_vars)) {
    current_vars <- unlist(step_vars[seq_along(step_vars) <= which(names(step_vars) == step)])
    formula_str <- paste("schizophrenia_prevalence ~ factor(Country_name) +", paste(current_vars, collapse = " + "))
    model <- lm(as.formula(formula_str), data = df)

    tidy_tbl <- broom::tidy(model) %>% mutate(Step = step)
    model_summaries <- bind_rows(model_summaries, tidy_tbl)

    # Adjusted R2 (without country fixed effects, to mirror your dissertation steps)
    formula_r2 <- paste("schizophrenia_prevalence ~", paste(current_vars, collapse = " + "))
    model_r2 <- lm(as.formula(formula_r2), data = df)
    adjr2[[step]] <- summary(model_r2)$adj.r.squared
  }

  # Remove country fixed effects rows for clean tables
  filtered <- model_summaries %>%
    filter(!str_detect(term, "^factor\\(Country_name\\)")) %>%
    mutate(Adjusted_R_Squared = NA_real_)

  # Correctly assign Adjusted R² per step
  for (s in names(adjr2)) {
    filtered$Adjusted_R_Squared[filtered$Step == s] <- adjr2[[s]]
  }

  list(
    model_summaries = model_summaries,
    filtered_table  = filtered,
    adjr2           = adjr2
  )
}

male_results <- fit_step_models(male_data)
female_results <- fit_step_models(female_data)

# Save tables
readr::write_csv(male_results$filtered_table, file.path(TABLE_DIR, "stepped_regression_male.csv"))
readr::write_csv(female_results$filtered_table, file.path(TABLE_DIR, "stepped_regression_female.csv"))

# ---------- VIF checks (optional, refined model) ----------
refined_formula <- schizophrenia_prevalence ~ PopulationTotal + PopulationAges0_14 + PopulationAges15_64 +
  PopulationGrowthAnnual + RuralPopulationPct + AdolescentFertilityRate + DeathRateCrude +
  MortalityRateInfant + LifeExpectancy + GDPPerCapita + InflationGDPDeflator + UnemploymentTotal

male_refined <- lm(refined_formula, data = male_data)
female_refined <- lm(refined_formula, data = female_data)

vif_male <- car::vif(male_refined)
vif_female <- car::vif(female_refined)

writeLines(capture.output(print(vif_male)), file.path(TABLE_DIR, "vif_male.txt"))
writeLines(capture.output(print(vif_female)), file.path(TABLE_DIR, "vif_female.txt"))

# ---------- Scatterplots ----------
predictor_variables <- c(
  "PopulationTotal","PopulationAges0_14","PopulationAges15_64","PopulationGrowthAnnual",
  "RuralPopulationPct","AdolescentFertilityRate","DeathRateCrude","MortalityRateInfant",
  "LifeExpectancy","GDPPerCapita","InflationGDPDeflator","UnemploymentTotal"
)

for (v in predictor_variables) {
  p <- ggplot(merged, aes(x = .data[[v]], y = schizophrenia_prevalence)) +
    geom_point(alpha = 0.5) +
    theme_minimal() +
    labs(title = paste("Schizophrenia Prevalence vs", v), x = v, y = "Schizophrenia Prevalence")

  ggsave(file.path(PLOT_DIR, paste0("scatter_", v, ".png")), p, width = 8, height = 5, dpi = 300)
}

message("✅ Analysis complete. Outputs saved in: ", OUT_DIR)
