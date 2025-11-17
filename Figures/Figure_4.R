# Load packages
packages <- c(
  "scales", "ppcor", "corrr", "sensitivity", "ggplot2", "viridis",
  "epiR", "dplyr", "tidyr", "patchwork", "countrycode", "forcats", "readxl", "stringr"
)
lapply(packages, library, character.only = TRUE)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)
library(viridis)
library(ggtext)
library(MetBrewer)


# -------------------------------
# Data: Ischemic heart disease burden
# -------------------------------
iso3_subsaharan <- c(
  "BFA", "CAF", "STP", "COD", "ETH", "NGA", "SOM", "GAB", "MRT", "SWZ", "LSO",
  "AGO", "BEN", "BWA", "BDI", "CPV", "CMR", "TCD", "CIV", "DJI", "GNQ", "GHA", "GIN", "GNB",
  "KEN", "LBR", "MDG", "MWI", "MLI", "MOZ", "NAM", "RWA", "SEN", "SLE", "ZAF", "SSD", "COG",
  "GMB", "NER", "UGA", "ZMB", "ZWE", "ERI", "TGO", "COM", "TZA", "SYC"
)
iso3_colors <- setNames(viridis(length(iso3_subsaharan), option = "D"), iso3_subsaharan)

# Burden data
burden_2023 <- read.csv("Burden_2023.csv", stringsAsFactors = FALSE)

iso3_lookup <- tibble::tibble(
  location_name = c(
    "Angola", "Benin", "Botswana", "Burkina Faso", "Burundi", "Cabo Verde",
    "Cameroon", "Central African Republic", "Chad", "Comoros", "Congo",
    "Côte d'Ivoire", "Democratic Republic of the Congo", "Djibouti",
    "Equatorial Guinea", "Eritrea", "Eswatini", "Ethiopia", "Gabon",
    "Gambia", "Ghana", "Guinea", "Guinea-Bissau", "Kenya", "Lesotho",
    "Liberia", "Madagascar", "Malawi", "Mali", "Mauritania", "Mozambique",
    "Namibia", "Niger", "Nigeria", "Rwanda", "Sao Tome and Principe",
    "Senegal", "Seychelles", "Sierra Leone", "Somalia", "South Africa",
    "South Sudan", "Togo", "Uganda", "United Republic of Tanzania",
    "Zambia", "Zimbabwe"
  ),
  iso3 = c(
    "AGO","BEN","BWA","BFA","BDI","CPV",
    "CMR","CAF","TCD","COM","COG",
    "CIV","COD","DJI","GNQ","ERI","SWZ","ETH","GAB",
    "GMB","GHA","GIN","GNB","KEN","LSO",
    "LBR","MDG","MWI","MLI","MRT","MOZ",
    "NAM","NER","NGA","RWA","STP",
    "SEN","SYC","SLE","SOM","ZAF",
    "SSD","TGO","UGA","TZA",
    "ZMB","ZWE"
  )
)

burden_2023 <- burden_2023 %>%
  left_join(iso3_lookup, by = "location_name") %>%
  filter(
    measure_name == "DALYs (Disability-Adjusted Life Years)",
    location_name != "Sub-Saharan Africa",
    metric_name == "Rate"
  )

burden_ischaemic_2023 <- burden_2023 %>%
  filter(cause_name == "Ischemic heart disease")

# -------------------------------
# Environmental variables
# -------------------------------

df_temp_ssa_2024   <- readRDS("df_temp_ssa_2024.rds")
df_tasmax_ssa_2024 <- readRDS("df_tasmax_ssa_2024.rds")
df_pr_ssa_2024     <- readRDS("df_pr_ssa_2024.rds")
df_hd30_ssa_2023   <- readRDS("df_hd30_ssa_2023.rds")
df_hi35_ssa_2023   <- readRDS("df_hi35_ssa_2023.rds")
df_r50mm_ssa_2023   <- readRDS("df_r50mm_ssa_2023.rds")
air_pollution_ssa_2020   <- readRDS("air_pollution_ssa_2020.rds")

env_data <- df_temp_ssa_2024 %>%
  dplyr::select(iso3 = country_iso3, tas_mean = tas_celsius) %>%
  #left_join(df_tasmax_ssa_2024 %>% select(iso3 = country_iso3, tasmax_mean = tasmax_celsius), by = "iso3") %>%
  left_join(df_r50mm_ssa_2023 %>% select(iso3 = country_iso3, r50mm_days = r50mm_days), by = "iso3") %>%
  left_join(air_pollution_ssa_2020 %>% select(iso3 = country_iso3, PM2.5_pollution = PM2.5_pollution), by = "iso3") %>%
  #left_join(df_hd30_ssa_2023 %>% select(iso3 = country_iso3, hd30 = hd30_days), by = "iso3") %>%
  left_join(df_hi35_ssa_2023 %>% select(iso3 = country_iso3, hi35 = hi35_days), by = "iso3")

# -------------------------------
# Risk factors
# -------------------------------

load_factor_age <- function(file, label) {
  read_excel(file, skip = 2) %>%
    filter(IsLatestYear == TRUE,
           Dim1ValueCode == "SEX_BTSX") %>%
    filter(str_detect(Indicator, "age-standardized")) %>%   # <- keep only age-standardized
    filter(Dim2ValueCode == "AGEGROUP_YEARS18-PLUS",
           Dim2 == "18+  years") %>%
    filter(SpatialDimValueCode %in% iso3_subsaharan) %>%
    mutate(
      iso3 = SpatialDimValueCode,
      risk_label = label
    ) %>%
    select(iso3, value = FactValueNumeric, risk_label, year = Period)
}

load_factor_other <- function(file, label) {
  read_excel(file, skip = 2) %>%
    filter(IsLatestYear == TRUE,
           Dim1ValueCode == "SEX_BTSX") %>%
    filter(Dim2ValueCode == "AGEGROUP_YEARS18-PLUS",
           Dim2 == "18+  years") %>%
    filter(SpatialDimValueCode %in% iso3_subsaharan) %>%
    mutate(
      iso3 = SpatialDimValueCode,
      risk_label = label
    ) %>%
    select(iso3, value = FactValueNumeric, risk_label, year = Period)
}

# Loader for all other indicators (no Dim2ValueCode filter)
load_factor <- function(file, label) {
  read_excel(file, skip = 2) %>%
    filter(IsLatestYear == TRUE, Dim1ValueCode == "SEX_BTSX") %>%
    filter(SpatialDimValueCode %in% iso3_subsaharan) %>%
    mutate(iso3 = SpatialDimValueCode, risk_label = label) %>%
    select(iso3, value = FactValueNumeric, risk_label, year = Period)
}

load_factor_hypertension <- function(file, label) {
  read_excel(file, skip = 2) %>%
    filter(IsLatestYear == TRUE, Dim1ValueCode == "SEX_BTSX") %>%
    filter(SpatialDimValueCode %in% iso3_subsaharan) %>%
    filter(str_detect(Indicator, regex("age-standardized", ignore_case = TRUE))) %>%
    mutate(
      iso3 = SpatialDimValueCode,
      risk_label = label
    ) %>%
    select(
      iso3,
      value = FactValueNumeric,
      risk_label,
      year = Period
    )
}

# Latest values from 2022
risk_factors <- bind_rows(
  load_factor_age("Prevalence of obesity among adults, BMI GreaterEqual; over30 (age-standardized estimate).xlsx", "Obesity (%)"),
  load_factor_age("Diabetes, prevalence (%).xlsx", "Diabetes Prevalence (%)"),
  load_factor_hypertension("Diabetes treatment coverage.xlsx", "Diabetes Treatment Coverage (%)"),
  load_factor_hypertension("Hypertension among adults aged 30-79 years.xlsx", "Hypertension Prevalence (%)"),
  load_factor_hypertension("Hypertension diagnosis coverage among adults aged 30-79.xlsx", "Hypertension Diagnosis Coverage (%)"),
  load_factor_hypertension("Hypertension treatment coverage among adults aged 30-79.xlsx", "Hypertension Treatment Coverage (%)"),
  load_factor("mean_non_HDL_cholesterol_of_defined_population_in_mmol.xlsx", "Mean non-HDL Cholesterol (mmol/L)"),
  load_factor("Alcohol, total per capita (15+) consumption (in litres of pure alcohol) (SDG Indicator 3.5.2).xlsx", "Alcohol per Capita (litres)")
)

# -------------------------------
# HIV Data
# -------------------------------

HIV_data_ssa_2022   <- readRDS("HIV_data_ssa_2022.rds")

HIV_data_ssa_2022_risk <- HIV_data_ssa_2022 %>%
  mutate(
    value = hiv_prevalence_2022,
    risk_label = "HIV Prevalence (%)",
    year = "2022"  # make it character to match risk_factors
  ) %>%
  select(iso3, value, risk_label, year)
risk_factors <- bind_rows(risk_factors, HIV_data_ssa_2022_risk)


# -------------------------------
# Tobacco Data
# -------------------------------
tobacco_data <- read.csv("tobacco_data_WHO.csv", stringsAsFactors = FALSE)
tobacco_data <- tobacco_data%>%
  filter(SpatialDimValueCode %in% iso3_subsaharan) %>%
  filter(Dim1ValueCode == "SEX_BTSX",
         IndicatorCode == "M_Est_tob_curr_std") %>%
    mutate(
      iso3 = SpatialDimValueCode,
    value = FactValueNumeric,
    risk_label = "Current Tobacco Use (%)") %>%
  select(iso3, value, risk_label)
risk_factors <- bind_rows(risk_factors, tobacco_data)


# -------------------------------
# Country order by DALYs
# -------------------------------
country_order <- burden_ischaemic_2023 %>%
  filter(iso3 %in% iso3_subsaharan) %>%
  arrange(val) %>%
  pull(iso3)

# -------------------------------
# Panel A: Environmental variables
# -------------------------------
variable_labels <- c(
  tas_mean = "Average Temperature (°C)",
  r50mm_days = "Days with Precipitation >50mm",
  PM2.5_pollution = "PM2.5 air pollution (µg/m³)",
  hi35 = "Heat Index Days (>35°C)"
)

env_long <- env_data %>%
  pivot_longer(-iso3, names_to = "env_var", values_to = "value") %>%
  filter(iso3 %in% iso3_subsaharan) %>%
  mutate(
    iso3 = factor(iso3, levels = country_order),
    env_var = factor(env_var, levels = names(variable_labels), labels = variable_labels)
  ) %>%
  group_by(env_var) %>%
  mutate(
    value_scaled = (value - mean(value, na.rm = TRUE)) / sd(value, na.rm = TRUE)
  ) %>%
  ungroup()





# -------------------------------
# Panel B: Risk factors (excluding treatment coverage)
# -------------------------------
# Create all combinations of iso3 x risk_label
all_combinations <- expand.grid(
  iso3 = iso3_subsaharan,
  risk_label = c(
    "Obesity (%)",
    "Diabetes Prevalence (%)",
    "Hypertension Prevalence (%)",
    "Current Tobacco Use (%)",
    "Mean non-HDL Cholesterol (mmol/L)",
    "Alcohol per Capita (litres)",
    "HIV Prevalence (%)"
  ),
  stringsAsFactors = FALSE
)

risk_factors_long <- risk_factors %>%
  filter(iso3 %in% iso3_subsaharan) %>%
  mutate(
    iso3 = factor(iso3, levels = country_order),
    risk_label = factor(risk_label)   # optional: you can reorder later if needed
  ) %>%
  group_by(risk_label) %>%
  mutate(
    value_scaled = (value - mean(value, na.rm = TRUE)) / sd(value, na.rm = TRUE)
  ) %>%
  ungroup()


# Join with your data, so missing rows appear as NA
risk_factors_long_full <- all_combinations %>%
  left_join(
    risk_factors_long %>% select(iso3, risk_label, value, value_scaled),
    by = c("iso3", "risk_label")
  ) %>%
  mutate(
    iso3 = factor(iso3, levels = country_order),
    risk_label = factor(risk_label, levels = c(
      "Obesity (%)",
      "Diabetes Prevalence (%)",
      "Hypertension Prevalence (%)",
      "Current Tobacco Use (%)",
      "Mean non-HDL Cholesterol (mmol/L)",
      "Alcohol per Capita (litres)",
      "HIV Prevalence (%)"
    ))
  )




# -------------------------------
# Panel C: Treatment coverage only
# -------------------------------
all_combinations_treatment <- expand.grid(
  iso3 = iso3_subsaharan,
  risk_label = c(
    "Diabetes Treatment Coverage (%)",
    "Hypertension Diagnosis Coverage (%)",
    "Hypertension Treatment Coverage (%)"
  ),
  stringsAsFactors = FALSE
)

treatment_factors_long <- risk_factors %>%
  filter(iso3 %in% iso3_subsaharan) %>%
  mutate(
    iso3 = factor(iso3, levels = country_order),
    risk_label = factor(risk_label)   # optional: you can reorder later if needed
  ) %>%
  group_by(risk_label) %>%
  mutate(
    value_scaled = (value - mean(value, na.rm = TRUE)) / sd(value, na.rm = TRUE)
  ) %>%
  ungroup()

# Join with your data, so missing rows appear as NA
treatment_factors_long_full <- all_combinations_treatment %>%
  left_join(
    treatment_factors_long %>% select(iso3, risk_label, value, value_scaled),
    by = c("iso3", "risk_label")
  ) %>%
  mutate(
    iso3 = factor(iso3, levels = country_order),
    risk_label = factor(risk_label, levels = c(
      "Diabetes Treatment Coverage (%)",
      "Hypertension Diagnosis Coverage (%)",
      "Hypertension Treatment Coverage (%)"
    ))
  )




# -------------------------------
# Standardizing z-score colors
# -------------------------------

# Find global z-score range across all panels
z_min <- min(c(env_long$value_scaled, 
               risk_factors_long_full$value_scaled, 
               treatment_factors_long_full$value_scaled), na.rm = TRUE)
z_max <- max(c(env_long$value_scaled, 
               risk_factors_long_full$value_scaled, 
               treatment_factors_long_full$value_scaled), na.rm = TRUE)

# Optionally: clamp to a symmetric range (e.g., -3 to +3)
z_lim <- c(-3, 3)

# Panel A
panel_a <- ggplot(env_long, aes(x = iso3, y = env_var, fill = value_scaled)) +
  geom_tile(color = "white") +
  geom_text(
    aes(label = ifelse(value < 10, sprintf("%.1f", value), sprintf("%.0f", value))),
    size = 2,
    color = "black"
  ) +  # 1 decimal if <10, else none
  scale_fill_gradientn(
    colours = rev(met.brewer("Hiroshige")),
    name = "Z-score",
    limits = z_lim,
    oob = scales::squish
  ) +
  scale_y_discrete(labels = variable_labels) +
  labs(x = NULL, y = NULL) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 8),
    axis.text.y = element_text(size = 8),
    axis.title.x = element_markdown(),
    axis.title.y = element_markdown()
  )


# Panel B
panel_b <- ggplot(risk_factors_long_full, aes(x = iso3, y = risk_label, fill = value_scaled)) +
  geom_tile(color = "white") +
  scale_fill_gradientn(
    colours = rev(met.brewer("Hiroshige")),
    name = "Z-score",
    limits = z_lim,
    oob = scales::squish
  ) +
  labs(x = NULL, y = NULL) +
  geom_text(
    aes(label = ifelse(value < 10, sprintf("%.1f", value), sprintf("%.0f", value))),
    size = 2,
    color = "black"
  ) +  # 1 decimal if <10, else none
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 8),
    axis.text.y = element_text(size = 8)
  )


# Panel C
panel_c <- ggplot(treatment_factors_long_full, aes(x = iso3, y = risk_label, fill = value_scaled)) +
  geom_tile(color = "white") +
  scale_fill_gradientn(colours = rev(met.brewer("Hiroshige")),name = "Z-score",limits = z_lim,oob = scales::squish) +
  labs(x = "Country", y = NULL) +
  theme_minimal() +
  geom_text(aes(label = round(value, 0)), size = 2, color = "black") +  # 1 decimal place
  theme(
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 8),
    axis.text.y = element_text(size = 8)
  )



# -------------------------------
# Combine panels A, B, C
# -------------------------------
figure <- panel_a / panel_b / panel_c +
  plot_layout(heights = c(1, 1.2, 0.8), guides = "collect") +
  plot_annotation(tag_levels = list(c("a", "b", "c"))) &
  theme(
    plot.tag.position = c(0, 1),
    plot.tag = element_text(face = "bold", size = 16),
    legend.position = "right"
  )

# Display
figure

# Save
ggsave(
  "~/Desktop/cardiovascular_capacity/analysis/figures/env_risk_factors.pdf",
  figure,
  width = 12,
  height = 6,
  device = cairo_pdf
)
ggsave(
  "~/Desktop/cardiovascular_capacity/analysis/figures/env_risk_factors.png",
  figure,
  width = 12,
  height = 6,
  dpi = 300
)
