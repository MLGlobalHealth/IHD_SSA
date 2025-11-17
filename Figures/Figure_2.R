packages <- c(
  "scales", "ppcor", "corrr", "sensitivity", "ggplot2", "viridis",
  "epiR", "dplyr", "tidyr", "patchwork", "countrycode", "forcats", "readxl", "cowplot"
)
lapply(packages, library, character.only = TRUE)

# SSA data -------
#iso3 codes for sub-saharan africa
iso3_subsaharan <- c(
  "BFA", "CAF", "STP", "COD", "ETH", "NGA", "SOM", "GAB", "MRT", "SWZ", "LSO",
  "AGO", "BEN", "BWA", "BDI", "CPV", "CMR", "TCD", "CIV", "DJI", "GNQ", "GHA", "GIN", "GNB",
  "KEN", "LBR", "MDG", "MWI", "MLI", "MOZ", "NAM", "RWA", "SEN", "SLE", "ZAF", "SSD", "COG",
  "GMB", "NER", "UGA", "ZMB", "ZWE", "ERI", "TGO", "COM", "TZA", "SYC"
)
iso3_colors <- setNames(viridis(length(iso3_subsaharan), option = "D"), iso3_subsaharan)

#Burden data -----------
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
  left_join(iso3_lookup, by = "location_name")
burden_2023 <- burden_2023 %>%
  filter(
    measure_name == "DALYs (Disability-Adjusted Life Years)",
    location_name != "Sub-Saharan Africa",
    metric_name == "Rate"
  )
burden_ischaemic_2023 <- burden_2023 %>%
  filter(cause_name == "Ischemic heart disease")

# Medication accessibility ---------
public_medications <- read.csv("medications_NCD_country_capacity_survey_response.csv", stringsAsFactors = FALSE)
# Filter helper function
filter_med <- function(df, keyword) {
  subset(
    df,
    SpatialDimValueCode %in% iso3_subsaharan &
      grepl(keyword, Dim2, ignore.case = TRUE) &
      Period == 2023
  )
}
ace_inhibitors    <- filter_med(public_medications, "ACE inhibitor")
beta_blockers     <- filter_med(public_medications, "beta blocker")
calcium_blockers  <- filter_med(public_medications, "CC block|calcium channel")
statins           <- filter_med(public_medications, "statin")

#Clean up values
collapse_value <- function(df) {
  df %>%
    mutate(Value = case_when(
      Value %in% c("Don't know", "No response") ~ "Unknown",
      TRUE ~ Value
    ))
}
ace_inhibitors <- collapse_value(ace_inhibitors)
beta_blockers <- collapse_value(beta_blockers)
calcium_blockers <- collapse_value(calcium_blockers)
statins <- collapse_value(statins)

# NCD country capacity: tests in primary health care ---------
public_tests <- read.csv("tests_primary_care_NCD_country_capacity_survey_response.csv", stringsAsFactors = FALSE)
BP_measurement <- filter_med(public_tests, "blood pressure measurement ")
BP_measurement <- collapse_value(BP_measurement)
cholesterol_measurement <- filter_med(public_tests, "total cholesterol measurement")
cholesterol_measurement <- collapse_value(cholesterol_measurement)

# Workforce density ---------
workforce <- read.csv("Density.csv", stringsAsFactors = FALSE)
workforce <- subset(workforce, ISO3 %in% iso3_subsaharan)
general_practitioners <- subset(workforce, Lvl2_name == "General Medical Practitioners")
general_practitioners <- general_practitioners[order(general_practitioners$ISO3, -general_practitioners$Year), ]
general_practitioners <- general_practitioners[!duplicated(general_practitioners$ISO3), ]

# Create and combine figures -------
library(ggplot2)
library(dplyr)
library(forcats)
library(patchwork)

# ================================================
# Order countries by DALYs
# ================================================
country_order <- burden_ischaemic_2023 %>%
  filter(iso3 %in% iso3_subsaharan) %>%
  arrange(val) %>%
  pull(iso3)

# ================================================
# Panel A: Workforce (GP density)
# ================================================
workforce_plot_data <- general_practitioners %>%
  filter(ISO3 %in% iso3_subsaharan) %>%
  mutate(ISO3 = factor(ISO3, levels = country_order))

# Calculate the median INCLUDING Seychelles
median_val <- median(workforce_plot_data$Value, na.rm = TRUE)

# Plot EXCLUDING Seychelles
panel_a <- ggplot(
  subset(workforce_plot_data, ISO3 != "SYC"),  # exclude Seychelles from plot
  aes(x = ISO3, y = Value)
) +
  geom_col(fill = "#476F84FF") +
  geom_hline(yintercept = median_val, linetype = "dotted", color = "black") +  # median from all data
  labs(x = NULL, y = "General practitioners per\n10,000 population") +
  theme_classic() +
  theme(
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
    axis.title.y = element_text(size = 10)
  )


# ================================================
# Panel B: Medication availability
# ================================================
med_list <- list(
  ACE_inhibitors = ace_inhibitors,
  Beta_blockers = beta_blockers,
  Calcium_blockers = calcium_blockers,
  Statins = statins
)

combined_medications <- bind_rows(lapply(names(med_list), function(nm) {
  med_list[[nm]] %>% mutate(Medication = nm)
})) %>%
  filter(SpatialDimValueCode %in% iso3_subsaharan) %>%
  mutate(
    SpatialDimValueCode = factor(SpatialDimValueCode, levels = country_order),
    Medication = factor(Medication, levels = c("Statins", "Calcium_blockers", "Beta_blockers", "ACE_inhibitors")),
    Medication = recode(Medication,
                        "Statins" = "Statins",
                        "Calcium_blockers" = "Calcium blockers",
                        "Beta_blockers" = "Beta blockers",
                        "ACE_inhibitors" = "ACE inhibitors"),
    Value = fct_explicit_na(Value, na_level = "Unknown")
  )

panel_b <- ggplot(combined_medications, aes(x = SpatialDimValueCode, y = Medication, color = Value)) +
  geom_point(size = 5) +
  scale_color_manual(values = c("#FED789FF", "#453947FF", "#72874EFF", "#023743FF", "#A4BED5FF", "#453947FF"), name = "") +
  labs(x = NULL, y = "General availability\nin public sector") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        axis.text.y = element_text(size = 7))
panel_b <- panel_b + theme(legend.position = "none")


# ================================================
# Panel C: Primary care tests
# ================================================
tests_list <- list(
  "BP measurement" = BP_measurement,
  "Chol. measurement" = cholesterol_measurement
)

combined_tests <- bind_rows(lapply(names(tests_list), function(nm) {
  tests_list[[nm]] %>% mutate(Test = nm)
})) %>%
  filter(SpatialDimValueCode %in% iso3_subsaharan) %>%
  mutate(
    SpatialDimValueCode = factor(SpatialDimValueCode, levels = country_order),
    Value = fct_explicit_na(Value, na_level = "Unknown")
  )

panel_c <- ggplot(combined_tests, aes(x = SpatialDimValueCode, y = Test, color = Value)) +
  geom_point(size = 5) +
  scale_color_manual(values = c("#FED789FF", "#453947FF", "#72874EFF", "#023743FF", "#A4BED5FF", "#453947FF"), name = "") +
  labs(x = "Country", y = "General availability\nin primary health care") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        axis.text.y = element_text(size = 7))

# ================================================
# Combine Panels Vertically
# ================================================

# Extract the legend from panel_c (force vertical legend on the right)
legend_c <- get_legend(
  panel_c + theme(legend.position = "right")
)

# Remove legends from panel_b and panel_c
panel_a_nolegend <- panel_a + theme(legend.position = "none")
panel_b_nolegend <- panel_b + theme(legend.position = "none")
panel_c_nolegend <- panel_c + theme(legend.position = "none")

# Stack the three panels vertically with aligned y-axes
figure_body <- plot_grid(
  panel_a_nolegend, 
  panel_b_nolegend, 
  panel_c_nolegend, 
  ncol = 1, 
  align = "v",      # vertical alignment
  axis = "l",       # align left axes
  rel_heights = c(1, 1, 0.8),
  labels = c("a", "b", "c"),
  label_size = 16,
  label_fontface = "bold",
  label_x = 0
)


figure <- panel_a / panel_b / panel_c +
  plot_layout(heights = c(1, 1, 0.8), guides = "collect") +
  plot_annotation(tag_levels = list(c("a", "b", "c"))) &
  theme(plot.tag.position = c(0, 1),
        plot.tag = element_text(face = "bold", size = 16))

# Display figure
figure

# ================================================
# Save figure
# ================================================
ggsave("~/Desktop/cardiovascular_capacity/analysis/figures/primary_figure.pdf",
       figure, width = 11, height = 8, device = cairo_pdf)
ggsave(
  "~/Desktop/cardiovascular_capacity/analysis/figures/primary_figure.png",
  figure,
  width = 11,
  height = 8,
  dpi = 300  # good resolution for publication
)
