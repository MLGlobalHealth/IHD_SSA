library("scales")
library(ppcor)
library(corrr)
library(sensitivity)
library(ggplot2)
library(viridis)
library(epiR)
library(dplyr)
library(scales)
library(corrr)
library(sensitivity)
library(ggplot2)
library(viridis)
library(dplyr)
library(tidyr)
library(patchwork)
library(countrycode)
library(forcats)
library(readxl)

# Ischaemic heart disease burden ------
#iso3 codes for sub-saharan africa
iso3_subsaharan <- c(
  "BFA", "CAF", "STP", "COD", "ETH", "NGA", "SOM", "GAB", "MRT", "SWZ", "LSO",
  "AGO", "BEN", "BWA", "BDI", "CPV", "CMR", "TCD", "CIV", "DJI", "GNQ", "GHA", "GIN", "GNB",
  "KEN", "LBR", "MDG", "MWI", "MLI", "MOZ", "NAM", "RWA", "SEN", "SLE", "ZAF", "SSD", "COG",
  "GMB", "NER", "UGA", "ZMB", "ZWE", "ERI", "TGO", "COM", "TZA", "SYC"
)
iso3_colors <- setNames(viridis(length(iso3_subsaharan), option = "D"), iso3_subsaharan)

#Burden data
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

#Cardiovascular resource data
cardiovascular_resources <- read.csv("iAHO_v2_expanded_cardiovascular_services_survey_results_AFRO.csv", stringsAsFactors = FALSE)
cardiovascular_resources <- cardiovascular_resources %>%
  filter(Indicator == "Availability of Cardiovascular diseases services")
cardiovascular_resources <- cardiovascular_resources %>%
  filter(Country != "AFRO Region")
iso3_cardiovascular <- tibble::tibble(
  Country = c(
    "BENIN",
    "BURKINA FASO",
    "BURUNDI",
    "CHAD",
    "ETHIOPIA",
    "LIBERIA",
    "MAURITANIA",
    "NIGER",
    "SIERRA LEONE",
    "SOUTH SUDAN",
    "UGANDA",
    "UNITED REPUBLIC OF TANZANIA",
    "ZAMBIA",
    "ZIMBABWE"
  ),
  iso3 = c(
    "BEN", "BFA", "BDI", "TCD", "ETH", "LBR", "MRT",
    "NER", "SLE", "SSD", "UGA", "TZA", "ZMB", "ZWE"
  )
)
cardiovascular_resources <- cardiovascular_resources %>%
  left_join(iso3_cardiovascular, by = "Country")
cardiovascular_resources <- cardiovascular_resources %>%
  filter(iso3 %in% iso3_subsaharan)
cardiovascular_resources <- cardiovascular_resources %>%
  mutate(Value = as.numeric(Value))

# NCD country capacity --------
capacity_data <- read_excel(
  "NCD_Country_Capacity_Survey_official_response.xlsx",
  skip = 2
) %>%
  filter(IsLatestYear == TRUE)

# Get the list of indicators in this dataset
indicators <- unique(capacity_data$Dim2ValueCode)

# Build template: all SSA countries x all indicators
template_capacity <- expand.grid(
  iso3 = iso3_subsaharan,
  Dim2ValueCode = indicators,
  stringsAsFactors = FALSE
)

# Join real data into template
capacity_data_ssa <- template_capacity %>%
  left_join(
    capacity_data %>%
      rename(iso3 = SpatialDimValueCode) %>%
      select(iso3, Dim2ValueCode, Value),
    by = c("iso3","Dim2ValueCode")
  ) %>%
  mutate(
    Value = ifelse(is.na(Value), "Unknown", Value)
  )

primary_NCD_guidelines <- capacity_data_ssa %>%
  filter(Dim2ValueCode == "NCDCCS_QUESTION_NCD_CCS_NCDGUIDE")
primary_CVD_guidelines <- capacity_data_ssa %>%
  filter(Dim2ValueCode == "NCDCCS_QUESTION_NCD_CCS_CVD_GUIDE")

# NCD country surveillance --------
surveillance <- read_excel("NCD_country_capacity_surveillance.xlsx",
                           skip = 2) %>%
  filter(IsLatestYear == TRUE)
indicators <- c("NCDCCS_QUESTION_NCD_CCS_CHOL_SVY",
                "NCDCCS_QUESTION_NCD_CCS_TOB_SVY",
                "NCDCCS_QUESTION_NCD_CCS_BP_SVY")
template <- expand.grid(
  iso3 = iso3_subsaharan,
  Dim2ValueCode = indicators,
  stringsAsFactors = FALSE
)
surveillance_data_ssa <- template %>%
  left_join(
    surveillance %>% 
      transmute(
        iso3 = SpatialDimValueCode,
        Dim2ValueCode,
        Value
      ),
    by = c("iso3","Dim2ValueCode")
  ) %>%
  mutate(Value = ifelse(is.na(Value), "Unknown", Value))
recent_total_cholesterol_survey <- surveillance_data_ssa %>%
  filter(Dim2ValueCode == "NCDCCS_QUESTION_NCD_CCS_CHOL_SVY")
recent_tobacco_survey <- surveillance_data_ssa %>%
  filter(Dim2ValueCode == "NCDCCS_QUESTION_NCD_CCS_TOB_SVY")
recent_hypertension_survey <- surveillance_data_ssa %>%
  filter(Dim2ValueCode == "NCDCCS_QUESTION_NCD_CCS_BP_SVY")



# Healthcare expenditure --------
expenditure_data <- read_excel(
  "us_dollars_per_capita_expensiture_GHED_data.XLSX")
expenditure_data <- expenditure_data %>%
  filter(year == 2022)
expenditure_data <- expenditure_data %>%
  filter(code %in% iso3_subsaharan)
expenditure_data <- expenditure_data %>%
  mutate(iso3 = code)



# Combine ----------
library(ggplot2)
library(dplyr)
library(forcats)
library(patchwork)

# ================================================
# 1️⃣ Prepare Burden Data (DALYs, 2023)
# ================================================
burden_plot_data <- burden_ischaemic_2023 %>%
  filter(iso3 %in% iso3_subsaharan) %>%
  arrange(val) %>%  # lowest burden left, highest right
  mutate(iso3 = factor(iso3, levels = iso3))

# ================================================
# 2️⃣ Collapse "Don't know" & "No response" -> "Unknown"
# ================================================
collapse_value <- function(df) {
  df %>%
    mutate(Value = case_when(
      Value %in% c("Don't know", "No response") ~ "Unknown",
      TRUE ~ Value
    ))
}

primary_CVD_guidelines <- collapse_value(primary_CVD_guidelines)
primary_NCD_guidelines <- collapse_value(primary_NCD_guidelines)
recent_tobacco_survey <- collapse_value(recent_tobacco_survey)
recent_total_cholesterol_survey <- collapse_value(recent_total_cholesterol_survey)
recent_hypertension_survey <- collapse_value(recent_hypertension_survey)

# ================================================
# 3️⃣ Combine B + C (Guidelines + Surveys)
# ================================================
combined_plot_data <- bind_rows(
  primary_CVD_guidelines %>% mutate(Type = "National CVD guidelines"),
  primary_NCD_guidelines %>% mutate(Type = "Primary NCD guidelines"),
  recent_tobacco_survey %>% mutate(Type = "Tobacco survey"),
  recent_total_cholesterol_survey %>% mutate(Type = "Cholesterol survey"),
  recent_hypertension_survey %>% mutate(Type = "Hypertension survey")
) %>%
  filter(iso3 %in% burden_plot_data$iso3) %>%
  mutate(iso3 = factor(iso3, levels = burden_plot_data$iso3))

# ================================================
# Consistent color palette
# ================================================
palette_colors <- c("#FED789FF", "#453947FF", "#72874EFF", "#023743FF", "#A4BED5FF", "#453947FF")

# ================================================
# Panel A: Burden (DALYs, 2023)
# ================================================
oecd_val <- 2271.7

panel_a <- ggplot(burden_plot_data, aes(x = iso3, y = val)) +
  geom_errorbar(aes(ymin = lower, ymax = upper),
                width = 0.3, color = palette_colors[2]) +
  geom_point(color = palette_colors[4], size = 3) +
  
  # --- OECD LINE (dotted) ---
  geom_hline(yintercept = oecd_val,
             linetype = "dotted", color = "#023743FF", linewidth = 0.7) +
  
  # --- OECD LABEL ---
  annotate("text",
           x = 1,                            # adjust if needed
           y = oecd_val,
           label = "OECD average",
           vjust = -0.5,
           hjust = 0,
           color = "#023743FF",
           size = 3) +
  
  # Median line
  geom_hline(yintercept = median_val, 
             linetype = "dotted", color = "black") +
  
  labs(x = NULL, y = "IHD DALYs/100k (2023)") +
  
  # Extend y-axis slightly above maximum
  expand_limits(y = oecd_val * 1.05) +
  
  theme_classic() +
  theme(
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
    axis.title.y = element_text(size = 9),
    plot.margin = margin(r = 0, l = 1)
  )



# ================================================
# Panel B: Guidelines + Surveys
# ================================================
panel_b <- ggplot(combined_plot_data, aes(x = iso3, y = Type, color = Value)) +
  geom_point(size = 5) +
  scale_color_manual(values = palette_colors, name = "") +
  labs(x = NULL, y = "") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        axis.text.y = element_text(angle = 10, hjust = 1, size = 8),  # smaller text
    plot.margin = margin(r = 3, l = 3)
  )

# ================================================
# Panel C: Healthcare expenditure (2022)
# ================================================
median_val_exp <- median(expenditure_data$che_pc_usd, na.rm = TRUE)
median_val_exp
panel_c <- ggplot(expenditure_data, aes(x = factor(iso3, levels = burden_plot_data$iso3), y = che_pc_usd)) +
  geom_point(color = palette_colors[4], size = 3) +
  labs(x = "Country", y = "Health spend/capita (USD, 2022)") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        plot.margin = margin(r = 0, l = 1),
        axis.title.y = element_text(size = 9)) + 
  geom_hline(yintercept = median_val_exp, linetype = "dotted", color = "black")

# ================================================
# Row labels (A, B, C) on the left
# ================================================
# patchwork allows adding tags in the left margin
# Adjust plot margins slightly for spacing
panel_a <- panel_a + theme(plot.margin = margin(t = 5, r = 5, b = 10, l = 5))
panel_b <- panel_b + theme(plot.margin = margin(t = 10, r = 5, b = 10, l = 5))
panel_c <- panel_c + theme(plot.margin = margin(t = 10, r = 5, b = 5, l = 5))

# Combine vertically with patchwork, slightly taller middle panel
figure <- panel_a / panel_b / panel_c +
  plot_layout(heights = c(1, 1.1, 0.8), guides = "collect") +  # middle panel a bit taller
  plot_annotation(tag_levels = list(c("a", "b", "c"))) & 
  theme(
    plot.tag.position = c(0, 1),  # left top
    plot.tag = element_text(face = "bold", size = 16)
  )

figure

# Save Plots --------
ggsave("macro_figure.pdf",
       figure,
       width = 11, height = 8, units = "in", device = cairo_pdf)
