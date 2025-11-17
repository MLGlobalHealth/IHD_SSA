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

# Hospital beds -------
hospital_beds <- read_excel(
  "hospital_beds_per_100000.xlsx",
  skip = 2
) %>%
  filter(IsLatestYear == TRUE)
hospital_beds_data_ssa <- hospital_beds %>%
  filter(SpatialDimValueCode %in% iso3_subsaharan)
hospital_beds_data_ssa <- hospital_beds_data_ssa %>%
  mutate(iso3 = SpatialDimValueCode)
#FactValueNumeric has the actual value to use, it's the # hospital beds per 100k people



# Hospital procedures -------
hospital_procedures <- read.csv("procedure_availability_NCD_country_capacity_survey_response.csv", stringsAsFactors = FALSE)
# Filter helper function
filter_med <- function(df, keyword) {
  subset(
    df,
    SpatialDimValueCode %in% iso3_subsaharan &
      grepl(keyword, Dim2, ignore.case = TRUE) &
      Period == 2023
  )
}
alteplase    <- filter_med(hospital_procedures, "alteplase")
thrombolysis     <- filter_med(hospital_procedures, "thrombolytic therapy")
coronary_procedures  <- filter_med(hospital_procedures, "coronary bypass or stenting")

#Clean up values
collapse_value <- function(df) {
  df %>%
    mutate(Value = case_when(
      Value %in% c("Don't know", "No response") ~ "Unknown",
      TRUE ~ Value
    ))
}
alteplase <- collapse_value(alteplase)
thrombolysis <- collapse_value(thrombolysis)
coronary_procedures <- collapse_value(coronary_procedures)


# Scanning capacity -------
# MRI data
MRI_data <- read.csv("Total_density_per_million_population_MRI.csv", stringsAsFactors = FALSE)
MRI_data_ssa <- MRI_data %>%
  mutate(ISO3 = countrycode(Location, origin = "country.name", destination = "iso3c")) %>%
  filter(ISO3 %in% iso3_subsaharan) %>%
  group_by(ISO3) %>%
  filter(Period == max(Period, na.rm = TRUE)) %>%
  ungroup()

# CT data
CT_data <- read.csv("Total_density_per_million_population_CT.csv", stringsAsFactors = FALSE)
CT_data_ssa <- CT_data %>%
  mutate(ISO3 = countrycode(Location, origin = "country.name", destination = "iso3c")) %>%
  filter(ISO3 %in% iso3_subsaharan) %>%
  group_by(ISO3) %>%
  filter(Period == max(Period, na.rm = TRUE)) %>%
  ungroup()

MRI_data_ssa$Measure <- "MRI"
CT_data_ssa$Measure <- "CT"

scanning_data <- bind_rows(
  MRI_data_ssa %>% dplyr::select(ISO3, Value, Measure),
  CT_data_ssa %>% dplyr::select(ISO3, Value, Measure)
) %>%
  rename(iso3 = ISO3)


# Combine -----------
library(ggplot2)
library(dplyr)
library(forcats)
library(patchwork)
library(viridis)

# ================================================
# Order countries by DALYs
# ================================================
country_order <- burden_ischaemic_2023 %>%
  filter(iso3 %in% iso3_subsaharan) %>%
  arrange(val) %>%
  pull(iso3)



# ================================================
# Panel A: Hospital procedures
# ================================================
procedures_list <- list(
  "Alteplase" = alteplase,
  "Thrombolysis" = thrombolysis,
  "Coronary proc." = coronary_procedures
)

combined_procedures <- bind_rows(lapply(names(procedures_list), function(nm){
  procedures_list[[nm]] %>% mutate(Procedure = nm)
})) %>%
  right_join(expand.grid(SpatialDimValueCode = iso3_subsaharan,
                         Procedure = names(procedures_list)),
             by = c("SpatialDimValueCode","Procedure")) %>%
  mutate(
    SpatialDimValueCode = factor(SpatialDimValueCode, levels = country_order),
    Value = fct_explicit_na(Value, na_level = "Unknown"),   # turn NA → "Unknown"
    Value = forcats::fct_collapse(Value, Unknown = c("Unknown","Missing"))  # merge Unknown + Missing
  )

panel_a <- ggplot(combined_procedures, aes(x = SpatialDimValueCode, y = Procedure, color = Value)) +
  geom_point(size = 5) +
  scale_color_manual(values = c("#FED789FF", "#453947FF", "#72874EFF", "#023743FF", "#A4BED5FF", "#453947FF"), name = "") +
  labs(x = NULL, y = "Public health\nsystem availability") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        axis.text.y = element_text(size = 8))

# ================================================
# Panel B: Scanning capacity (MRI and CT) - Lollipop plot
scanning_template <- expand.grid(iso3 = iso3_subsaharan,
                                 Measure = c("MRI","CT"))
scanning_plot <- scanning_template %>%
  left_join(scanning_data, by = c("iso3","Measure")) %>%
  mutate(
    iso3 = factor(iso3, levels = country_order),
    Measure = factor(Measure, levels = c("MRI","CT"))
  )

panel_b <- ggplot(scanning_plot, aes(x = iso3, y = Value, color = Measure)) +
  geom_segment(aes(x = iso3, xend = iso3, y = 0, yend = Value), color = "#023743FF") +
  geom_point(size = 3) +
  scale_color_manual(values = c("MRI" = "#023743FF", "CT" = "#A4BED5FF"), name = "") +
  labs(x = "Country", y = "Density of imaging\nscanners per million") +
  theme_classic() +
  theme(
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
    axis.text.y = element_text(size = 8),
    legend.position = "right"
  ) +
  guides(color = guide_legend(ncol = 1))

# ================================================
# Panel C: Hospital beds per 100k
# ================================================
hospital_beds_data_ssa <- tibble(iso3 = iso3_subsaharan) %>%
  left_join(
    hospital_beds %>%
      filter(IsLatestYear == TRUE) %>%
      transmute(iso3 = SpatialDimValueCode, FactValueNumeric),
    by = "iso3"
  )

hospital_beds_plot <- hospital_beds_data_ssa %>% 
  mutate(iso3 = factor(iso3, levels = country_order))
median_val <- median(hospital_beds_plot$FactValueNumeric, na.rm = TRUE)
median_val
panel_c <- ggplot(hospital_beds_plot, aes(x = iso3, y = FactValueNumeric)) +
  geom_col(fill = "#476F84FF") +
  labs(x = NULL, y = "Hospital beds\nper 10k") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        axis.title.y = element_text(size = 10)) + 
  geom_hline(yintercept = median_val, linetype = "dotted", color = "black")


# ================================================
# Combine Panels Vertically
# ================================================
figure <- panel_a / panel_b / panel_c +
  plot_layout(heights = c(0.8, 0.8, 1.1)) +  # removed guides = "collect"
  plot_annotation(tag_levels = list(c("a", "b", "c"))) &
  theme(
    plot.tag.position = c(0, 1),
    plot.tag = element_text(face = "bold", size = 16)
  )

# Display figure
figure

# ================================================
# Save figure
# ================================================
ggsave("~/Desktop/cardiovascular_capacity/analysis/figures/secondary_tertiary_figure.pdf",
       figure, width = 11, height = 6, device = cairo_pdf)
ggsave(
  "~/Desktop/cardiovascular_capacity/analysis/figures/secondary_tertiary_figure.png",
  figure,
  width = 11,
  height = 6,
  dpi = 300  # good resolution for publication
)











