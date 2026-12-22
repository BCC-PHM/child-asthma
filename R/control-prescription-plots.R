library(dplyr)
library(readxl)
library(XLConnect)
library(ggplot2)
library(PHEindicatormethods)
library(BSol.mapR)
library(bcctheme)
source("R/config.R")

################################################################################
#                  Load "birmingham-child-asthma-23to25.xlsx"                  #
################################################################################

workbook <- loadWorkbook(data_path, password = data_password)
df <- readWorksheet(workbook, "inhaler-prescriptions") 

lsoa_to_ward <- readxl::read_excel("data/lsoa21-lookup.xlsx") %>%
  rename(
    LSOA21 = lsoa21cd,
    Ward = wd25nm
  ) %>%
  select(LSOA21, Ward)

# Calculate Birmingham average child rate
wb_rate <- df %>%
  filter(
    Child_Age != "20+",
    Ethnicity == "White British"
    ) %>%
  summarise(
    Control_Inhaler = sum(Control_Inhaler),
    TotalPopulation = sum(TotalPopulation),
    PersonYears = 3 * TotalPopulation
  ) %>%
  phe_rate(
    x = Control_Inhaler,
    n = PersonYears,
    multiplier = 100
  ) 

################################################################################
#                               IMD plot                                       #
################################################################################

imd_data <- df %>%
  filter(Child_Age != "20+") %>%
  mutate(
    IMD_Quintile = floor((IMD_Decile + 1) / 2)
  ) %>%
  group_by(IMD_Quintile) %>%
  summarise(
    Control_Inhaler = sum(Control_Inhaler),
    TotalPopulation = sum(TotalPopulation),
    PersonYears = 3 * TotalPopulation
  ) %>%
  group_by(IMD_Quintile) %>%
  phe_rate(
    x = Control_Inhaler,
    n = PersonYears,
    multiplier = 100
  ) %>%
  mutate(
    Age = "0-19 years"
  )

imd_plt <- imd_data %>%
  ggplot(
    aes(x = IMD_Quintile, y = value)
    ) +
  geom_col(fill = bcc_cols("purple")) +
  geom_errorbar(aes(ymin = lowercl, ymax = uppercl), 
                width = 0.5) +
  theme_bcc() +
  labs(
    title = "Children Prescribed a Control Inhaler (2023/25)",
    y = "Percentage of Children (0 to 19 years)",
    x = "Index of Multiple Deprivation Quintile",
    caption = "Source: BSol ICB Primary Care Prescriptions (BNF: 3.2) and Primary Care Registrations"
  ) +
  scale_x_continuous(
    breaks = 1:5,
    labels = c("1\n(Most deprived)", "2", "3", "4", "5\n(Least deprived)")
  ) +
  scale_y_continuous(
    expand = c(0, 0)
  ) +
  theme(
    plot.title = element_text(size = 16)
  )

imd_plt

ggsave("output/Control_inhalers/child_Control_inhalers_imd_23to25.png", imd_plt,
       width = 9, height = 6)

################################################################################
#                               Age plot                                       #
################################################################################

age_data <- df %>%
  group_by(Child_Age) %>%
  summarise(
    Control_Inhaler = sum(Control_Inhaler),
    TotalPopulation = sum(TotalPopulation),
    PersonYears = 3 * TotalPopulation
  ) %>%
  group_by(Child_Age) %>%
  phe_rate(
    x = Control_Inhaler,
    n = PersonYears,
    multiplier = 100
  ) %>%
  mutate(
    Age = "0-19 years"
  )

age_plt <- age_data %>%
  ggplot(
    aes(x = Child_Age, y = value)
  ) +
  geom_col(fill = bcc_cols("purple")) +
  geom_errorbar(aes(ymin = lowercl, ymax = uppercl), 
                width = 0.5) +
  theme_bcc() +
  labs(
    title = "Persons Prescribed a Control Inhaler (2023/25)",
    y = "Percentage of Children (0 to 19 years)",
    x = "Patient Age (Years)",
    caption = "Source: BSol ICB Primary Care Prescriptions (BNF: 3.2) and Primary Care Registrations"
  ) +
  scale_x_discrete(
    limits = c("0 to 4", "5 to 9", "10 to 15", "16 to 19", "20+")
  ) +
  scale_y_continuous(
    expand = c(0, 0)
  ) +
  theme(
    plot.title = element_text(size = 16)
  )

age_plt

ggsave("output/Control_inhalers/child_Control_inhalers_age_23to25.png", age_plt,
       width = 9, height = 6)


################################################################################
#                             Ethnicity plot                                   #
################################################################################

eth_data <- df %>%
  filter(Child_Age != "20+") %>%
  mutate(
    Ethnicity = case_when(
      Ethnicity == "African" ~ "Black African",
      Ethnicity == "Caribbean" ~ "Black Caribbean",
      Ethnicity == "White British" ~ "White British*",
      TRUE ~ Ethnicity
    )
  ) %>%
  group_by(Ethnicity) %>%
  summarise(
    Control_Inhaler = sum(Control_Inhaler),
    TotalPopulation = sum(TotalPopulation),
    PersonYears = 3 * TotalPopulation
  ) %>%
  filter(
    Control_Inhaler > 10
  ) %>%
  group_by(Ethnicity) %>%
  phe_rate(
    x = Control_Inhaler,
    n = PersonYears,
    multiplier = 100
  ) %>%
  arrange(value) %>%
  mutate(
    Age = "0-19 years",
    Ethnicity = factor(Ethnicity, levels = Ethnicity)
  )


eth_plt <- eth_data %>%
  mutate(
    Ethnicity = stringr::str_wrap(Ethnicity, 20),
    Difference = case_when(
      uppercl < wb_rate[["lowercl"]] ~ "Significantly lower",
      lowercl > wb_rate[["uppercl"]] ~ "Significantly higher",
      TRUE ~ "No significant difference"
    )
    ) %>%
  ggplot(
    aes(y = Ethnicity, x = value, fill = Difference)
  ) +
  geom_col() +
  geom_errorbar(aes(xmin = lowercl, xmax = uppercl), 
                width = 0.5) +
  theme_bcc() +
  labs(
    title = "Childen Prescribed a Control Inhaler (2023/25)",
    y = "",
    x = "Percentage of Children (0 to 19 years)",
    caption = "Source: BSol ICB Primary Care Prescriptions (BNF: 3.2) and Primary Care Registrations"
  ) +
  scale_x_continuous(
    expand = c(0, 0)
  ) +
  scale_y_discrete(
    limits = stringr::str_wrap(rev(unique(eth_data$Ethnicity)), 20)
  ) +
  theme(
    plot.title = element_text(size = 16, hjust = -1),
    legend.position = "top"
  ) +
  scale_fill_manual(
    breaks = c("Significantly lower", "No significant difference", "Significantly higher"),
    values = c("#DC582A", "#3c3c3b", "#84329B")
  )

eth_plt

ggsave("output/Control_inhalers/child_Control_inhalers_eth_23to25.png", eth_plt,
       width = 9, height = 9)

################################################################################
#                               Map by ward                                    #
################################################################################

ward_data <- df %>%
  filter(Child_Age != "20+") %>%
  left_join(
    lsoa_to_ward, 
    by = join_by("LSOA21")
  ) %>%
  group_by(Ward) %>%
  summarise(
    Control_Inhaler = sum(Control_Inhaler),
    TotalPopulation = sum(TotalPopulation),
    PersonYears = 3 * TotalPopulation
  ) %>%
  group_by(Ward) %>%
  phe_rate(
    x = Control_Inhaler,
    n = PersonYears,
    multiplier = 100
  ) %>%
  mutate(
    value = case_when(
      Control_Inhaler < 5 ~ NA,
      TRUE ~ value
    )
  ) 
  

rate_map <- plot_map(
  ward_data,
  value_header = "value",
  map_type = "Ward",
  area_name = "Birmingham",
  textNA = NA,
  fill_title = "Percentage of Children (0 to 19 years)",
  palette = bcc_pal(reverse = T)(100),
  style = "cont"
  ) +
  tmap::tm_layout(
    scale = 0.7,
    legend.bg.alpha = 0,
    text.fontfamily = "Verdana"
  ) +
  tmap::tm_title(
    text = "Childen Prescribed a Control Inhaler (2023/25)",
    size = 1.2,
    color = bcc_cols("black"),
    fontface = 2
  )

save_map(
  rate_map,
  save_name = "output/control_inhalers/child_Control_inhalers_map_23to25.png"
)

################################################################################
#                                Save data                                     #
################################################################################

output <- list(
  "Age" = age_data,
  "Ethnicity" = eth_data,
  "IMD" = imd_data,
  "Ward" = ward_data
)

writexl::write_xlsx(output, "output/control_inhalers/child_Control_inhalers_23to25.xlsx")