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

# Load
workbook <- loadWorkbook(data_path, password = data_password)
df <- readWorksheet(workbook, 3) 

################################################################################
#                               IMD plot                                       #
################################################################################

imd_plt <- df %>%
  filter(Child_Age != "20+") %>%
  mutate(
    IMD_Quintile = floor((IMD_Decile + 1) / 2)
  ) %>%
  group_by(IMD_Quintile) %>%
  summarise(
    Hospital_Admissions = sum(Hospital_Admissions),
    TotalPopulation = sum(TotalPopulation),
    PersonYears = 3 * TotalPopulation
  ) %>%
  group_by(IMD_Quintile) %>%
  phe_rate(
    x = Hospital_Admissions,
    n = PersonYears,
    multiplier = 100000
  ) %>%
  ggplot(
    aes(x = IMD_Quintile, y = value)
    ) +
  geom_col(fill = bcc_cols("purple")) +
  geom_errorbar(aes(ymin = lowercl, ymax = uppercl), 
                width = 0.5) +
  theme_bcc() +
  labs(
    title = " Birmingham Child Asthma Hospital Admission Rate (2023/25)",
    y = "Rate per 100,000 persons (0 to 19 years)",
    x = "Index of Multiple Deprivation Quintile",
    caption = "Source: BSol ICB SUS Data"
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

ggsave("output/child_asthma_hosp_imd_23to25.png", imd_plt,
       width = 9, height = 6)

################################################################################
#                               Age plot                                       #
################################################################################

age_plt <- df %>%
  group_by(Child_Age) %>%
  summarise(
    Hospital_Admissions = sum(Hospital_Admissions),
    TotalPopulation = sum(TotalPopulation),
    PersonYears = 3 * TotalPopulation
  ) %>%
  group_by(Child_Age) %>%
  phe_rate(
    x = Hospital_Admissions,
    n = PersonYears,
    multiplier = 100000
  ) %>%
  ggplot(
    aes(x = Child_Age, y = value)
  ) +
  geom_col(fill = bcc_cols("purple")) +
  geom_errorbar(aes(ymin = lowercl, ymax = uppercl), 
                width = 0.5) +
  theme_bcc() +
  labs(
    title = " Birmingham Asthma Hospital Admission Rate (2023/25)",
    y = "Rate per 100,000 persons",
    x = "Patient Age (Years)",
    caption = "Source: BSol ICB SUS Data"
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

ggsave("output/child_asthma_hosp_age_23to25.png", age_plt,
       width = 9, height = 6)