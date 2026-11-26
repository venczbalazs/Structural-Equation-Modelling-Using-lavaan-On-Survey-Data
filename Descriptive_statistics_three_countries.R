# Descriptive_statistics_three_countries.R
# Optional weighted descriptive statistics by country ----
# Run after section 1 has created sem3 and the recoded variable lists.

library(dplyr)
library(sjmisc)
library(writexl)

# The supplied cleaning and CFA script is named SEM3_ESS11_datacleaning+CFA.R.
source("SEM3_ESS11_datacleaning+CFA.R", encoding = "UTF-8")

# 4.1 Check the three-country analysis sample
table(sem3$cntry)

sem3 <- sem3 %>%
  filter(cntry %in% c("DE", "HU", "PL")) %>%
  droplevels()

table(sem3$cntry)

# Select the recoded education variable for each country.
sem3_desc <- sem3 %>%
  mutate(
    education_rec = case_when(
      cntry == "DE" ~ as.numeric(educde2_rec),
      cntry == "PL" ~ as.numeric(edlvipl_rec),
      cntry == "HU" ~ as.numeric(edlvdahu_rec),
      TRUE ~ NA_real_
    )
  )

# Include the model indicators and recoded control variables.
desc_vars <- c(
  inst_vars,
  soc_vars,
  trust_vars,
  subj_vars_rec,
  rel_vars_rec,
  "agea_rec",
  "gndr_rec",
  "education_rec",
  "polintr_rec"
)

# Calculate weighted descriptive statistics for one country.
# https://github.com/strengejacke/sjmisc/blob/HEAD/R/descr.R
make_desc <- function(country_code) {
  country_data <- sem3_desc %>%
    filter(cntry == country_code)
  
  sjmisc::descr(
    country_data,
    all_of(desc_vars),
    weights = "weight",
    show = c("n", "NA.prc", "mean", "sd", "range")
  ) %>%
    as.data.frame()
}

# Write one worksheet per country to the Excel workbook.
desc_tables <- list(
  "Germany" = make_desc("DE"),
  "Poland" = make_desc("PL"),
  "Hungary" = make_desc("HU")
)

write_xlsx(
  desc_tables,
  path = "Descriptive_statistics_three_countries.xlsx"
)

message("Excel workbook saved to: ", file.path(getwd(), "Descriptive_statistics_three_countries.xlsx"))