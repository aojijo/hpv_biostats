getwd()
hpv_data <- read_xlsx("C:/Users/USER/OneDrive/Documents/CMB fellowship/HPV Biostats/hpv_data.xlsx")
str(hpv_data)
summary(hpv_data)
colSums(is.na(hpv_data))
names(hpv_data) <- tolower(gsub(" ", "_", names(hpv_data)))
summary(hpv_data)
hpv_data <- hpv_data %>% 
  rename(
    patient_id = patient_no,
    hiv_diagnosis = when_first_diagnosed_with_hiv,
    treatment_started = year_when_treatment_was_started,
    collection_date = date_of_sample_collection,
    years_with_partner = years_lived_with_current_partner,
    drug_use = use_of_any_drugs,
  )
hpv_data$hiv_diagnosis <- as.Date(hpv_data$hiv_diagnosis,format = "%Y/%m/%d")
str(hpv_data$hiv_diagnosis)
str(hpv_data$treatment_started)
hpv_data$treatment_started <- as.Date(hpv_data$treatment_started,format = "%Y/%m/%d")
hpv_data$collection_date <- as.Date(hpv_data$collection_date,format = "%d/%m/%Y")
str(hpv_data$collection_date)
hpv_data$education_level <- recode(hpv_data$education_level,"Secondary school"="Secondary")
hpv_data$monthly_income <- factor(hpv_data$monthly_income,
                      levels = c("0-20000", "21000-35000"),
                      ordered = TRUE)
table(hpv_data$years_with_partner, useNA = "ifany")

hpv_data <- hpv_data %>% mutate(
  years_with_partner = case_when(
  str_detect(years_with_partner, "0-3") ~ "0-3",
  str_detect(years_with_partner, "4-9") ~ "4-9",
  str_detect(years_with_partner, "10-19") ~ "10-19",
  str_detect(years_with_partner, "20|above") ~ "20+",
  TRUE ~ NA_character_
))

hpv_dataog <- read_xlsx("C:/Users/USER/OneDrive/Documents/CMB fellowship/HPV Biostats/hpv_data.xlsx")

table(hpv_data$test_period, useNA = "ifany")
hpv_data <- hpv_data %>% rename(
  test_type = "test_undergone,via/vili,pap_smear",
  test_period = period_the_test_was_done
)
# Had to abandon, I'll try in a different order
hpv_data <- hpv_data %>% mutate(
  test_period = case_when(
    str_detect(test_period, "6 months") ~ "6",
    str_detect(test_period, "12-24") ~ "12-24",
    str_detect(test_period, "25-36") ~ "25-36",
    str_detect(test_period, "^36") ~ "36",
    str_detect(test_period, "More than 36") ~ "36+",
    TRUE ~ test_period
  ))

hpv_data <- hpv_data %>%
  mutate(
    test_period = case_when(
      str_detect(test_period, "More than 36") ~ "36+",
      str_detect(test_period, "^36 months") ~ "36",
      str_detect(test_period, "6 months") ~ "6",
      str_detect(test_period, "12-24") ~ "12-24",
      str_detect(test_period, "25-36") ~ "25-36",
      TRUE ~ test_period
    ))
table(hpv_data$times_given_birth, useNA = "ifany")

#Data Analysis
table(hpv_data$hpv_status)

hpv_pos <- hpv_data %>%filter(hpv_status == "Positive")
table(hpv_data$education_level)
hpv_data$education_level<- tolower(trimws(hpv_data$education_level))
colSums(is.na(hpv_pos))
