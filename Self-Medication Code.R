# Read the CSV file
raw_csv <- read.csv("C:/Users/admn/OneDrive/Desktop/CUEA/CMT 429/Self-Medication.csv")


# Load libraries
library(dplyr)
library(stringr)
library(janitor)
library(ggplot2)

# Clean column names
clean_data <- raw_csv %>%
  clean_names() %>%
  mutate(across(everything(), str_trim)) %>%
  mutate(across(everything(), ~na_if(., "")))

clean_data <- edit(clean_data)

# Rename variables
clean_data <- clean_data %>%
  rename(
    age_group = what_is_your_age_group,
    gender = what_is_your_gender,
    education = what_is_your_highest_level_of_education,
    employment_status = what_is_your_employment_status,
    facility_type = what_type_of_healthcare_facility_do_you_use_most_often,
    insurance_cover = do_you_have_health_insurance_cover,
    insurance_type = what_type_of_insurance_do_you_use,
    access_healthcare = how_easy_is_it_for_you_to_access_health_care_services,
    frequency = how_often_do_you_self_medicate,
    medicine_type = which_type_of_medicine_do_you_use,
    source_medicine = what_is_your_main_source_of_medicine,
    monthly_spend = how_much_do_you_approximately_spend_per_month_on_self_medication_in_ksh,
    reasons_selfmed = what_are_your_main_reasons_for_self_medicating,
    save_time_money = do_you_believe_self_medication_helps_you_save_time_or_money,
    consult_pharmacist = do_you_consult_a_pharmacist_before_purchasing_drugs,
    side_effect = have_you_ever_experienced_any_side_effect_after_self_medicating,
    side_effect_type = if_yes_what_kind,
    selfmed_safe = in_your_opinion_do_you_think_self_medication_is_safe,
    recommend_selfmed = would_you_recommend_self_medication,
    challenges_healthcare = in_your_opinion_what_is_the_biggest_challenges_in_accessing_quality_healthcare,
    reduce_unsafe_selfmed = what_measures_do_you_think_should_be_taken_to_reduce_unsafe_self_medication_practices
  )


# Structure and summary after cleaning
head(clean_data)
str(clean_data)
summary(clean_data)


# Create a numeric 'age' midpoint
clean_data <- clean_data %>%
  mutate(age_num = case_when(
    age_group == "Under 18" ~ 17,
    age_group == "18-24" ~ 21,
    age_group == "25-34" ~ 29,
    age_group == "35-44" ~ 39,
    age_group == "45-54" ~ 49,
    age_group == "55+" ~ 60,
    TRUE ~ NA_real_
  ))




# Convert variables to appropriate types
clean_data <- clean_data %>%
  mutate(
    gender = factor(gender),
    education = factor(education),
    employment_status = factor(employment_status),
    frequency = factor(frequency,
                       levels = c("Never", "Rarely", "Sometimes", "Often", "Always"),
                       ordered = TRUE),
    insurance_cover = factor(insurance_cover, levels = c("No", "Yes")),
    selfmed_safe = factor(selfmed_safe, levels = c("No", "Yes")),
    monthly_spend = as.numeric(str_replace_all(monthly_spend, "[^0-9.]", ""))
  )



#                                       ---------- Visualizing ------------ 


# Age Distribution (Histogram + Smooth Density)
ggplot(clean_data, aes(x = age_num)) +
  geom_histogram(aes(y = ..density..), binwidth = 5, fill = "#1F77B4", color = "white", alpha = 0.8) +
  geom_density(color = "#FF7F0E", size = 1.2) +
  labs(
    title = "Age Distribution of Respondents", x = "Age (Years)", y = "Density") +
  theme_minimal(base_size = 14) + theme(plot.title = element_text(hjust = 0.5, face = "bold"), panel.grid.minor = element_blank())


# Gender Distribution (Bar with Percent Labels)
clean_data %>%
  filter(!is.na(gender)) %>%
  count(gender) %>%
  mutate(Percent = n / sum(n)) %>%
  ggplot(aes(x = gender, y = Percent, fill = gender)) +
  geom_col(width = 0.6, color = "white") +
  geom_text(aes(label = percent(Percent)), vjust = -0.5, fontface = "bold") +
  scale_fill_manual(values = c("#1F77B4", "#FF7F0E")) +
  labs(title = "Gender Distribution", x = "Gender", y = "Percentage") +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "none"
  )

# Education Level (Horizontal Bar Chart)
clean_data %>%
  filter(!is.na(education)) %>%
  count(education) %>%
  mutate(Percent = n / sum(n)) %>%
  ggplot(aes(x = reorder(education, Percent), y = Percent, fill = education)) +
  geom_col(color = "white") +
  geom_text(aes(label = percent(Percent)), hjust = -0.1, fontface = "bold") +
  coord_flip() +
  scale_fill_manual(values = c("#1F77B4", "#FF7F0E", "#A6CEE3", "#FDBF6F")) +
  labs(title = "Highest Education Level", x = NULL, y = "Percentage") +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "none"
  )



# Employment Status (Bar + Percentage Labels)
clean_data %>%
  filter(!is.na(employment_status)) %>%
  count(employment_status) %>%
  mutate(Percent = n / sum(n)) %>%
  ggplot(aes(x = reorder(employment_status, -Percent), y = Percent, fill = employment_status)) +
  geom_col(color = "white") +
  geom_text(aes(label = percent(Percent)), vjust = -0.5, fontface = "bold") +
  scale_fill_manual(values = c("#1F77B4", "#FF7F0E", "#A6CEE3", "#FDBF6F")) +
  labs(title = "Employment Status of Respondents", x = "Employment Status", y = "Percentage") +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "none"
  )



# Facility Type
clean_data %>%
  filter(!is.na(facility_type)) %>%
  count(facility_type) %>%
  mutate(Percent = n / sum(n)) %>%
  ggplot(aes(x = reorder(facility_type, Percent), y = Percent, fill = facility_type)) +
  geom_col(color = "white") +
  geom_text(aes(label = scales::percent(Percent)), hjust = -0.1, fontface = "bold") +
  coord_flip() +
  scale_fill_brewer(palette = "Set2") +  # ✅ fixes the error automatically
  labs(
    title = "Most Frequently Used Healthcare Facility Type",
    x = NULL, 
    y = "Percentage"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "none"
  )



# Health Insurance Cover
clean_data %>%
  filter(!is.na(insurance_cover)) %>%
  count(insurance_cover) %>%
  mutate(percent = round(100 * n / sum(n), 1)) %>%
  ggplot(aes(x = "", y = n, fill = insurance_cover)) +
  geom_col(width = 1, color = "white") +
  coord_polar(theta = "y") +
  geom_text(aes(label = paste0(percent, "%")),
            position = position_stack(vjust = 0.5),
            color = "white", size = 5, fontface = "bold") +
  scale_fill_manual(values = c("#1F77B4", "#FF7F0E")) +
  labs(title = "Health Insurance Coverage", fill = "Insurance Cover") +
  theme_void() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14))


# Insurance Cover Type
clean_data %>%
  filter(!is.na(insurance_type)) %>%
  count(insurance_type) %>%
  mutate(Percent = n / sum(n)) %>%
  ggplot(aes(x = reorder(insurance_type, Percent), y = Percent, fill = insurance_type)) +
  geom_col(color = "white") +
  geom_text(aes(label = percent(Percent)), hjust = -0.1, fontface = "bold") +
  coord_flip() +
  scale_fill_manual(values = c("#1F77B4", "#FF7F0E", "#A6CEE3")) +
  labs(title = "Type of Health Insurance Used", x = NULL, y = "Percentage") +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        legend.position = "none")


# Ease of Access to Health care
clean_data %>%
  filter(!is.na(access_healthcare)) %>%
  count(access_healthcare) %>%
  mutate(Percent = n / sum(n)) %>%
  ggplot(aes(x = reorder(access_healthcare, -Percent), y = Percent, fill = access_healthcare)) +
  geom_col(color = "white") +
  geom_text(aes(label = percent(Percent)), vjust = -0.5, fontface = "bold") +
  scale_fill_manual(values = c("#1F77B4", "#FF7F0E", "#A6CEE3", "#FDBF6F")) +
  labs(title = "Ease of Access to Healthcare Services", x = "Ease Level", y = "Percentage") +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        legend.position = "none")


# Frequency of Self-Medication (Ordinal Bar)
clean_data %>%
  filter(!is.na(frequency)) %>%
  count(frequency) %>%
  mutate(Percent = n / sum(n)) %>%
  ggplot(aes(x = frequency, y = Percent, fill = frequency)) +
  geom_col(color = "white") +
  geom_text(aes(label = percent(Percent)), vjust = -0.5, fontface = "bold") +
  scale_fill_manual(values = c("#A6CEE3", "#1F77B4", "#FF7F0E", "#FDBF6F", "#2C3E50")) +
  labs(title = "Frequency of Self-Medication", x = "Frequency", y = "Percentage") +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "none"
  )


# Commonly used Medicines
clean_data %>%
  filter(!is.na(medicine_type)) %>%
  count(medicine_type) %>%
  mutate(Percent = n / sum(n)) %>%
  ggplot(aes(x = reorder(medicine_type, Percent), y = Percent, fill = medicine_type)) +
  geom_col(color = "white") +
  geom_text(aes(label = scales::percent(Percent)), hjust = -0.1, fontface = "bold") +
  coord_flip() +
  scale_fill_brewer(palette = "Set3") +   # 👈 professional color palette
  labs(
    title = "Most Commonly Used Medicines for Self-Medication",
    x = NULL,
    y = "Percentage"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "none"
  )


# Source of medicine
clean_data %>%
  filter(!is.na(source_medicine)) %>%
  count(source_medicine) %>%
  mutate(percent = round(100 * n / sum(n), 1)) %>%
  ggplot(aes(x = "", y = n, fill = source_medicine)) +
  geom_col(width = 1, color = "white") +
  coord_polar(theta = "y") +
  geom_text(aes(label = paste0(percent, "%")),
            position = position_stack(vjust = 0.5),
            color = "white", size = 4, fontface = "bold") +
  scale_fill_manual(values = c("#1F77B4", "#FF7F0E", "#A6CEE3", "#FDBF6F", "#2C3E50")) +
  labs(title = "Medicine Sources", fill = "Source") +
  theme_void() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14))



# Monthly Spend Distribution (Boxplot + Points)
spend_data <- clean_data %>% filter(!is.na(monthly_spend))
ggplot(spend_data, aes(x = "All Respondents", y = monthly_spend)) +
  geom_boxplot(fill = "#FFA726", color = "#2C3E50", width = 0.4, outlier.color = "#1E88E5") +
  geom_jitter(width = 0.15, alpha = 0.6, color = "#1E88E5", size = 4) +
  labs(
    title = "Monthly Spending on Self-Medication (KSh)",
    subtitle = "Each dot represents one respondent’s reported monthly spending",
    x = "",
    y = "Amount (KSh)"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, color = "gray30"),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  )



# Main reasons for Self-medication
reasons_summary <- clean_data %>%
  filter(!is.na(reasons_selfmed)) %>%
  count(reasons_selfmed) %>%
  mutate(Percent = round((n / sum(n)) * 100, 1)) %>%
  mutate(`Freq (%)` = paste0(n, " (", Percent, "%)")) %>%
  arrange(desc(n)) %>%
  select(Reason = reasons_selfmed, `Freq (%)`)


# Consultations
clean_data %>%
  filter(!is.na(consult_pharmacist)) %>%
  count(consult_pharmacist) %>%
  mutate(percent = round(100 * n / sum(n), 1)) %>%
  ggplot(aes(x = "", y = n, fill = consult_pharmacist)) +
  geom_col(width = 1, color = "white") +
  coord_polar(theta = "y") +
  geom_text(aes(label = paste0(percent, "%")),
            position = position_stack(vjust = 0.5),
            color = "white", size = 5, fontface = "bold") +
  scale_fill_manual(values = c("#FF7F0E", "#1F77B4")) +
  labs(title = "Consultation with Pharmacist Before Purchase", fill = "Response") +
  theme_void() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14))



#Experienced side effects
clean_data %>%
  filter(!is.na(side_effect)) %>%
  count(side_effect) %>%
  mutate(percent = round(100 * n / sum(n), 1)) %>%
  ggplot(aes(x = "", y = n, fill = side_effect)) +
  geom_col(width = 1, color = "white") +
  coord_polar(theta = "y") +
  geom_text(aes(label = paste0(percent, "%")),
            position = position_stack(vjust = 0.5),
            color = "white", size = 5, fontface = "bold") +
  scale_fill_manual(values = c("#1F77B4", "#FF7F0E")) +
  labs(title = "Experience of Side Effects After Self-Medication", fill = "Response") +
  theme_void() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14))


# side effects
side_effects_summary <- clean_data %>%
  filter(!is.na(side_effect_type)) %>%
  count(side_effect_type) %>%
  mutate(Percent = round((n / sum(n)) * 100, 1)) %>%
  mutate(`Freq (%)` = paste0(n, " (", Percent, "%)")) %>%
  arrange(desc(n)) %>%
  select(`Side Effect Type` = side_effect_type, `Freq (%)`)



# Opinion on if self-Medication is safe
clean_data %>%
  filter(!is.na(selfmed_safe)) %>%
  count(selfmed_safe) %>%
  mutate(percent = round(100 * n / sum(n), 1)) %>%
  ggplot(aes(x = "", y = n, fill = selfmed_safe)) +
  geom_col(width = 1, color = "white") +
  coord_polar(theta = "y") +
  geom_text(aes(label = paste0(percent, "%")),
            position = position_stack(vjust = 0.5),
            color = "white", size = 5, fontface = "bold") +
  scale_fill_manual(values = c("#FF7F0E", "#1F77B4")) +
  labs(title = "Is Self-Medication Safe?", fill = "Response") +
  theme_void() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14))


# Recommend self-medication
clean_data %>%
  filter(!is.na(recommend_selfmed)) %>%
  count(recommend_selfmed) %>%
  mutate(percent = round(100 * n / sum(n), 1)) %>%
  ggplot(aes(x = "", y = n, fill = recommend_selfmed)) +
  geom_col(width = 1, color = "white") +
  coord_polar(theta = "y") +
  geom_text(aes(label = paste0(percent, "%")),
            position = position_stack(vjust = 0.5),
            color = "white", size = 5, fontface = "bold") +
  scale_fill_manual(values = c("#1F77B4", "#FF7F0E")) +
  labs(title = "Would You Recommend Self-Medication?", fill = "Response") +
  theme_void() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14))



# Biggest challenges for accessing Health care
challenges_summary <- clean_data %>%
  filter(!is.na(challenges_healthcare)) %>%
  count(challenges_healthcare) %>%
  mutate(Percent = round((n / sum(n)) * 100, 1)) %>%
  mutate(`Freq (%)` = paste0(n, " (", Percent, "%)")) %>%
  arrange(desc(n)) %>%
  select(`Challenge` = challenges_healthcare, `Freq (%)`)


# Measures to reduce Unsafe self-Medication
measures_list <- clean_data %>%
  filter(!is.na(reduce_unsafe_selfmed)) %>%
  distinct(reduce_unsafe_selfmed) %>%
  arrange(reduce_unsafe_selfmed) %>%
  rename(`Suggested Measure` = reduce_unsafe_selfmed)


# save the cleaned data
write.csv(clean_data, "C:/Users/admn/OneDrive/Desktop/CUEA/CMT 429/Self-Medication.csv", row.names = FALSE)

