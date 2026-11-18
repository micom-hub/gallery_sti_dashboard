#Table 1 Data Set-up: Case Demographic Distributions for STI Disease Report
#Stephanie Iorga
#3-17-2025


#Current dataset includes dempgraphic variables: Sex (Sex_at_Birth) and Age (as Age and Age_Units)
#Column DOB was removed from the shared dataset
#MDSS provides more demographic variables (race etc.)

#produce distribution summaries for all available demographic variables by disease and month_year


#edit race ethnicity column variables
# race_ethnicity_variables <- function(in_data){
#   add_raceeth = in_data %>%
#     mutate(
#       Race_Broad = case_when(
#         grepl("American Indian or Alaska Native", Race) ~ "American Indian or Alaska Native",
#         Race == "Black/African American" ~ "Black/African American",
#         Race == "Asian" ~ "Asian",
#         Race == "Hawaiian or Pacific Islander" ~ "Hawaiian or Pacific Islander",
#         Race == "Caucasian" ~ "White",
#         Race == "Other" ~ "Other",
#         Race == "Unknown" ~ "Unknown",
#         T ~ "Multiple Race")
#     )
#   return(add_raceeth)
# }

################################################################################
# input = dataframe of mdss data. Must include columns Referral_Date, Sex_at_Birth
# Age, Age_Units, Race, Arab_Ethnicity, Hispanic_Ethnicity

# output = dataframe with calculated demographic values. Columns = Referral_Month, 
# Value, Count, Demographic_Category



create_table_1_data <- function(in_data){
  
  #in_data <- disease1_data
  
  in_data <- in_data %>% mutate(Referral_Date = as.Date(Referral_Date, format = "%m/%d/%Y"))
  # transform Referral Date to Date object
  
  in_data <- in_data %>%
    mutate(Referral_Month = paste0(month(Referral_Date, label = TRUE, abbr = FALSE), " ",
                                   year(Referral_Date)))
  # create a nicely formatted Month/Year column
  
  #look at the age and age_units columns, check they are all years
  # in_data <- in_data %>%
  #   mutate(
  #     Age = case_when(
  #       Age_Units %in% c("Months", "months") ~ Age / 12,
  #       Age_Units %in% c("Days", "days") ~ Age / 365,
  #       Age_Units %in% c("Weeks", "weeks") ~ Age / 52,
  #       TRUE ~ Age
  #     ), # convert all ages to years
  #     Age_Units = ifelse(Age_Units %in% c("Months", "months", "Days", "days", "Weeks", "weeks"), "Years", Age_Units)
  #   )
  
  # trim leading/lagging whitespace off of variables of interest, for more
  # exact groupings
  in_data <- in_data %>% mutate(Race = trimws(Race), 
                                Arab_Ethnicity = trimws(Arab_Ethnicity), 
                                Hispanic_Ethnicity = trimws(Hispanic_Ethnicity))
  
  
  # in_data <- in_data %>%
  #   mutate(
  #     AgeCat = case_when(
  #       is.na(Age) | Age == "" ~ NA_character_,
  #       #Age <= 156 & Age_Units != "Years" ~ "0-13 years",
  #       # don't need this any longer, the above 51-61 changes everything to years
  #       Age < 14 ~ "0-13 years",
  #       Age < 18 ~ "14-17 years",
  #       Age < 25 ~ "18-24 years",
  #       Age < 35 ~ "25-34 years",
  #       Age >= 35 ~ "35+ years",
  #       TRUE ~ NA_character_
  #     )
  #     # create a binned age category variable
  #   )
  
  ### apply rules ###
  
  # group race data to more broad categories
  in_data <- in_data %>% 
    mutate(
      Race = ifelse(
        grepl("Unknown", Race) & grepl(",", Race),
        gsub(", Unknown|Unknown, |Unknown","", Race),
        Race
      ),
      Race_Broad = case_when(
        grepl("American Indian or Alaska Native", Race) ~ "American Indian or Alaska Native",
        Race == "Black or African American" ~ "Black or African American",
        Race == "Asian" ~ "Asian",
        Race == "Native Hawaiian or Other Pacific Islander" ~ "Native Hawaiian or Other Pacific Islander",
        Race == "Caucasian" ~ "White",
        Race == "Other Race" ~ "Other Race",
        Race == "Unknown" ~ "Unknown",
        Race == "Refused to Answer" ~ "Unknown",
        Race == "" ~ "Unknown",
         T ~ "Other Race"),

      Arab_Status = case_when(
        Arab_Ethnicity == "" ~ "Unknown",
        T ~ Arab_Ethnicity
      ),
      Hispanic_Status = case_when(
        Hispanic_Ethnicity == "" ~ "Unknown", 
        T ~ Hispanic_Ethnicity
      ),
      Gi_status = case_when(
        Gender_Identity == "" ~ "UNK", 
        T ~ Gender_Identity
      )
    )
  
  
  #get race summary
  race_summary <- in_data %>%
    group_by(Referral_Month, Race_Broad) %>% # group by referral month and Race Category
    summarise(Total = n(), .groups = "drop")%>% # count the total cases
    ungroup()%>%
    group_by(Referral_Month)%>% # then group by just month
    mutate(race_percent = round((Total / sum(Total)*100), 0))%>% # and create the percentage value
    ungroup()%>%
    mutate(Demographic_Category = "Race (N)")%>% # add a descriptive value
    rename(Value = Race_Broad)%>%
    mutate(Count = paste0(Total, " (", race_percent, "%)"))%>% # format it
    select(Referral_Month, Value, Count, Demographic_Category) # select only the columns of interest
  
  #get arab ethnicity summary
  arab_summary <- in_data %>%
    group_by(Referral_Month, Arab_Status) %>%
    summarise(Total = n(), .groups = "drop")%>%
    ungroup()%>%
    group_by(Referral_Month)%>%
    mutate(arab_percent = round((Total / sum(Total)*100), 0))%>%
    ungroup()%>%
    mutate(Demographic_Category = "Arab Ethnicity (N)")%>%
    rename(Value = Arab_Status)%>%
    mutate(Count = paste0(Total, " (", arab_percent, "%)"))%>%
    select(Referral_Month, Value, Count, Demographic_Category)
  
  #get hispanic ethnicity summary
  hispanic_summary <- in_data %>%
    group_by(Referral_Month, Hispanic_Status) %>%
    summarise(Total = n(), .groups = "drop")%>%
    ungroup()%>%
    group_by(Referral_Month)%>%
    mutate(hispanic_percent = round((Total / sum(Total)*100), 0))%>%
    ungroup()%>%
    mutate(Demographic_Category = "Hispanic Ethnicity (N)")%>%
    rename(Value = Hispanic_Status)%>%
    mutate(Count = paste0(Total, " (", hispanic_percent, "%)"))%>%
    select(Referral_Month, Value, Count, Demographic_Category)
  
  #get sex distribution
  sex_summary <- in_data %>% 
    group_by(Referral_Month, Sex_at_Birth) %>%
    summarise(Total = n(), .groups = "drop") %>% # calculates the total n count of sex_at_birth categories by referral month
    ungroup() %>%
    group_by(Referral_Month) %>%
    mutate(sex_percent = round((Total / sum(Total)*100), 0)) %>% # calculates the percent of all cases that were each sex_at_birth category
    ungroup() %>%
    mutate(Demographic_Category = "Sex (N)") %>% # create a text column
    rename(Value = Sex_at_Birth) %>% # rename
    mutate(Count = paste0(Total, " (", sex_percent, "%)")) %>% # format 
    select(Referral_Month, Value, Count, Demographic_Category)
  # have to create "generic" column names, so we can join it with other demographic data
  
  #get gender identity summary
  gi_summary <- in_data %>%
    group_by(Referral_Month, Gi_status) %>%
    summarise(Total = n(), .groups = "drop")%>%
    ungroup()%>%
    group_by(Referral_Month) %>%
    mutate(gi_percent = round((Total / sum(Total)*100), 0)) %>%
    ungroup()%>%
    mutate(Demographic_Category = "Gender Identity (N)") %>%
    rename (Value = Gi_status) %>%
    mutate(Count = paste0(Total, " (", gi_percent, "%)")) %>%
    select(Referral_Month, Value, Count, Demographic_Category)
  
  # sex_summary <- sex_summary %>%
  #   mutate(Count = as.character(Count))
  # unnecessary
  
  # #get age distribution
  # age_summary <- in_data %>%
  #   group_by(Referral_Month) %>%
  #   summarise(
  #     mean_age = round(mean(Age, na.rm = TRUE), 0), # calculates mean age of cases per month
  #     median_age = round(median(Age, na.rm = TRUE), 0), # calculates median age of cases per month
  #     sd_age = round(sd(Age, na.rm = TRUE),0), # standard dev
  #     min_age = round(min(Age, na.rm = TRUE), 0), # minimum
  #     max_age = round(max(Age, na.rm = TRUE), 0)) %>% # maximum
  #   # all rounded to the nearest integer
  #   ungroup() %>%
  #   mutate(
  #     mean_sd = paste0(mean_age, " (", sd_age, ")"), # add some formatting
  #     median_range = paste0(median_age, " [",min_age, ", ", max_age, "]")) %>% # add some formatting
  #   select(Referral_Month, mean_sd, median_range) %>%
  #   pivot_longer(cols = c(mean_sd, median_range), names_to = "Value", values_to = "Count") %>% # rearrange columns and name
  #   mutate(Demographic_Category = "Age (Years)")
  
  
  # age_group_summary <- in_data %>%
  #   group_by(Referral_Month, AgeCat)%>%
  #   summarise(Total = n(), .groups = "drop")%>%
  #   ungroup()%>%
  #   rename(Value = AgeCat)%>%
  #   mutate(Count = Total) %>%
  #   mutate(Demographic_Category = "Age Group (N)")%>%
  #   select(Referral_Month, Value, Count, Demographic_Category)
  # 
  # age_group_summary <- age_group_summary %>%
  # mutate(Count = as.character(Count))
  
  demo_summary <- bind_rows(sex_summary, gi_summary, race_summary, arab_summary, hispanic_summary) #age_summary, age_group_summary, 
  # combine our available demographic categories
  
  ##############################################################################
  # Filling in Table with all Options for Completeness
  
  # Get all unique variables from each column
  unique_race <- c("American Indian or Alaska Native", "Black or African American", "Asian", "Native Hawaiian or Other Pacific Islander", 
                   "White", "Other Race", "Unknown")
  
  unique_race <- tibble(Value = unique_race, Demographic_Category = rep("Race (N)", length(unique_race)))
  
  unique_arab <- c("Non-Arab", "Arab", "Unknown", "Refused to Answer")
  
  unique_arab <- tibble(Value = unique_arab, Demographic_Category = rep("Arab Ethnicity (N)", length(unique_arab)))
  
  unique_hispanic <- c("Hispanic or Latino", "Not Hispanic or Latino", "Unknown", "Refused to Answer")
  
  unique_hispanic <- tibble(Value = unique_hispanic, Demographic_Category = rep("Hispanic Ethnicity (N)", length(unique_hispanic)))
  
  unique_sex <- c("Male", "Female")
  
  unique_sex <- tibble(Value = unique_sex, Demographic_Category = rep("Sex (N)", length(unique_sex)))
  
  unique_gi <- c("M", "F", "MTF", "FTM", "R", "UNK", "NONBINARY")
  
  unique_gi <- tibble(Value = unique_gi, Demographic_Category = rep("Gender Identity (N)", length(unique_gi)))
  
  # unique_age <- c("mean_sd", "median_range")
  # 
  # unique_age <- tibble(Value = unique_age, Demographic_Category = rep("Age (Years)", length(unique_age)))
  # 
  # unique_age_group <- c("0-13 years", "14-17 years", "18-24 years", "25-34 years", "35+ years")
  # 
  # unique_age_group <- tibble(Value = unique_age_group, Demographic_Category = rep("Age Group (N)", length(unique_age_group)))

  # Combine all unique variables into a table
  value_table <- rbind(unique_race, unique_arab, unique_hispanic, unique_sex, unique_gi) # unique_age, unique_age_group
  
  # Get all unique Referral_Month 
  referral_months <- in_data %>% distinct(Referral_Month) %>% pull(Referral_Month)
  
  # Create a full combination of Referral_Month and all Values
  variable_table <- data.frame()
  
  for (every_month in referral_months){
    
    new_set <- value_table
    new_set$Referral_Month <- every_month
    variable_table <- rbind(variable_table, new_set)
    
  }
  
  
  all_demo_summary <- variable_table %>%
    full_join(demo_summary, by = c("Referral_Month", "Value", "Demographic_Category"))
  
  ##############################################################################
  
  all_demo_summary <- all_demo_summary %>% mutate(Count = case_when(is.na(Count) ~ "0 (0%)", 
                                                                    T ~ Count))
  
  # is.na(Count) & Value == "mean_sd" ~ "0 (0)", 
  # is.na(Count) & Value == "median_range" ~ "0 [0, 0]",
  # is.na(Count) & Value == "0-13 years" ~ "0",
  # is.na(Count) & Value == "14-17 years" ~ "0",
  # is.na(Count) & Value == "18-24 years" ~ "0",
  # is.na(Count) & Value == "25-34 years" ~ "0",
  # is.na(Count) & Value == "35+ years" ~ "0",
  
  #all_demo_summary$Count[is.na(all_demo_summary$Count)] <- "0 (0%)"
  
  return(all_demo_summary)
  
}


