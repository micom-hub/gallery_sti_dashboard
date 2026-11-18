# main page of excel data set creation
# Stephanie Iorga, Julie (Jules) Gilbert
# 02/26/2025

# library(tidyverse)
# library(lubridate)
# library(here)

# Assumptions:
# 1) Dataset is just the disease we care about
# 2) Assume month and year is based on referral date (date column exists in the data and is formatted yyyy-mm-dd)
# 3) We have a Dataframe with the full list of names of people in each Team
# 4) Each case is identified individually with a unique ID (Investigation_ID)

################################################################################

### this function needs to be run first, prior to a formatting function
### as it creates the variables necessary for visualization

### function inputs = 
### 1) a dataframe of MDSS data. it must contain: InvestigationID, Referral_Date, 
### Has_pt_been_treated, INV_Last_Name, Information_Source, Sex_at_Birth, 
### Is_the_patient_pregnant, Investigation_Status
### 2) The first column should be called `Epi_Team` and the second should be called 
### `Not_Nursing_Team`. Any investigator last names that should be assigned as 
### Epi Team should be listed in the `Epi_Team` column. Any investigator last names 
### that should NOT be included in Nursing Team should be listed in the `Not_Nursing_Team` 
### column. Careful about the potential for individuals with the same last name!

### function outputs = dataframe
### contents: Month_Year, MDSS_Assignment,
### Total_cases_received, Total_cases_treated_count, Total_cases_treated_perc,
### Number_Cases_closed, Number_closed_treated, Num_closed_facility, Num_closed_female, 
### Num_female_pregnant_status, Perc_closed_treated, Perc_closed_facility, 
### Perc_female_pregnant_status, and Perc_cases_closed
### There will be one unique row for every combination of Month_Year and MDSS_Assignment

create_dataset_main <- function(input_data, MDSS_Assignment_Crosswalk){
  
    #input_data <- disease1_data
    #MDSS_Assignment_Crosswalk <- team_crosswalk
  
    ############################################################################
    
    #check structure of referral_date
    #str(input_data$Referral_Date)
    
    # creating a month and year variable off of referral date, in order to group by 
    # for our tables, since reporting is done by month
    input_data <- input_data %>% mutate(Referral_Date = as.Date(Referral_Date, format = "%m/%d/%Y"), #str in dataset is character! Need to transform into date format
                                    Month_piece = month(as.Date(Referral_Date),label = TRUE, abbr = TRUE), # this creates month as an abbreviation (i.e. "Jan" instead of "January")
                                    Year_piece = substr(year(as.Date(Referral_Date)), 3, 4)) # this creates year as an abbreviation (i.e. "24" instead of "2024")
    
    # concatenating the month and year variable we made, to use as our final grouping variable
    # the formatting creates "%b-%y", essentially "Jan-25"
    input_data <- input_data %>% mutate(Month_Year = paste0(Month_piece,"-",Year_piece)) #paste will add a space between things you merge together, paste0 will not add spaces
    
    ############################################################################
    
    if (MDSS_Assignment_Crosswalk == "None"){
      
      input_data <- input_data %>% mutate(MDSS_Assignment = "Overall")
      
    } else {
      # using our crosswalk to assign each case
      # to a defined "team"
      input_data <- input_data %>% mutate(MDSS_Assignment = case_when(toupper(trimws(INV_Last_Name)) %in% toupper(trimws(MDSS_Assignment_Crosswalk$Epi_Team)) ~ "Epi Team", 
                                                                  !toupper(trimws(INV_Last_Name)) %in% toupper(trimws(MDSS_Assignment_Crosswalk$Not_Nursing_Team)) ~ "Nursing", 
                                                                  T ~ "Other"))
      
    
      
      
      
      rm(MDSS_Assignment_Crosswalk) # for clarity
      
      
      # and then we'll add the "overall" set, this will also double the case
      # rows, as each case will get assigned to a "team" category and to the "overall" 
      # category
      input_data2 <- input_data %>% mutate(MDSS_Assignment = "Overall")
      input_data <- rbind(input_data, input_data2)
      rm(input_data2)
    }
    
    ############################################################################
    
    # Data prep to make block 1
    
    # make a counting (numeric) variable for indicating whether a case row was 
    # treated or not. If the patient was treated ("Y" or "YES") then the column is
    # assigned value = 1. If any other value is in 'Has_pt_been_treated' then
    # the column is assigned value = 0
    input_data <- input_data %>% mutate(Treated_Status_Numeric = case_when(toupper(trimws(Has_pt_been_treated)) == "Y" ~ 1,
                                                                       toupper(trimws(Has_pt_been_treated)) == "YES" ~ 1,
                                                                       T ~ 0))
    # some accommodation was made here - it forces the column to uppercase and trims
    # all leading and lagging whitespace before checking the value, in case there
    # are data entry variations.
    
    ############################################################################
    
    # BLOCK 1
    
    # calculate numerator and denominator values
    # From the data entered in, group it by month/year and "team" assignment, then
    # calculate the total number of cases received during this time (by counting 
    # the unique number of InvestigationIDs)
    # and calculate the total number of cases that are treated (by summing the numeric
    # version of Treatment status we created above)
    block_one <- input_data %>% group_by(Month_Year, MDSS_Assignment) %>%
      summarise(Total_cases_received = length(unique(InvestigationID)),
                Total_cases_treated_count = sum(Treated_Status_Numeric))
    # this leaves us with a data frame with four columns: Month_Year, MDSS_Assignment, 
    # Total_cases_received, and Total_cases_treated_count. 
    # There will be one unique row for every combination of Month_Year and MDSS_Assignment
    
    # calculate the percent column
    # adding one column that contains the percentage of total cases received that are
    # treated. the column is calculated as the total number of cases that were treated
    # divided by the total number of cases that were received. then we multiply it 
    # by 100 (for percentage) and we're rounding any decimals the nearest integer.
    block_one <- block_one %>%
      mutate(Total_cases_treated_perc = round((Total_cases_treated_count / Total_cases_received)*100, 0))
    # this leaves us with a data frame with five columns: Month_Year, MDSS_Assignment, 
    # Total_cases_received, Total_cases_treated_count, and Total_cases_treated_perc. 
    # There will be one unique row for every combination of Month_Year and MDSS_Assignment
    
    ############################################################################
    
    # Data prep to make block 2
    
    # filter down our cases to only include cases that have an Investigation Status
    # of Completed 
    input_data_2 <- filter(input_data, trimws(Investigation_Status) == "Completed")
    # Note: In this current state, if there are entries like "COMPLETED" or
    # "Completed-Follow-up" then those would NOT be counted.
    
    # Making some numeric representations of the variables
    input_data_2 <- input_data_2 %>% mutate(Information_Source_Filled = case_when(trimws(Information_Source) != "" ~ 1, 
                                                                              !is.na(Information_Source) ~ 1,
                                                                              T ~ 0),
                                        # above: rows of Information_Source_Filled are given a value of 1 if Information_Source
                                        # is not blank (""). They are also given a value of 1 if Information_Source is not missing (NA)
                                        # otherwise, it's given a value of 0 (so essentially, we're trying to count all instances where
                                        # this column has been filled in with information)
                                        Female_closed = case_when(trimws(Sex_at_Birth) == "Female" ~ 1,
                                                                  T ~ 0),
                                        # above: rows of Female_closed are given a value of 1 if Sex_at_Birth is equal to 
                                        # "Female", otherwise it's given a value of 0. (we're counting closed cases - because of the
                                        # initial filter on this data frame - that are marked female)
                                        # Note: In this current state, instances of "F" or "FEMALE" would not be counted.
                                        Female_closed_pregnant_yn = case_when(Female_closed == 1 & Is_the_patient_pregnant %in% c(1,2) ~ 1, 
                                                                              T ~ 0))
                                        # above: rows of Female_closed_pregnant_yn are given a value of 1 if the row also has 
                                        # a value of 1 in Female closed (so the row is female) and if Is_the_patient_pregnant
                                        # has a 1 or 2 in it (essentially, if the individual case row has information about 
                                        # the pregnancy status of the case). otherwise, it's given a value of 0.
    
    
    ############################################################################
    
    # BLOCK 2
    
    # calculate numerator and denominator values
    # From the data entered in, group it by month/year and "team" assignment, then 
    block_two <- input_data_2 %>% group_by(Month_Year, MDSS_Assignment) %>%
      summarise(Number_Cases_closed = length(unique(InvestigationID)),
                # above: count the number of cases (the number of unique InvestigationID
                # entries) that were closed (since input_data_2 only contains closed cases)
                Number_closed_treated = sum(Treated_Status_Numeric),
                # above: count the number of treated cases (the sum of our numeric 
                # treated column made back in the block 1 data prep section) that 
                # were closed (since input_data_2 only contains closed cases)
                Num_closed_facility = sum(Information_Source_Filled),
                # above: count the number of cases that have their information source 
                # column filled in (the sum of our numeric Information source filled 
                # column we made above) that are closed (since input_data_2 only contains closed cases)
                Num_closed_female = sum(Female_closed),
                # above: count the number of closed cases (since input_data_2 only contains closed cases)
                # that are recorded as female (the sum of the Female_closed column
                # we made above)
                Num_female_pregnant_status = sum(Female_closed_pregnant_yn))
                # above: count the number of female cases that have a known pregnancy 
                # status, by summing the Female_closed_pregnant_yn column we 
                # made above.
    
    # this leaves us with a data frame with seven columns: Month_Year, MDSS_Assignment, 
    # Number_Cases_closed, Number_closed_treated, Num_closed_facility, Num_closed_female, 
    # and Num_female_pregnant_status. 
    # There will be one unique row for every combination of Month_Year and MDSS_Assignment
    
    
    # calculate the percent columns
    # adding on three additional columns. all percent columns are multiplied by 
    # 100 and rounded to the nearest integer
    block_two <- block_two %>%
         mutate(Perc_closed_treated = round((Number_closed_treated / Number_Cases_closed)*100, 0),
                # the percent of closed cases that were treated is the number of cases closed and treated
                # divided by the number of cases closed
                Perc_closed_facility = round((Num_closed_facility / Number_Cases_closed)*100, 0),
                # the percent of closed cases that have a facility entry is the number of closed 
                # cases that have facility information filled in divided by the total number of cases 
                # that were closed
                Perc_female_pregnant_status = round((Num_female_pregnant_status / Num_closed_female)*100, 0))
                # the percent of closed female cases that have a known pregnancy status is the number 
                # of closed female cases that have a known pregnancy status divided by the number of 
                # closed cases that were identified as female 
    
    # this leaves us with a data frame with ten columns: Month_Year, MDSS_Assignment, 
    # Number_Cases_closed, Number_closed_treated, Num_closed_facility, Num_closed_female, 
    # Num_female_pregnant_status, Perc_closed_treated, Perc_closed_facility, 
    # and Perc_female_pregnant_status
    # There will be one unique row for every combination of Month_Year and MDSS_Assignment
    
    #creating a summary of all cases with case status 'Unknown'
    block_three <- input_data %>%
      mutate(Case_Status = toupper(trimws(Case_Status))) %>% 
      group_by(Month_Year, MDSS_Assignment) %>%
      summarise(cases_with_unknown_status = length(unique(InvestigationID[Case_Status == "UNKNOWN"])))
    
    # at this point we have three different blocks of data that share two columns
    # that we want to combine into one set of data.
    # so we will merge block_one and block_two together by those matching columns
    compiled_block <- merge(block_one, block_two, by = c("MDSS_Assignment", "Month_Year"))
    
    #then we will merge on block_three by those matching columns
    compiled_block <- merge(compiled_block, block_three, by = c("MDSS_Assignment", "Month_Year"))
    rm(block_one)
    rm(block_two)
    rm(input_data)
    rm(input_data_2)
    
    # this leaves us with a data frame with thirteen columns: Month_Year, MDSS_Assignment,
    # Total_cases_received, Total_cases_treated_count, Total_cases_treated_perc,
    # Number_Cases_closed, Number_closed_treated, Num_closed_facility, Num_closed_female, 
    # Num_female_pregnant_status, Perc_closed_treated, Perc_closed_facility, 
    # and Perc_female_pregnant_status
    # There will be one unique row for every combination of Month_Year and MDSS_Assignment
    
    
    # after combining blocks 1 and 2, we need to calculate one last percent column: 
    # percent cases closed based on Number_Cases_closed / Total_cases_received
    compiled_block <- compiled_block %>% mutate(Perc_cases_closed = round((Number_Cases_closed / Total_cases_received)*100, 0))
    
    # we'll return the final 14 column data frame as the output of this function
    return(compiled_block)

}







