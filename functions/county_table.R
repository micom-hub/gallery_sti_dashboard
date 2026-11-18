# County Table Data 
# Stephanie Iorga, edited by Dallas Rohraff
# 11/16/2026

# Assumptions:
# Dataset is of the disease we care about
# County based on column "pt_county" in disease dataset
# Each case is identified individually with a unique ID (Investigation_ID)

################################################################################

### This function needs to be run first, prior to a formatting function
### as it creates the variables necessary for visualization

### Function Inputs = 
### 1) A dataframe of mock MDSS data. It must contain the following variables: 
### InvestigationID, Referral_Date, pt_county
### 2) A dataframe of counties the user wants to include / is interested in

### Function Outputs = dataframe
### Contents: pt_county, Total_cases_YTD, Total_cases_month,  
### YTD_monthly_average, prev_year_monthly_case_average, recent_month, recent_year
### There will be one unique row for every county

create_county_dataset <- function(mdss_in, county_codes){

    mdss_in <- disease1_data
    county_codes <- county_in
  
    mdss_in_set <- mdss_in %>% 
      mutate(Referral_Date = as.Date(Referral_Date, format = "%m/%d/%Y"))
    # format referral date as R date object. 
    
    # find for most recent year of data
    recent_year <- mdss_in_set %>% 
      filter(!is.na(Referral_Date)) %>% # remove any rows with no Referral_Date entry
      mutate(Year = year(as.Date(Referral_Date))) %>%
      # pull the year from all Referral Dates
      summarise(recent_year = max(Year, na.rm = TRUE)) %>% 
      # get the max year from these remaining referral dates
      pull(recent_year)
      # grabs just the recent_year column, which is a single value (the max year 
      # of all the dataframe rows)
    
    year_before <- as.numeric(recent_year) - 1

    # filter to most recent year's data
    county_recent_year <- filter(mdss_in_set, year(Referral_Date) == recent_year) 
    
    # need this info in order to filter out the most recent month's data
    recent_month <- max(county_recent_year$Referral_Date, na.rm = TRUE) %>% month()
    # this gets the most recent month out of this current year's data
    recent_month_name <- month(recent_month, label = TRUE, abbr = FALSE) # this just gets us the name of that month
    
    # Calculate county specific summary statistics 
    county_summary_table <- county_recent_year %>% 
      mutate(month = month(Referral_Date, label = TRUE, abbr = FALSE)) %>% 
      # add a month column
      group_by(pt_county) %>% # group by patient county 
      summarise( 
        Total_cases_YTD = n_distinct(InvestigationID), 
        #counts the total number of unique case IDs
        Total_cases_month = n_distinct(InvestigationID[month == recent_month_name]), 
        #number of unique cases in most recent month
        YTD_monthly_average = Total_cases_YTD / (month(Referral_Date) %>% unique() %>% length()) 
        #divide total cases by number of months with data so far
        ) %>%
      ungroup() %>% 
      mutate(pt_county = as.character(pt_county))
    
    ### if a disease entry has an unknown county value, it will show
    # up in county_summary_table as "NA" - need to mark that appropriately
    county_summary_table$pt_county[is.na(county_summary_table$pt_county)] <- "Missing County"
    
    ######### also need a single column summarizing the previous year, 
    ######### so we need to pull that data out
    county_prev_year <- filter(mdss_in_set, year(Referral_Date) == year_before)
    
    # if we had that previous year data available, make that extra column
    if (nrow(county_prev_year) > 1){
      
      county_summary_table2 <- county_prev_year %>% 
        group_by(pt_county) %>% # group by patient county 
        summarise( 
          prev_year_monthly_case_average = n_distinct(InvestigationID)/12 
          #counts the total number of unique case IDs, divides by 12
        ) %>%
        ungroup() %>% 
        mutate(pt_county = as.character(pt_county))
      
      ### if a disease entry has an unknown counyt value, it will show
      # up in county_summary_table2 as "NA" - need to mark that appropriately
      county_summary_table2$pt_county[is.na(county_summary_table2$pt_county)] <- "Missing County"
      
      county_summary_table <- merge(county_summary_table, county_summary_table2, by = c("pt_county"), all = TRUE)
      
    } else {
      
      county_summary_table$prev_year_monthly_case_average <- "Data Unavailable"
      
    }
    
    # calculate the Overall summary statistics 
    overall_row_data <- county_recent_year %>% 
      mutate(month = month(Referral_Date, label = TRUE, abbr = FALSE), 
             pt_county = "Overall") %>% 
      group_by(pt_county) %>%
      # add a month column and overall county
      summarise( 
        Total_cases_YTD = n_distinct(InvestigationID), 
        #counts the total number of unique case IDs
        Total_cases_month = n_distinct(InvestigationID[month == recent_month_name]), 
        #number of unique cases in most recent month
        YTD_monthly_average = Total_cases_YTD / (month(Referral_Date) %>% unique() %>% length()) 
        #divide total cases by number of months with data so far
      ) %>%
      ungroup() %>% 
      mutate(pt_county = as.character(pt_county))

    # if we had that previous year data available, make that extra column
    if (nrow(county_prev_year) > 1){
      
      overall_row_data2 <- county_prev_year %>% 
        mutate(pt_county = "Overall") %>% 
        group_by(pt_county) %>% 
        # add overall county column
        summarise( 
          prev_year_monthly_case_average = n_distinct(InvestigationID)/12 
          #counts the total number of unique case IDs, divides by 12
        ) %>%
        ungroup() %>% 
        mutate(pt_county = as.character(pt_county))
      
      overall_row_data <- merge(overall_row_data, overall_row_data2, by = c("pt_county"), all = TRUE)
      
    } else {
      
      overall_row_data$prev_year_monthly_case_average <- "Data Unavailable"
      
    }
    
    # Combine overall row with the summary table 
    mdss_out <- bind_rows(overall_row_data, county_summary_table) 
    mdss_out <- merge(mdss_out, county_codes, by.x = c("pt_county"), by.y = c("county_names"), all = TRUE)
    
    mdss_out$prev_year_monthly_case_average[is.na(mdss_out$prev_year_monthly_case_average)] <- ifelse(any(as.character(mdss_out$prev_year_monthly_case_average) %in% c("Data Unavailable")), "Data Unavailable", "0")
    # the above logic looks at the prev_year_monthly_case_average column
    # and checks if there are any NAs in it, after we bind with our 
    # county list. We want rows for every county of interest, even if 
    # there were not cases for that county recently/ever. However, we want to 
    # fill that data conditionally - if the previous years data was not available, 
    # then we want to continue to fill that column with unavailable. otherwise, if the
    # previous year data was available, there just wasn't a case in that county
    # last year, then we want to fill it with 0
    
    # some final formatting
    mdss_out[is.na(mdss_out)] <- 0 # fill NAs with 0
    mdss_out <- mdss_out %>% mutate(YTD_monthly_average = round(YTD_monthly_average, 1), 
                                    prev_year_monthly_case_average = case_when(!is.na(as.numeric(prev_year_monthly_case_average)) ~ as.character(round(as.numeric(prev_year_monthly_case_average), 0)), 
                                                                               T ~ as.character(prev_year_monthly_case_average)))
    
    mdss_out <- mdss_out %>% mutate(recent_month = recent_month_name, 
                                    recent_year = recent_year)
    # adding the month and year used for filtering/reference as columns
    # so we can reference that data later
    
    
    ############################
    # addition to sort the table 
    # table is sorted in descending order by the sum of each metric in the row
    
    total_storage <- c()
    
    for (i in seq(1:nrow(mdss_out))){ #for every row in our county table
      
      row_total <- sum(mdss_out[i, 2:4]) # sum the total of columns 2-4 
      # (Total Cases YTD	Total Cases this Month	YTD Monthly Case Average)
      total_storage <- c(total_storage, row_total)
      
    }
    
    mdss_out$total <- total_storage #make our storage vector a new column
    
    mdss_out <- mdss_out %>% arrange(desc(total)) %>% select(-total)
    
    # new addition to put Missing County section last
    # identify row number with missing county info
    row_of_missing <- which(grepl("Missing County", mdss_out[, 1]))
    # pull that row out separate
    pull_row <- mdss_out[row_of_missing, ]
    # remove the row from the main set
    mdss_out <- filter(mdss_out, pt_county != "Missing County")
    # put the missing data row back in, at the bottom
    mdss_out <- rbind(mdss_out, pull_row)
    
    # sort the table by that total, then remove the column since we don't want it 
    # in our display
    
    return(mdss_out)

}

