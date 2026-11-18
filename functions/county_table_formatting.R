# County table formatting
# Stephanie Iorga, edited by Dallas Rohraff
# 03/03/2025

#Assumptions:
# 1) input is the output from the county_table.R function

################################################################################

### this function can be run after the create_county_dataset() function from 
### county_table.R, as it formats that data into a presentation table

### function inputs = 
### 1) the data frame output from create_county_dataset(): 
### contents: pt_county, Total_cases_YTD, Total_cases_month,  
### YTD_monthly_average, prev_year_monthly_case_average, recent_month, recent_year
### There will be one unique row for every county
### 2) a string value corresponding to the disease of the data you're inputting
### (i.e. "Chlamydia")

### function outputs = gt object


# Create the county gt table
create_county_table <- function(county_data, disease){
  
  #county_data <- mdss_out
  
  # pull our month and year information out of our input data, for 
  # use in table formatting
  rec_month <- unique(county_data$recent_month)
  rec_year <- unique(county_data$recent_year)
  # then remove those columns 
  county_data_set <- county_data %>% select(-recent_month, -recent_year)
  
  county_table <- county_data_set %>% 
    gt() %>% # turn to gt object
    tab_header(title = paste0(str_to_title(rec_month), " ", str_to_title(disease), " County Data")) %>%
    # generate a title
    cols_label(
      pt_county = "County",
      Total_cases_YTD = "Total Cases YTD",
      Total_cases_month = "Total Cases this Month",
      YTD_monthly_average = "YTD Monthly Case Average",
      prev_year_monthly_case_average = paste0(rec_year - 1," Monthly Case Average")
    ) %>%
    # re-label all columns to proper/aesthetic names
    tab_options(table.font.size = px(12), 
                heading.align = "center")
    # assign font size and heading alignment
  
  return(county_table) 
  
}

#CT_zip_table <- create_zip_table(STI_zip_data, "Chlamydia",recent_month_name, recent_year)
# GN_zip_table <- create_zip_table(STI_zip_data, "Gonorrhea",recent_month_name, recent_year)


