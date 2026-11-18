# Data set-up to create maps of STI cases by County
# Stephanie Iorga, edited by Dallas Rohraff
# 03/14/2025

# Assumptions:
# dataset is of the disease we care about
# County based on column "pt_county" in excel dataset
# Each case is identified individually with a unique ID (Investigation_ID)
# we need all month data, as we're going to set this up to work with RShiny 
# controls in our report

################################################################################

# inputs = data frame of mdss data for one disease, dataframe of county

# outputs = dataframe
# columns = pt_county, month_year, Total_cases_month, most_recent_month_year
# there will be multiple county per month_year listing

create_map_dataset <- function(mdss_in, county_codes) {
  
  # mdss_in <- disease1_data
  # county_codes <- county_in
  
  mdss_in_set <- mdss_in %>% 
    mutate(Referral_Date = as.Date(Referral_Date, format = "%m/%d/%Y"))
  # format referral date as R date object. 
  
  # keep all months of data
  county_recent_year <- mdss_in_set %>%
    mutate(month_year = format(as.Date(Referral_Date), "%B %Y")) 
  
  # Calculate county specific summary statistics 
  county_summary_table <- county_recent_year %>% 
        group_by(pt_county, month_year) %>% # group by all variables we want to keep in
    summarise( 
      Total_cases_month = n_distinct(InvestigationID), 
      #number of unique cases in most recent month
    ) %>%
    mutate(pt_county = as.character(pt_county))
  
  ### if a disease entry has an unknown county value, it will show
  # up in county_summary_table as "NA" - need to mark that appropriately
  county_summary_table$pt_county[is.na(county_summary_table$pt_county)] <- "Missing County"
  
  ### need to make sure all the counties of interest show up in the dataset 
  ### FOR EACH MONTH/YEAR
  all_county_date_data <- data.frame() # set up storage
  for (each_month_year in unique(county_summary_table$month_year)){
    county_add <- county_codes %>% mutate(month_year = each_month_year) # add a column for the month/year combo
    county_add <- filter(county_add, county_codes != "Overall") # have to remove this, not relevant
    # only want our countiesof interest, plus missing
    all_county_date_data <- rbind(all_county_date_data, county_add) # add to storage
  }
  # so now we have a full set of all counties and all dates
  
  all_out <- merge(county_summary_table, all_county_date_data, by.x = c("pt_county", "month_year"), by.y = c("county_names", "month_year"), all = TRUE)
  # merge our full set of all dates/counties onto our actual case data
  # that way, we add in all date/counties combinations that did not have cases
  
  # and we can make those zeros, for mapping
  all_out$Total_cases_month[is.na(all_out$Total_cases_month)] <- 0
  
  
  all_out <- all_out %>%
    arrange(desc(zoo::as.yearmon(month_year, format = "%B %Y"))) %>%
    mutate(most_recent_month_year = format(max(zoo::as.yearmon(month_year, format = "%B %Y")), "%B %Y"))
  
  # identify most recent month/year combination, for ease of use in main report
  # where we want the default view to be the most recent data
  #all_out$most_recent_month_year <- max(all_out$month_year)
  #all_out$most_recent_month_year <- all_out[1,2]
  
  
  return(all_out)
}









