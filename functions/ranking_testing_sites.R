#ranking testing sites 
#Stephanie Iorga
#2025-03-19

# looking at ranking the identification source information

################################################################################

# input = dataframe of mdss data, must have columns = Referral_Date, Outbreak_Name, 
# InvestigationID; also, takes in a numeric value to determine how many months
# of data to include

# output = returns a list of two dataframes
# the first contains a ranking of just the main identification sources, the 
# second contains a ranking of the overall identification sources

testing_site_rank <- function(site_data, table_length = 2, rank_level){
  
  #site_data <- disease1_data
  #table_length <- 3
  #rank_level <- "Main"
  #rank_level <- "Specific"
  
  site_data <- site_data %>% mutate(Referral_Date = as.Date(Referral_Date, format = "%m/%d/%Y"))
  # transform Referral Date to Date object
  
  site_data <- site_data %>%
    mutate(Referral_Month = paste0(month(Referral_Date, label = TRUE, abbr = FALSE), " ",
                                   year(Referral_Date)))
  # create formatted date, as "{month name} {year}", aka "January 2025"
  
  site_data <- site_data %>%
    arrange(desc(zoo::as.yearmon(Referral_Month, format = "%B %Y")))
  # arrange our data by referral month, descending (so most recent will be 
  # listed first)
  
  month_set_to_keep <- unique(site_data$Referral_Month)[1:table_length]
  # will keep the most recent "table length" of month/years
  # unique keeps only the distinct refferal month options, as a vector. we then 
  # use [] square brackets to "slice" the vector and keep the number of ones 
  # determined by the table length variable
  
  # filter down to only those selected months
  site_data <- filter(site_data, Referral_Month %in% month_set_to_keep)
  
  
  location_data <- site_data %>%
    mutate(Outbreak_Name = str_trim(Outbreak_Name)) %>% # removes whitespace from start and end of string
    mutate(Outbreak_Name = ifelse(Outbreak_Name == "", "UNKNOWN", Outbreak_Name)) 
  # if outbreak name was blank, fill it with "UNKNOWN"
  
  location_data <- location_data %>%
    mutate(main_location = trimws(sapply(str_split(Outbreak_Name, "[- ]"), `[`, 1)))
  
  
    #filter(main_location != "<15")
  # splitting the Outbreak_Name variable on the "-" symbol, and keeps the first 
  # item in the split
  
  
  if (rank_level == "Main"){
    
    # set our "grouping variable" as the main_location
    location_data$group_var <- location_data$main_location
    
  } else {
    
    # set our "grouping variable" as the specific location
    location_data$group_var <- location_data$Outbreak_Name
  }
  
  
  #rank testing locations from most cases to least
  main_location_ranking <- location_data %>%
    group_by(Referral_Month, group_var) %>% # group by Referral_Month and main location
    summarise(Total_cases = length(unique(InvestigationID)), # count the total number of individuals per combination
              Treated_cases = sum(Has_pt_been_treated == "Yes", na.rm = TRUE), #sum total cases actually treated out of total
              Percent_treated = round((Treated_cases / Total_cases)*100, 0)) %>% #calculate proportion of cases treated out of total for that location
    mutate(Percent_treated = paste0(Percent_treated, "%"))


  # arrange our data in descending order by month
  main_location_ranking <- main_location_ranking %>%
    arrange(desc(zoo::as.yearmon(Referral_Month, format = "%B %Y")))
  
  # turn our referral month into a factor data type, based on that descending order
  main_location_ranking$Referral_Month <- factor(main_location_ranking$Referral_Month, levels = unique(main_location_ranking$Referral_Month))
  
  main_location_ranking <- main_location_ranking %>% arrange(desc(Total_cases)) #rank from most to least treated (by percent)
  
  main_location_ranking <- main_location_ranking %>%
    arrange(desc(zoo::as.yearmon(Referral_Month, format = "%B %Y"))) #rank from most recent month
  
  # #cast our data from long into wide, so each column will be a month
  #main_location_ranking <- reshape2::dcast(main_location_ranking, group_var ~ Referral_Month, value.var = c("Total_cases"))
  #main_location_ranking[is.na(main_location_ranking)] <- 0
  # #fill any missing month/location combinations with 0
  
  ### then arrange our rows in descending order by sum of cases per testing
  # location for all months shown. 
  
  
  # total_storage <- c() #create storage vector
  # 
  # for (i in seq(1:nrow(main_location_ranking))){ #for every row in our table
  #   
  # row_total <- sum(main_location_ranking[i, 2:(table_length+1)]) # take the 
  # #sum of the cases in every month displayed
  # total_storage <- c(total_storage, row_total) # put it in our storage vector
  #   
  # }
  #                                       
  # main_location_ranking$total <- total_storage # put that storage vector into a 
  # #column in our data set
  # 
  # main_location_ranking <- main_location_ranking %>% arrange(desc(total)) %>% select(-total)
  # #sort our dataset by that total, then remove the total since we don't want it in our display
  
  return(main_location_ranking) # returning both data frames
  
}














