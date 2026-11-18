# STI Graph data
# Stephanie Iorga; jules edits
# 03/05/2025

# Assumptions:
# 1. dataset is of the disease we care about
# 2. Each case is identified individually with a unique ID (Investigation_ID)
# 3. We are counting all cases for this table
# 4. Age categories (AgeCat) are outlined in the table4vlookup tab in shared the excel file

################################################################################

### this function needs to be run first, prior to a formatting function
### as it creates the variables necessary for visualization

### function inputs = 
### 1) a dataframe of MDSS data. it must contain: InvestigationID, Referral_Date, 
### pt_zip, Age, Age_Units
### 2) a numeric value indicating how many months of data to include

### function outputs = dataframe
### contents: InvestigationID, Referral_Date, Referral_Month, pt_zip, Age, 
### Age_units, AgeCat
### There will be one unique row for every combination of those variables

#age_brackets <- c(0, 10, 20, 30, 40, 50, 59, 200)

create_graph_data <- function(in_data, max_months_to_graph = 12, age_brackets){

    #in_data <- disease1_data
    #max_months_to_graph <- 13
  
    in_age_data <- in_data %>%
      mutate(Referral_Date = as.Date(Referral_Date, format = "%m/%d/%Y")) %>%
      select(InvestigationID, Referral_Date, pt_zip, Age, Age_Units) %>% 
      # select a subset of columns
      mutate(
        Age = case_when(toupper(trimws(Age_Units)) == "DAYS" ~ as.numeric(Age)/365,
                        toupper(trimws(Age_Units)) == "WEEKS" ~ as.numeric(Age)/52,
                        toupper(trimws(Age_Units)) == "MONTHS" ~ as.numeric(Age)/12,
                        T ~ as.numeric(Age)),
        # forcing age into numeric value
        Referral_Month = paste0(month(Referral_Date, label = TRUE, abbr = FALSE), " ",
                                year(Referral_Date)),
        # create a concatenated variable with the full month name (i.e. January) and  
        # four digit year (YYYY, i.e. 2025) of each row's Referral Date value
        AgeCat2 = cut(Age, age_brackets, labels = FALSE)
        # create a binned age category variable
      )
    ### also, consider implementing a system where someone can enter their own age breaks
    
    most_recent_date <- max(in_age_data$Referral_Date, na.rm = TRUE) #get most recent date
    # change it to the first of the month
    most_recent_date <- as_date(paste0(substr(most_recent_date, 1, 8), "01"))
    
    #######
    # assign group labels
    full_labels <- c()
    
    for (each_group in age_brackets){
      
      if (each_group == 0){
        x <- "Skip, this is our starting point"
        prev <- each_group
      } else if (each_group == 200){
        
        label1 <- paste0(prev + 1, "+ years")
        prev <- each_group
        full_labels <- c(full_labels, label1)
        
      } else {
        
        if (prev == 0){
            label1 <- paste0(prev, "-", each_group, " years")
        } else {
            label1 <- paste0(prev + 1, "-", each_group, " years")
        }
        
        prev <- each_group
        full_labels <- c(full_labels, label1)
        
      }
      
    }
    
    label_data_frame <- as.data.frame(full_labels)
    label_data_frame$num_group <- 1:nrow(label_data_frame) 
    colnames(label_data_frame) <- c("AgeCat", "AgeCat2")
    
    #calculate the earliest month-year to keep in the data set and keep all months from then to graph
    #set max_months_to_graph to the total number of bars you want shown in the STI graph
    #max_months_to_graph = 12 to show a whole year's worth of cases, for example: 'February 2024' to 'February 2025' 
    in_age_data <- in_age_data %>% 
                          filter(Referral_Date >= (most_recent_date %m-% months(max_months_to_graph)))%>%
                          select(InvestigationID, Referral_Date, 
                                Referral_Month, pt_zip, Age, Age_Units, AgeCat2) %>% 
                          distinct()
    # select the columns we're interested in, in the order we care about
    # and keep only the unique rows
    
    in_age_data <- merge(in_age_data, label_data_frame, by = c("AgeCat2"), all = TRUE)
    
    # makes double sure all categories show up in the legend
    in_age_data$AgeCat <- factor(in_age_data$AgeCat, levels = unique(label_data_frame$AgeCat))
    
    return(in_age_data)

}

