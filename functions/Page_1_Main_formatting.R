#internal dashboard formatting
#Stephanie Iorga
#02/26/2025

# library(tidyverse)
# library(zoo)
# library(gt)

#Assumptions:
# 1) input is the compiled_block from Page_1_data.R

################################################################################

### this function can be run after the create_dataset() function from 
### Page_1_data.R, as it formats that data into a presentation table

### function inputs = dataframe, ideally the output from the function in 
### Page_1_data.R; also, a numeric value corresponding to how many months of data 
### you'd like to include in the table. defaults to 2. 
### also, a string value corresponding to the disease of the data you're inputting
### (i.e. "Chlamydia")

### function outputs = gt() output

main_table_page1 <- function(compiled_block, table_length = 2, disease){

    #compiled_block <- compiled_disease1_data
    #table_length <- 2
    #disease <- "Chlamydia"
    
    # select a subset of columns in the order we want them displayed
    internal_dash <- as.data.frame(compiled_block) %>% select(Month_Year, MDSS_Assignment, Total_cases_received, 
                                                              cases_with_unknown_status,
                                                              Total_cases_treated_count, Total_cases_treated_perc, 
                                                              Number_closed_treated, Perc_closed_treated, Perc_closed_facility,
                                                              Perc_female_pregnant_status, Perc_cases_closed)
    
    #create gt table for main internal dashboard
    
    #first identify the months to be plotted based on table_length
    table_length_months <- internal_dash %>%
      arrange(desc(zoo::as.yearmon(Month_Year, format = "%b-%y"))) %>% 
      distinct(Month_Year)%>%
      slice_head(n = table_length)
    
    #use data from the most recent number of months (determined by table_length)
    main_data_for_tables <- internal_dash %>%
      arrange(desc(zoo::as.yearmon(Month_Year, format = "%b-%y"))) %>% 
      filter(Month_Year %in% table_length_months$Month_Year)
      # arrange the rows in descending order by month/year time (newest will be first)
      #slice_head(n = table_length*length(unique(internal_dash$MDSS_Assignment)))   
      # only select the first table_length number of rows (months), but have to 
      # account for the rows for each of the MDSS_Assignment designations

    
    #build gt table
    internal_dashboard_table <- main_data_for_tables %>% # send our data frame
      gt(groupname_col = "Month_Year") %>% # into gt
      # and this pulls the Month_Year section out to cover all the variables
      tab_header(title = paste0(str_to_title(disease), " Internal Dashboard")) %>%
      # then add a title. This will convert the disease entry to capitalize the first 
      # letter of every word entered for this variable in the function. so "hepatitis" 
      # would be converted to "Hepatitis" and "chicken pox" would be converted to 
      # "Chicken Pox"
      tab_spanner(label = "# of Total Cases Treated (%)", 
                  columns = c(Total_cases_treated_count, Total_cases_treated_perc)) %>%
      tab_spanner(label = "# of Closed Cases Treated (%)", 
                  columns = c(Number_closed_treated, Perc_closed_treated)) %>%
      # above: creates a column label that spans the top of the listed columns
      fmt_percent(
        columns = c(Total_cases_treated_perc, Perc_closed_treated, Perc_closed_facility, 
                    Perc_female_pregnant_status, Perc_cases_closed),
        decimals = 0,
        scale_values = FALSE
      ) %>%
      # format our percent columns with a "%" sign
      cols_label(
        Month_Year = "Month & Year",
        MDSS_Assignment = "Assignment in MDSS",
        cases_with_unknown_status = "# of Cases with 'Unknown' Case Status",
        Total_cases_received = "Total # of Cases Received",
        Total_cases_treated_count = "Count", 
        Total_cases_treated_perc = "Percent",
        Number_closed_treated = "Count", 
        Perc_closed_treated = "Percent", 
        Perc_closed_facility = html("% Of Closed Cases with Facility<br>Type Selected In Detail Form"),
        Perc_female_pregnant_status = html("% Of Closed Female Cases<br>with Pregnancy Status (Y/N)"),
        Perc_cases_closed = "% Of Cases Closed"
      ) %>%
      # above: applies formatted column names. in instances where html() is used
      # the text is interpreted as HTML, so that formatting will be recognized
      # used with <br> here, which adds a line break to split some of our column
      # names into two lines for a better visual fit
      fmt_missing(columns = "Perc_female_pregnant_status", missing_text = "N/A")%>%
      tab_options(table.font.size = px(12), 
                  heading.align = "center")
      
    ###### this section highlights each of the month/year sections with yellow
    values <- unique(main_data_for_tables$Month_Year)
    colours <- rep("#FFF2C2", length(values))
    
    for (i in seq_along(values)) {
      internal_dashboard_table <- internal_dashboard_table %>%
        tab_style(cell_fill(colours[i]), cells_row_groups(i))
    }
    ######
    
    return(internal_dashboard_table)
}

#internal_dashboard_table




  
  
  
  
  
  
  
  
  
