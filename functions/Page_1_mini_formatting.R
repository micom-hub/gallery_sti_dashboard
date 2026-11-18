#mini tables formatting
#Stephanie Iorga
#02/26/2025

#library(tidyverse)
#library(zoo)
#library(gt)
#library(reshape2)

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

mini_table_page1 <- function(compiled_block, table_width = 2, disease){

    #compiled_block <- compiled_disease1_data
    #table_width <- 2
    #disease <- "Chlamydia"
    
    # select the variables we want in this table
    mini_dash <- as.data.frame(compiled_block) %>% select(Month_Year, MDSS_Assignment, Num_closed_facility, Num_closed_female, 
                                                             Num_female_pregnant_status, Number_Cases_closed)
    
    
    
    mini_table_length_months <- mini_dash %>%
      arrange(desc(zoo::as.yearmon(Month_Year, format = "%b-%y"))) %>% 
      distinct(Month_Year)%>%
      slice_head(n = table_width)
    
    #use data from the most recent number of months (determined by table_length)
    mini_data_for_tables <- mini_dash %>%
      arrange(desc(zoo::as.yearmon(Month_Year, format = "%b-%y"))) %>% 
      filter(Month_Year %in% mini_table_length_months$Month_Year)
    
    
    compiled_block_melt <- reshape2::melt(mini_data_for_tables, id.vars = c("Month_Year", "MDSS_Assignment")) %>% 
      arrange(desc(zoo::as.yearmon(Month_Year, format = "%b-%y")))
    # melt the data to long form, and sort it by Month_Year, so the newest data is first
    
    # cut down to the number of months we want to keep, based on table_width input
    #compiled_block_melt <- compiled_block_melt[c(1:(table_width*length(unique(compiled_block_melt$variable))*length(unique(compiled_block_melt$MDSS_Assignment)))), ]
      
    # and we need to make sure the data stays in this order when we flip it back to 
    # long form, with columns for each Month_Year
    # it might do it without this, but making it a factor first, so it holds its order
    compiled_block_melt$Month_Year <- factor(compiled_block_melt$Month_Year, levels = rev(unique(compiled_block_melt$Month_Year)))
    
    compiled_block_wide <- reshape2::dcast(compiled_block_melt, MDSS_Assignment + variable ~ Month_Year, value.var = c("value"))
    # this flips our data back to a wide format, with columns for MDSS_Assignment, 
    # variable (holding all our different calcs), and then columns for each month
    
    # use data from the indicated number of months
    #mini_dash_for_tables <- compiled_block_wide[, c(1:(table_width + 2))]
    # essentially, we're just picking the number of columns we want, since each
    # column is a month/year
    
    mini_dash_for_tables <- compiled_block_wide %>% 
      mutate(variable = case_when(variable == "Num_closed_facility" ~ paste("Total # Of Closed", str_to_title(disease), "Cases with Facility Type Selected In Detail Form"),
             variable == "Num_closed_female" ~ paste("Total # Of Closed Female", str_to_title(disease), "Cases"),
             variable == "Num_female_pregnant_status" ~ paste("Total # Of Female", str_to_title(disease), "Cases with Pregnancy Status (Y/N)"),
             variable == "Number_Cases_closed" ~ paste("Total # Of", str_to_title(disease), "Cases Closed"), 
             T ~ ""))

    # paste0(format(zoo::as.yearmon("Apr-25", format = "%b-%y"), "%B %Y"), " (N)")
    # ^ potentially use this to format the column headers
    
    current_colnames <- colnames(mini_dash_for_tables)
    new_colnames <- c()
    for(every_column in current_colnames){
      
      if (grepl("-", every_column)){
        new_name <- paste0(format(zoo::as.yearmon(every_column, format = "%b-%y"), "%B %Y"), " (N)")
      } else {
        new_name <- every_column
      }
      
      new_colnames <- c(new_colnames, new_name)
      
    }
    
    colnames(mini_dash_for_tables) <- new_colnames
    
    #use gt to create mini tables
    mini_gt_tables <- mini_dash_for_tables %>%
      gt(groupname_col = "MDSS_Assignment") %>%
      # this will set "chunks" for each of the teams in MDSS_Assignment
      # maybe need this: rowname_col = "Value", 
      tab_header(title = str_to_title(disease)) %>%
      # creates the table title
      #cols_label(Value = md("**Value**"))%>%
      #cols_label(setNames(recent_months, recent_months))%>%
      # if the above doesn't work, we can edit the rows ahead of this point
      cols_label(
        variable = "") %>%
      tab_options(table.font.size = px(12), heading.align = "center")
    # sets font size and centers headers

    
    ###### this section highlights each of the month/year sections with yellow
    values <- unique(mini_dash_for_tables$MDSS_Assignment)
    colours <- rep("#D4E2ED", length(values))
    
    for (i in seq_along(values)) {
      mini_gt_tables <- mini_gt_tables %>%
        tab_style(cell_fill(colours[i]), cells_row_groups(i))
    }
    ######
    
    return(mini_gt_tables)
    
}
#mini_gt_tables
