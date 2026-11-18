#timeseries graphs for internal dashboard tables
#Stephanie Iorga
#03/19/2025

#using compiled_block dataframe from Page_1_data.R

################################################################################

# input = dataframe output from function in Page_1_data.R, character string of 
# disease 

# output = ggplot object

timeseries_plots <- function(compiled_block, disease){

    #disease <- "Chlamydia"
  
    comp_b <- reshape2::melt(compiled_block, id.vars = c("Month_Year", "MDSS_Assignment"))
    # melt our data into long format, so we can plot all variables in the same ggplot
    
    comp_b <- filter(comp_b, MDSS_Assignment == "Overall") %>% 
                        mutate(variable2 = case_when(variable == "Total_cases_received" ~ paste0("Total ", disease, " Cases Recieved"), 
                                                      variable == "Total_cases_treated_count" ~ paste0("Total ", disease, " Cases Treated"), 
                                                      variable == "Perc_female_pregnant_status" ~ paste0("Percent of ", disease, " Closed Female Cases with Pregnancy Status"), 
                                                      variable == "Perc_cases_closed" ~ paste0("Percent of ", disease, " Closed Cases"), 
                                                      variable == "Number_Cases_closed" ~ paste0("Total ", disease, " Cases Closed"), 
                                                      variable == "Number_closed_treated" ~ paste0("Total ", disease, " Cases Closed & Treated"), 
                                                      variable == "Num_closed_female" ~ paste0("Total ", disease, " Closed Female Cases"), 
                                                      T ~ "Unknown"))
    # filter down to overall cases only, then create a variable that is nicely formatted for 
    # the headers of each facet of the ggplot
    comp_b <- filter(comp_b, variable2 != "Unknown")
    
    comp_b <- comp_b %>%
      arrange(zoo::as.yearmon(Month_Year, format = "%b-%y"))
    
    unique_months <- unique(comp_b$Month_Year)
    
    comp_b$Month_Year <- factor(comp_b$Month_Year, levels = unique_months)
    
    comp_b$value <- as.numeric(as.character(comp_b$value)) #needed to ensure y-axis values go from smallest to largest
    
    plot_set <- ggplot(comp_b, aes(x = Month_Year, y = value, group = 1)) + 
      # set x and y values, then set a constant for group in this case (could also
      # set the group as variable or variable2, you just want the value to be the 
      # same across everything you want connected with a line)
      geom_line(color = "#7C809B", size = 1) + # draw the line
      geom_point(color = "#7C809B", size = 2) + # draw the points
      labs(x = "Referral Month",
           y = "") + # set some labels, not setting y since some will be counts, some percents
      theme_bw() + 
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            text = element_text(size = 12)) + 
      scale_y_continuous(expand=expand_scale(mult=c(0,0.1)), limits = c(0, NA)) +
      facet_wrap(~variable2, ncol = 2, scales = "free") # creating a separate
    
   #plot_set
    
    # panel for each variable, then forcing it into two panels per row
    # free y scale means each panel will have it's own range on the y-axis
   
    return(plot_set)
}




