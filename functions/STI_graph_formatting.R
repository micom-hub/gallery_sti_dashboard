# STI graph formatting
# Stephanie Iorga; jules edits
# 03/05/2025

# Assumptions:
# 1. We are using the STI_age_summary table from STI_graph_data.R

################################################################################

### this function can be run after the create_graph_data() function from 
### STI_graph_data.R, as it formats that data into a plot

### function inputs = dataframe, ideally the output from the function in 
### STI_graph_data.R;  
### also, a string value corresponding to the disease of the data you're inputting
### (i.e. "Chlamydia")

### function outputs = ggplot to plotly output, gt object
# https://www.washtenaw.org/1363/HIV-STI-Data
create_stacked_graph <- function(in_age_data, disease){

    # in_age_data <- C_age_data
    # disease <- "Chlamydia"
  
    in_age_summary <- in_age_data %>%
                        group_by(Referral_Month, AgeCat) %>%
                        summarise(Number_Cases = length(unique(InvestigationID))) 
      
    in_age_summary2 <- in_age_data %>%
      group_by(Referral_Month) %>%
      summarise(Total_Cases = length(unique(InvestigationID)))
    
    in_age_summary <- merge(in_age_summary, in_age_summary2, by = c("Referral_Month"), all = TRUE)
    rm(in_age_summary2)
    
    in_age_summary <- in_age_summary %>%
      mutate(Percent = (Number_Cases/ Total_Cases*100),
             Percent_rounded = round((Number_Cases/ Total_Cases)*100, 0))
      
    in_age_summary <- in_age_summary %>% select(-Total_Cases)
    
    in_age_summary <- in_age_summary %>% mutate(Number_Cases = case_when(is.na(Referral_Month) ~ 0, 
                                                                         T ~ Number_Cases), 
                                                Percent = case_when(is.na(Referral_Month) ~ 0, 
                                                                    T ~ Percent), 
                                                Percent_rounded = case_when(is.na(Referral_Month) ~ 0, 
                                                                            T ~ Percent_rounded),
                                                Referral_Month = case_when(is.na(Referral_Month) ~ min(in_age_summary$Referral_Month, na.rm = TRUE), 
                                                                           T ~ Referral_Month))
    #in_age_summary[is.na(in_age_summary)] <- 0
    
    # identify if any age group categories are missing
    # count_age_groups <- length(unique(in_age_summary$AgeCat))
    
    # # if there are not all 5 age groups
    # if (count_age_groups != 5){
    #   
    #   # we need to add in the missing one
    #   missing_ones <- setdiff(c("0-13 years", "14-17 years", "18-24 years", "25-34 years", "35+ years"), 
    #           unique(in_age_summary$AgeCat))
    #   
    #   for (each_item in missing_ones){
    #     
    #     # add a single zero row
    #     in_age_summary <- rbind(in_age_summary, data.frame("Referral_Month" = in_age_summary[1,1], 
    #                                                        "AgeCat" = each_item, 
    #                                                        "Number_Cases" = 0, 
    #                                                        "Percent" = 0, 
    #                                                        "Percent_rounded" = 0))
    #     
    #   }
    #   
    #   
    # }
    
    
    # orders bars in date order
    in_age_summary <- in_age_summary %>% arrange((zoo::as.yearmon(Referral_Month, format = "%B %Y")))
    in_age_summary$Referral_Month <- factor(in_age_summary$Referral_Month, levels = unique(in_age_summary$Referral_Month))
    
    # create stacked barplot of cases per month by age category
    cases_month_plot <- ggplot(in_age_summary, aes(x = Referral_Month, 
                                                    y = Number_Cases,
                                                   #y = Percent,
                                                    fill = AgeCat, # color the sections by age category
                                                   # and text here is what creates the hover tool-tip
                                                    text = paste0(Referral_Month, "<br>", 
                                                                 AgeCat, ": ", Number_Cases, " (", Percent_rounded, "%)"))) + 
                                geom_bar(stat = "identity", position = "stack", color = "white") +
                                # creates the stacked bars
                                scale_fill_manual(
                                  values = c("#F3B61F", "#A30B37", "#7C809B",
                                    "#9BA2FF", "#B6C649", "#DD7230", "#372772", 
                                    "#103900", "#7209B7", "#0F0326"
                                  ),
                                  # sets the color scheme
                                  drop = FALSE  # makes sure the entire legend is present 
                                  # even if there are no entries for that value
                                ) +
                                # geom_text(aes(label = Percent, group = AgeCat),
                                #           stat = "identity",
                                #           position = position_stack(vjust = 0.5),
                                #           size = 4, color = "white")+
                                labs(title = paste0("New ", str_to_title(disease), " Cases by Age Group"), 
                                     # need to somehow include the name of the health department ^
                                     # in the plot title without explicitly coding it in?
                                     # could do this by county of residence values? or could have it as a 
                                     # separate text string input to the function
                                     x = "Month Reported",
                                     y = paste0("Number of ", str_to_title(disease), " Cases"), 
                                     fill = "") +
                                scale_y_continuous(breaks=seq(from=0,to=round(sum(in_age_summary$Number_Cases),0),by=10))+
                                theme_bw() +
                                theme(axis.text.x = element_text(angle = 45, hjust = 1))
      
     interactive_cases_month_plot <- ggplotly(cases_month_plot, tooltip = "text") %>% layout(showlegend = TRUE)
     #if you hover over the bar on the plot this will make the bar details show up in a pop-up as text
     # an issue here is that even though all legend entries show up in the ggplot version, it
     # gets overridden in the ggplotly version. current searching does not appear to have a fix for this
     # messy solution is adding the zero rows, as indicated above.
     
     ############################################################################
     # create stacked barplot of percent of cases per month by age category
     percent_cases_month_plot <- ggplot(in_age_summary, aes(x = Referral_Month, 
                                                    y = Percent,
                                                    fill = AgeCat, # color the sections by age category
                                                    # and text here is what creates the hover tool-tip
                                                    text = paste0(Referral_Month, "<br>", 
                                                                  AgeCat, ": ", Percent_rounded, "%", " (", Number_Cases, ")"))) + 
       geom_bar(stat = "identity", position = "stack", color = "white") +
       # creates the stacked bars
       scale_fill_manual(
         values = c("#F3B61F", "#A30B37", "#7C809B",
                    "#9BA2FF", "#B6C649", "#DD7230", "#372772", 
                    "#103900", "#7209B7", "#0F0326"
         ),
         # sets the color scheme
         drop = FALSE  # makes sure the entire legend is present 
         # even if there are no entries for that value
       ) +
       labs(title = paste0("New ", str_to_title(disease), " Cases by Age Group"), 
            x = "Month Reported",
            y = paste0("Percent of ", str_to_title(disease), " Cases"), 
            fill = "") +
       scale_y_continuous(breaks=seq(from=0,to=100, by = 10))+
       theme_bw() +
       theme(axis.text.x = element_text(angle = 45, hjust = 1))
     
     interactive_p_cases_month_plot <- ggplotly(percent_cases_month_plot, tooltip = "text") %>% layout(showlegend = TRUE)
     ############################################################################
     #generate a table with the data above in the proper format for copy and pasting into 
     #the google spreadsheet for updating the website plots
     
     
     formatted_summary <- in_age_summary %>%
       arrange(in_age_summary$AgeCat) %>%
       select(-c(Percent, Percent_rounded))%>%
       pivot_wider(
         names_from = AgeCat,
         values_from = Number_Cases
       ) %>%
       rename(`Month Reported`= Referral_Month)
     
     formatted_summary[is.na(formatted_summary)] <- 0
     
     
     #create gt table for output
     formatted_agecat_data <- formatted_summary %>%
       gt(groupname_col = NULL)%>%
       #tab_spanner(label = "Age Groups", 
      #             columns = c(`0-13 years`, `14-17 years`, `18-24 years`, `25-34 years`, `35+ years`)) %>%
       # creates a row that spans the listed columns that has a "title" of Age Groups
       tab_style(
         style = list(
           cell_fill(color = "black"),
           cell_text(weight = "bold", color = "white")
         ),
         locations = cells_body(
           columns = `Month Reported`
         )
       # adds style - fills the column as black, and makes the text bold white
       )

 
     
     return(list(interactive_cases_month_plot, interactive_p_cases_month_plot, formatted_agecat_data))
 
}

#interactive_cases_month_plot
#interactive_p_cases_month_plot
#formatted_agecat_data

