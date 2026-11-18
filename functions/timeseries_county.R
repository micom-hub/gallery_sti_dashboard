#Timeseries graphs of County Cases
#Stephanie Iorga, edited by Dallas Rohraff
#2025-03-21

#use c_map_data <- create_map_dataset(disease1_data, county_in)
# dataset created in county_map_data.R

################################################################################

# input = data frame from create_map_dataset() function, character string of disease

# output = ggplot object

create_county_timeseries_plots <- function(county_data, disease){
  
  #county_data <- c_map_data
  #disease <- "Chlamydia"
  
  ### clarifying format of referral date month/year
  county_data$month_year <- str_trim(county_data$month_year)
  
  county_data$mon_yr <- my(county_data$month_year)
  
  county_data$mon_yr <- format(county_data$mon_yr, "%b-%y")
  
  county_data <- county_data %>%
    arrange(zoo::as.yearmon(mon_yr, format = "%b-%y"))
  
  unique_months <- unique(county_data$mon_yr)
  
  county_data$mon_yr <- factor(county_data$mon_yr, levels = unique_months)
  
  # replacing county missing warning with just "Missing", for conciseness
  county_data <- county_data %>%
    mutate(pt_county = ifelse(pt_county == "Missing County", "Missing", pt_county))
  
  #create line plot of total cases per county over time
  county_plots<- ggplot(county_data, aes(mon_yr, y = Total_cases_month, group = pt_county, color = pt_county,
                                        text = paste0("County: ", pt_county, "<br>Cases: ", Total_cases_month)))+
    geom_line(linewidth = 1) + # make lines
    geom_point(size = 2) + # make points
    #scale_y_continuous(breaks = seq(0,max(county_data$Total_cases_month, na.rm = TRUE)))+
    #facet_wrap(~pt_county)+
    labs(title = paste0("Total ", str_to_title(disease), " Cases per County Over Time"),
         x = "Month",
         y = "Total Cases")+
    #guides(color = guide_legend(title = "Counties")) + # add title to color legend
    scale_color_viridis(discrete=TRUE) + 
    #scale_color_viridis(option = "mako", discrete = TRUE)+ #tried all viridis palettes
    theme_bw() +
    theme(
      legend.position="none",
      #legend.text = element_text(size = 7),
      #legend.title = element_text(size = 8),
      #legend.key.size = unit(0.4, "cm"),
      axis.text.x = element_text(size = 7, angle = 45, vjust = 1, hjust=1),
      strip.text = element_text(size = 8)
    ) # control text sizes
  
  #county_plots
  return(county_plots)
  
}


