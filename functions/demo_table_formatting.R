# formatting Table 1:  Case Demographic Distributions for STI Disease Report
# Stephanie Iorga
# 03-17-2025

################################################################################
# create gt table for demographic distributions of disease of interest

# input = dataframe output from function in demo_data.R, character string of 
# Disease data, number indicating how many months to display in the demographic table
# output = gt object

create_table_1 <- function(all_demo_summary, disease, table_length = 2){ #
  
  #table_length <- 12
  #disease <- "Chlamydia"
  
  STI_table1_data <- as.data.frame(all_demo_summary) # make sure data
  # is coming through as a non-group-linked data frame
  
  #use data from the two most recent months
  STI_table1_data <- STI_table1_data %>%
    arrange(desc(zoo::as.yearmon(Referral_Month, format = "%B %Y"))) #%>% 
  
  month_set_to_keep <- unique(STI_table1_data$Referral_Month)[1:table_length]
  # will keep the most recent "table length" of month/years
  
  # filter down to only those selected months
  STI_table1_data <- filter(STI_table1_data, 
    Referral_Month %in% month_set_to_keep)
  
  STI_table1_data <- STI_table1_data %>%
    arrange(zoo::as.yearmon(Referral_Month, format = "%B %Y"))
  
  # reshape so that months are columns
  STI_table1_data_wide <- STI_table1_data %>%
    pivot_wider(names_from = Referral_Month, values_from = Count)
  
  #make category column first in column order
  STI_table1_data_wide <- STI_table1_data_wide %>%
    select(Demographic_Category, everything())
  
  
  STI_Table_1 <- STI_table1_data_wide %>%
    gt(groupname_col = "Demographic_Category") %>%  # make it a gt object
    tab_header(title = paste0(str_to_title(disease), " Cases - Demographics")) %>% 
    # set a title
    text_transform(
      locations = cells_body(columns = Value),
      fn = function(x) {
        dplyr::case_when(
          #x == "mean_sd" ~ "Mean (SD)",
          #x == "median_range" ~ "Median [Min, Max]",
          x == "Female" ~ "Female",
          x == "Male" ~ "Male",
          # x == "American Indian or Alaska Native" ~ "American Indian or Alaska Native",
          # x == "Black or African American" ~ "Black or African American",
          # x == "Asian" ~ "Asian",
          # x == "Native Hawaiian or Other Pacific Islander" ~ "Native Hawaiian or Other Pacific Islander",
          # x == "White" ~ "White",
          # x == "Other Race" ~ "Other Race",
          # x == "Unknown" ~ "Unknown",
          # x == "Hispanic or Latino" ~ "Hispanic or Latino",
          # x == "Not Hispanic or Latino" ~ "Not Hispanic or Latino",
          # x == "Refused to Answer" ~ "Refused to Answer",
          # x == "Arab" ~ "Arab",
          # x == "Non-Arab" ~ "Not Arab",
          # T ~ x
          x == "M" ~ "Male",
          x == "F" ~ "Female",
          x == "MTF" ~ "Transgender Female (MTF)",
          x == "FTM" ~ "Transgender Male (FTM)",
          x == "NONBINARY" ~ "Nonbinary",
          x == "R" ~ "Refused to answer",
          x == "UNK" ~ "Unknown",
          T ~ x
          # x == "0-13 years" ~ "0-13 years",
          # x == "14-17 years" ~ "14-17 years",
          # x == "18-24 years" ~ "18-24 years",
          # x == "25-34 years" ~ "25-34 years",
          # x == "35+ years" ~ "35+ years"
        )
      }
    ) %>% # edit column containing metrics
    cols_label(
      Value = "Category"
    ) %>%
    # renaming columns
    tab_options(table.font.size = px(12), 
                heading.align = "center") %>% # assign font size & header alignment
    tab_style(
      style = cell_borders(
        sides = c("right","left"),
        color = "grey40",
        weight = px(1)
      ),
      locations = cells_body(columns = everything())
    ) # add column side borders
  
  ###
  # creates colored headers for our category sections
  values <- unique(STI_table1_data_wide$Demographic_Category)
  colours <- rep("#DEE2FF", length(values))
  
  for (i in seq_along(values)) {
    STI_Table_1 <- STI_Table_1 %>%
      tab_style(cell_fill(colours[i]), cells_row_groups(i))
  }
  
  
  return( STI_Table_1)
  ###
}

#STI_Table_1

