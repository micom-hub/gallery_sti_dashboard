# ranking testing sites table
# Stephanie Iorga
# 2025-03-21

# formatting table for ranking identification sources

################################################################################

# input = two data frames that are output from ranking_testing_sites.R; also, 
# a character string of the disease of interest

# output = list of two gt() table objects

create_ranking_table <- function(main_location_ranking, disease, tabletype){
  
  #tabletype <- "Main"
  #disease <- "Chlamydia"
  
  # set up variables and titles to use, depending on type of table chosen to display
  if (tabletype == "Main"){
    
    title <- paste0("Main Testing Locations Ranked by ", str_to_title(disease), " Total Cases")
    site_col <- "group_var"
    site_label <- ""
    color <- "#dde6d5"
  } else if (tabletype == "Specific"){
    title <- paste0("Specific Testing Locations Ranked by ", str_to_title(disease), " Total Cases")
    site_col <- "group_var"
    site_label <- ""
    color <- "#ffe0e0"
  } else {
    stop("Invalid `tabletype`. Select Main or Specific.")
  }
  
  # first creates ranking table for the "main location"
  #create a table for quarto document
  rank_table <- main_location_ranking %>%
    gt() %>% # turn to gt() object
    # and create grouping column with Referral Month (creates overarching section)
    tab_header(
      title = title) %>%
    # add a title
    cols_label(
      Total_cases = "Total Cases",
      Treated_cases = "Total Treated Cases",
      Percent_treated = "Percent of Cases Treated (%)",
      !!site_col := site_label
    )%>%
    tab_options(
      column_labels.font.size = 12,
      table.font.size = px(12),
      heading.align = "center"
    ) 
  

  # color our groupname_col section headers
  mvalues <- unique(main_location_ranking$Referral_Month)
  colours <- rep(color, length(mvalues))


  for (i in seq_along(mvalues)) {
    rank_table <- rank_table %>%
      tab_style(cell_fill(colours[i]), cells_row_groups(i))
  }

  
  # return our table object
  return(rank_table)
  
}

#rank_table


