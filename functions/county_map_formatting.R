# Formatting Maps of STI cases by county
# Stephanie Iorga, edited by Dallas Rohraff
# 11/17/2026

# inputs = 
# selected month (need for use with Rshiny interaction, but set to NA by default)
# in case using not with Rshiny, in which case we'll default to most recent
# map_data (which is a dataframe created by the function in county_map_data.R)
# disease = character string of what disease is being mapped

# outputs = leaflet map object

create_monthly_map <- function(selected_month = NA, map_data, disease, county_shp_dat) {
  
  # Project to WGS84 long/lat for leaflet
  county_shp_dat <- county_shp_dat |>
    st_transform(4326) |>
    st_as_sf()
  
  #selected month will be a drop down in quarto where the user will select which month they want to see a map of cases for
  
  
  # join our data to county polygons (NAME is the county name in tigris data)
  map_data_one <- left_join(county_shp_dat, map_data, 
                            by = c("NAME" = "pt_county")) %>%
    filter(!is.na(Total_cases_month)) 
  #remove rows with NA (all the counties in Michigan that are not in the data)
  # and therefore not of interest
  
  # let's set our color scheme before we filter down the data to a single month
  pal2 <- colorBin("Purples", map_data_one$Total_cases_month, 4, pretty = TRUE) 
  # 4 means bin # of incidents into 4 categories
  # that way, the scale is always the same, no matter what month/year combo
  # the user picks in this report
  
  if (!is.na(selected_month)){ # if we've set a selected month
    
      filtered_data <- map_data_one %>% filter(month_year == selected_month)
      # use that to filter down our data
      
  } else { # otherwise
    
      filtered_data <- filter(map_data_one, month_year == most_recent_month_year)
      # default to the most_recent_month_year
      
  }
  
  month_map <- leaflet(filtered_data) %>% 
    addPolygons(stroke = FALSE,
                fill=TRUE,
                fillColor = ~pal2(Total_cases_month), #have to use ~ to apply the palette to the function
                fillOpacity = 0.8,
                smoothFactor = 0.2)%>%
                #label = filtered_data$Total_cases_month,
                #labelOptions = labelOptions(noHide = T, textsize = "20px", textOnly = TRUE)) %>% #, offset = c(10,10))) %>%
    addPolygons(data = county_shp_dat$geometry, #always have to give a data line, always needs to be geometry
                color = "#000000", # you need to use hex colors
                fillOpacity = 0,
                weight = 1,
                smoothFactor = 0.2) %>%
    addPolygons(popup = paste("<strong>", filtered_data$NAME, "</strong><br>", filtered_data$Total_cases_month, "cases"),
                fillOpacity = 0,
                weight = 0)%>%
    addLegend("bottomright",
              pal = pal2,
              values = map_data_one$Total_cases_month,
              title = paste0(str_to_title(disease), " Cases per<br>County in ", unique(filtered_data$month_year)),
              opacity = 1)
  
  return(month_map)
  
}
#month_map
