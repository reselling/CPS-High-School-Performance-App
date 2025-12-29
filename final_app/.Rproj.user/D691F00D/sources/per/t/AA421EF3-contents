# load packages
library(tidyverse)
library(ggplot2)
library(shiny)
library(bslib)
library(sf)
library(plotly)

# selecting only relevant columns
selected_vars<- c(
  "School_ID", "Short_Name", "Long_Name", "School_Type", "Primary_Category", "Culture_Climate_Rating", "School_Survey_Student_Response_Rate_Pct", "School_Survey_Teacher_Response_Rate_Pct", "Creative_School_Certification", "School_Survey_Involved_Families", "School_Survey_Supportive_Environment", "School_Survey_Ambitious_Instruction", "School_Survey_Effective_Leaders", "School_Survey_Collaborative_Teachers", "School_Survey_Safety", "Suspensions_Per_100_Students_Year_2_Pct", "Misconducts_To_Suspensions_Year_2_Pct", "Average_Length_Suspension_Year_2_Pct", "Student_Attendance_Year_2_Pct" , "Teacher_Attendance_Year_2_Pct", "One_Year_Dropout_Rate_Year_2_Pct", "Freshmen_On_Track_School_Pct_Year_2", "Graduation_4_Year_School_Pct_Year_2", "College_Enrollment_School_Pct_Year_2", "College_Persistence_School_Pct_Year_2", "Mobility_Rate_Pct", "Chronic_Truancy_Pct", "School_Latitude", "School_Longitude", "Location", "SAT_Grade_11_Score_School_Avg"
)

# renaming the numeric columns
numeric_vars <- c("SAT_Score" = "SAT_Grade_11_Score_School_Avg","Dropout_Pct" = "One_Year_Dropout_Rate_Year_2_Pct", "Freshmen_Track_Pct" = "Freshmen_On_Track_School_Pct_Year_2","Graduation_Pct" = "Graduation_4_Year_School_Pct_Year_2","College_Enrollment_Pct" = "College_Enrollment_School_Pct_Year_2", "College_Persistence_Pct" = "College_Persistence_School_Pct_Year_2", "Student_Attendance_Pct" = "Student_Attendance_Year_2_Pct", "Teacher_Attendance_Pct" = "Teacher_Attendance_Year_2_Pct", "Suspensions_Rate" = "Suspensions_Per_100_Students_Year_2_Pct", "Misconducts_To_Suspensions_Pct" = "Misconducts_To_Suspensions_Year_2_Pct"
)

# selecting only variables that have pct values (necessary later)
pct_vars <- c("Dropout_Pct", "Freshmen_Track_Pct", "Graduation_Pct", "College_Enrollment_Pct", "College_Persistence_Pct", "Student_Attendance_Pct", "Teacher_Attendance_Pct", "Suspensions_Rate", "Misconducts_To_Suspensions_Pct"
)

# read in data
hs_data <- read_csv("data/cps_reports.csv") |>
  filter(Primary_Category == "HS") |>
  select(all_of(selected_vars)) |> 
  rename(!!!numeric_vars) 

# load Chicago boundaries
chicago_map <- sf::read_sf("data/neighborhoods/neighborhoods.shp")

# convert hs_data into a sf object
schools_sf <- st_as_sf(hs_data, 
                       coords = c("School_Longitude", "School_Latitude"), 
                       crs = st_crs(chicago_map), 
                       remove = FALSE) 

# spatial join schools_sf w/ chicago_map
joined_data <- st_join(
  schools_sf, 
  chicago_map, 
  join = st_intersects) 

# creating a data set that will hold neighborhood stats using if else loop to simplify process
neigh_summary <- joined_data |> 
  mutate( 
    SAT_Score_CLEAN = ifelse(SAT_Score == 0, NA, SAT_Score) # if 0, make it NA, if not keep
  ) |> 
  group_by(pri_neigh) |> 
  summarise( # basically if it is na drop that school from summary 
    School_Count = n(),
    SAT_Score_AVG = mean(SAT_Score_CLEAN, na.rm = TRUE),  
    across( 
      all_of(pct_vars),
      .fns = ~ mean(., na.rm = TRUE),
      .names = "{.col}_AVG"
    ),
    .groups = "drop" 
  ) |> 
  mutate(
    across(
      .cols = ends_with("_AVG"), 
      .fns = ~ if_else(is.nan(.), NA_real_, .)
    )
  )

# creating regions
region_lookup <- tibble(
  pri_neigh = c(
    "Albany Park", "Andersonville", "Avondale", "Belmont Cragin", "Boystown", "Bucktown", "Dunning", "Edgewater", "Edison Park", "Hermosa", "Irving Park", "Jefferson Park", "Lake View", "Lincoln Park", "Lincoln Square", "Logan Square", "Montclare", "North Center", "North Park", "Norwood Park", "O'Hare", "Portage Park", "Rogers Park", "Sauganash,Forest Glen", "Sheffield & DePaul", "Uptown", "West Ridge", "Wrigleyville",
    "Austin", "East Village", "Galewood", "Garfield Park", "Greektown", "Humboldt Park", "Little Italy, UIC", "Little Village", "Lower West Side", "North Lawndale", "Ukrainian Village", "United Center", "West Loop", "West Town", "Wicker Park",
    "Gold Coast", "Grant Park", "Loop", "Magnificent Mile", "Millenium Park", "Museum Campus", "Near South Side", "Old Town", "Printers Row", "River North", "Rush & Division", "Streeterville",
    "Archer Heights", "Armour Square", "Ashburn", "Auburn Gresham", "Avalon Park", "Beverly", "Bridgeport", "Brighton Park", "Burnside", "Calumet Heights", "Chatham", "Chicago Lawn", "Chinatown", "Clearing", "Douglas", "East Side", "Englewood", "Fuller Park", "Gage Park", "Garfield Ridge", "Grand Boulevard", "Grand Crossing", "Hegewisch", "Hyde Park", "Jackson Park", "Kenwood", "Mckinley Park", "Morgan Park", "Mount Greenwood", "New City", "Oakland", "Pullman", "Riverdale", "Roseland", "South Chicago", "South Deering", "South Shore", "Washington Heights", "Washington Park", "West Elsdon", "West Lawn", "West Pullman", "Woodlawn"
  ),
  Region = c(rep("North", 28), rep("West", 15), rep("Central", 12), rep("South", 43))
)

# final data for distribution/barchart
school_plot_data <- joined_data |>
  left_join(region_lookup, by = "pri_neigh") 

# Final data for map
neigh_summary_map <- chicago_map |>
  left_join(st_drop_geometry(neigh_summary), by = "pri_neigh")


# creating choices for map 
map_choices <- setNames(
  c("SAT_Score_AVG", paste0(pct_vars, "_AVG")),
  c("SAT Score Average", gsub(" Pct", " Percent", gsub("_", " ", pct_vars)))
)

# creating choices for bar
bar_choices <- c(
  "Culture & Climate" = "Culture_Climate_Rating",
  "Supportive Environment" = "School_Survey_Supportive_Environment",
  "Effective Leaders" = "School_Survey_Effective_Leaders",
  "Safety Rating" = "School_Survey_Safety"
)

# ---------- APP UI  ---------

ui <- page_sidebar(
  title = "Chicago School Performance App",
  
  sidebar = sidebar(
    width = "300px", #  make text readable
    
    # --------- HELPER TEXT  ---
    h5("About"),
    
    markdown(
      "<small>This tool explores the relationship between **neighborhood location** and **high school performance** metrics in Chicago.  
      Use the tabs to switch between a **Geographic Map** view and a 
      **Regional Comparison** of school ratings.</small>"
    ),
    
    tags$hr(style = "margin-top: 1px; margin-bottom: 1px;"),
    
    #  analysis for map 
    conditionalPanel(
      condition = "input.main_tabs == 'Interactive Map'",
      div(
        style = "background-color: #e3f2fd; padding: 10px; border-radius: 5px; border-left: 4px solid #2196f3;",
        h6("🗾 Geographic Insight", style = "margin-top: 0; color: #0d47a1;"),
        p("If a high score is a 'good' score, we tend to see a stronger density in the Northern and Central neighborhoods. Indicating that schools in these areas tend to perform well relative to South and West schools.", 
          style = "font-size: 0.9em; margin-bottom: 0;")
      )
    ),
    
    # analysis for bar
    conditionalPanel(
      condition = "input.main_tabs == 'Regional Comparison'",
      div(
        style = "background-color: #fff3e0; padding: 10px; border-radius: 5px; border-left: 4px solid #ff9800;",
        h6("📊 Regional Insight", style = "margin-top: 0; color: #e65100;"),
        p("While we saw a relationship in the past, there seems to be no clear pattern when performing regional comparisons of school ratings (Could be due to varying count of schools per region as well as lack of participation in surveys). ", 
          style = "font-size: 0.9em; margin-bottom: 0;")
      )
    ),
    
    
    # --- USER INPUTS ------
    "Controls",
    
    # Map Input
    conditionalPanel(
      condition = "input.main_tabs == 'Interactive Map'",
      helpText("Visualize performance metrics across 98 neighborhoods."),
      selectInput(
        inputId = "fill_var",
        label = "Select Metric to Map:",
        choices = map_choices,
        selected = "Freshmen_Track_Pct_AVG"
      )
    ),
    
    # Bar Chart Input
    conditionalPanel(
      condition = "input.main_tabs == 'Regional Comparison'",
      helpText("Compare categorical survey ratings by Region (North, South, West, Central)."),
      radioButtons(
        inputId = "bar_var",
        label = "Select Category to Compare:",
        choices = bar_choices,
        selected = "School_Survey_Safety"
      )
    )
  ),
  
  # --- MAIN CONTENT ---
  card(
    tabsetPanel(
      id = "main_tabs", 
      
      tabPanel(
        "Interactive Map", 
        plotlyOutput("map")
      ),
      
      tabPanel(
        "Regional Comparison",
        plotlyOutput("region_bar")
      )
    ),
    
    # citation
    card_footer(
      style = "font-size: 0.8em; color: grey;", 
      em("City of Chicago. Chicago Public Schools - School Progress Reports SY2425. City of Chicago Data Portal, 2025."),
      tags$br(),
      em("City of Chicago. Boundaries - Neighborhoods. City of Chicago Data Portal, 2025.")
    )
  )
)



# ---------- SERVER CODE ------------
server <- function(input, output) {
  
  # -------- MAP LOGIC ---------
  output$map <- renderPlotly({ # used plotly to have an overlay with neighborhoods 
    
    fill_variable <- input$fill_var
    map_data <- st_transform(neigh_summary_map, 4326) #had to transform it so it can be compatible with plotly 
    
    # if it contains pct, add % as all data is alr in xx.x format, if no (SAT) leave as is and add comma for viewing
    label_formatter <- if (grepl("Pct", fill_variable)) {
      scales::number_format(scale = 1, suffix = "%", accuracy = 0.1)
    } else {
      scales::comma 
    }
    
    map_data$metric_formatted <- label_formatter(map_data[[fill_variable]]) # takes raw data and runs thru formatter 
    
    # creating the pop up helper 
    map_data$tooltip_text <- paste0(
      "Neighborhood: ", map_data$pri_neigh, "<br>",
      "Schools in Neighborhood: ", map_data$School_Count, "<br>",
      names(map_choices[map_choices == fill_variable]), ": ", 
      map_data$metric_formatted
    )
    
    # plot
    p <- ggplot(data = map_data, aes(text = tooltip_text)) + 
      geom_sf(aes(fill = !!sym(fill_variable)), color = "black", size = 0.5) + 
      scale_fill_distiller(
        palette = "Blues", direction = 1, # shows density    
        name = names(map_choices[map_choices == fill_variable]), 
        labels = label_formatter, na.value = "grey70" # cant drop these so just shade them as grey
      ) +
      labs(title = paste("Neighborhood Average:", names(map_choices[map_choices == fill_variable]))) +
      theme_void()
    
    plotly::ggplotly(p, tooltip = "text")
  })
  
  # --- BAR CHART LOGIC ----------
  output$region_bar <- renderPlotly({
    
    selected_cat <- input$bar_var
    
    # define values that need to be excluded for the bar charts
    excluded_values <- c("Not Enough Data", "NOT ENOUGH DATA", "Not Yet Organized")
    
    # creating a ranking system for categorical vars
    custom_levels <- c(
      "Very Weak", "Weak", "Neutral", "Strong", "Very Strong",
      "Not Yet Organized", "Partially Organized", "Moderately Organized", "Organized", "Well Organized"
    )
    
    # Count schools by region and Selected Category
    bar_data <- school_plot_data |>
      st_drop_geometry() |> 
      mutate(# convert to String as some are STRING to prevent errors
        !!sym(selected_cat) := str_to_title(!!sym(selected_cat)) 
      ) |>
      filter( # here we filter out those Na related vals
        !is.na(!!sym(selected_cat)), # no na 
        !(!!sym(selected_cat) %in% excluded_values) # no excluded values
      ) |> 
      mutate(
        !!sym(selected_cat) := factor(!!sym(selected_cat), levels = custom_levels)
      ) |>
      group_by(Region, !!sym(selected_cat)) |> 
      summarise(Count = n(), .groups = "drop")
    
    # plot
    p_bar <- ggplot(bar_data, aes(
      x = Region, 
      y = Count, 
      fill = !!sym(selected_cat)
    )) +
      geom_col(position = "dodge", color = "black", alpha = 0.8) +
      scale_fill_brewer(palette = "Set1") +
      labs(
        title = paste("Distribution of", names(bar_choices[bar_choices == selected_cat]), "by Region"),
        y = "Number of Schools",
        x = "Region",
        fill = "Rating"
      ) +
      theme_minimal()
    
    ggplotly(p_bar)
  })
}

# ----- FINAL CALL --------
shinyApp(ui = ui, server = server)