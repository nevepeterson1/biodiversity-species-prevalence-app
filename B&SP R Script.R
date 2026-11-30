library(sf)
library(tidyverse)
library(shiny)
library(DT)
library(usmap)
library(maps)

speciesdata = read_csv("archive/species.csv")

parkdata = read_csv("archive/parks.csv")
parkdata = parkdata %>%
  filter(State != 'AK' & State != 'HI')

mainland_parks = parkdata$`Park Name`


state_lookup = data.frame(
  Abbreviation = c("AL", "AK", "AZ", "AR", "CA", "CO", "CT", "DE", "FL", "GA",
                   "HI", "ID", "IL", "IN", "IA", "KS", "KY", "LA", "ME", "MD",
                   "MA", "MI", "MN", "MS", "MO", "MT", "NE", "NV", "NH", "NJ",
                   "NM", "NY", "NC", "ND", "OH", "OK", "OR", "PA", "RI", "SC",
                   "SD", "TN", "TX", "UT", "VT", "VA", "WA", "WV", "WI", "WY"),
  State = c("Alabama", "Alaska", "Arizona", "Arkansas", "California", "Colorado", 
            "Connecticut", "Delaware", "Florida", "Georgia", "Hawaii", "Idaho", 
            "Illinois", "Indiana", "Iowa", "Kansas", "Kentucky", "Louisiana", 
            "Maine", "Maryland", "Massachusetts", "Michigan", "Minnesota", 
            "Mississippi", "Missouri", "Montana", "Nebraska", "Nevada", 
            "New Hampshire", "New Jersey", "New Mexico", "New York", "North Carolina", 
            "North Dakota", "Ohio", "Oklahoma", "Oregon", "Pennsylvania", 
            "Rhode Island", "South Carolina", "South Dakota", "Tennessee", 
            "Texas", "Utah", "Vermont", "Virginia", "Washington", "West Virginia", 
            "Wisconsin", "Wyoming")
)

parks_per_state = parkdata %>%
  mutate(State = strsplit(`State`, ", ")) %>%
  unnest(State) %>%
  left_join(state_lookup, by = c("State" = "Abbreviation")) %>%  
  count(State = tolower(State.y), name = "Park_Count") %>%  # Count parks per state
  right_join(state_lookup %>% mutate(State = tolower(State)), by = "State") %>% 
  mutate(Park_Count = replace_na(Park_Count, 0)) 

species_per_park = speciesdata %>%
  group_by(`Park Name`) %>%
  summarise(species = n())



ui = fluidPage(
  
  titlePanel("Species of the Contiguous United States National Parks"),
  fluidRow(
    column(6,
           selectInput("park", "Select a Park:", choices = unique(parkdata$`Park Name`)),
           verbatimTextOutput("parkStats"))
  ),
  fluidRow(
    plotOutput("parkMap",click="map_click")
  ),
  fluidRow(
    column(6,
           plotOutput("categoryPlot")), #give count of how many species in each of the 14 categories
    column(6,
           plotOutput("nativePlot")) #give count of how many species in the park are native
  ),
  fluidRow(
    div(style = "padding: 1cm;",
    uiOutput("summaryStats")))
)

## helper functions go here
usa_map_data <- function() {
  map_data("state")
}

speciesdatadropNA = function(){
  notNAnative = speciesdata %>%
    filter(!is.na(Nativeness))
  return(notNAnative)
}

server = function(input, output, session) {
  
  
  #reactive for map clicking
  selected_park <- reactive({
    if (!is.null(input$map_click)) {
      clicked_park <- nearPoints(parkdata, input$map_click, xvar = 'Longitude', yvar = 'Latitude')
      if (nrow(clicked_park) > 0) {
        return(clicked_park)
      }
    }
    #fallback to dropdown selection if no click
    req(input$park)
    parkdata %>% filter(`Park Name` == input$park)
  })
  
  #update dropdown when map is clicked
  observeEvent(input$map_click, {
    clicked_park <- nearPoints(parkdata, input$map_click, xvar = 'Longitude', yvar = 'Latitude')
    if (nrow(clicked_park) > 0) {
      updateSelectInput(session, "park", selected = clicked_park$`Park Name`)
    }
  })
  
  #map of the US - static
  output$parkMap <- renderPlot({
    req(selected_park())
    usa_map <- usa_map_data() %>%
      left_join(parks_per_state, by = c("region" = "State"))
    
    ggplot() +
      geom_polygon(data = usa_map, aes(x = long, y = lat, group = group, fill = Park_Count), color = "black") +
      scale_fill_gradient(low = "lightblue", high = "darkblue", na.value = "white", name = "Number of Parks") +
      geom_point(data = parkdata, aes(x = Longitude, y = Latitude), color = "red", size = 3) +
      theme_void() +
      coord_fixed(ratio = 1)
  })
  
  output$parkStats <- renderPrint({
    park_info <- selected_park()
    if (nrow(park_info) > 0) {
      cat("Park Name:", park_info$`Park Name`, "\n")
      cat("Number of Species:", nrow(speciesdata %>% filter(`Park Name` == park_info$`Park Name`)), "\n")
    }
  })
  
  #give count of how many species in each of the 14 categories
  category_counts <- reactive({
    req(selected_park())
    speciesdata %>%
      filter(`Park Name` == selected_park()$`Park Name`) %>%
      group_by(Category) %>%
      summarise(Count = n()) %>%
      ungroup()
  })    
  
  output$categoryPlot = renderPlot({
    req(category_counts())
    category_info = category_counts()
    
    ggplot(category_info, aes(x=Count, y=Category)) +
      geom_bar(stat='identity', fill='blue') +
      theme_minimal() +
      labs(title = paste("Species Category Abundance at", selected_park()$`Park Name`), x = "Count of Species", y = "")
  })
  
  
  native_counts = reactive({
    req(selected_park())
    speciesdatadropNA() %>%
      filter(`Park Name` == selected_park()$`Park Name`) %>%
      group_by(Nativeness) %>%
      summarise(Count = n()) %>%
      ungroup()
  })
  
  output$nativePlot = renderPlot({
    req(native_counts())
    native_info = native_counts()
    
    ggplot(native_info, aes(x=Count,y=Nativeness)) +
      geom_bar(stat='identity', fill = 'lightblue') +
      theme_minimal() +
      labs(title = paste("Native / Non-Native Species Prevalence at", selected_park()$`Park Name`), x = "Count of Species", y = "") +
      scale_y_discrete(drop = FALSE)
  })
  
  
  output$summaryStats = renderUI({
    park_info = selected_park()
    if (nrow(park_info) > 0) {
      species_count = species_per_park %>% filter(`Park Name` == park_info$`Park Name`) %>% pull(species)
      endangered_count = nrow(speciesdata %>% filter(`Park Name` == park_info$`Park Name`, `Conservation Status` == "Endangered"))
      concern_count = nrow(speciesdata %>% filter(`Park Name` == park_info$`Park Name`, `Conservation Status` == "Species of Concern"))
      recovery_count = nrow(speciesdata %>% filter(`Park Name` == park_info$`Park Name`, `Conservation Status` == "In Recovery"))
      extinct_count = nrow(speciesdata %>% filter(`Park Name` == park_info$`Park Name`, `Conservation Status` == "Extinct"))
      migrartory_count = nrow(speciesdata %>% filter(`Park Name` == park_info$`Park Name`, Seasonality == "Migrartory"))
      vagrant_count = nrow(speciesdata %>% filter(`Park Name` == park_info$`Park Name`, Seasonality == "Vagrant"))
      breeder_count = nrow(speciesdata %>% filter(`Park Name` == park_info$`Park Name`, Seasonality == "Breeder"))
      resident_count = nrow(speciesdata %>% filter(`Park Name` == park_info$`Park Name`, Seasonality == "Resident"))
      
      avg_seasonalities = (speciesdata %>% filter(`Park Name` %in% mainland_parks) %>% group_by(Seasonality) %>% summarise(n=n())) %>% mutate(average = n / length(mainland_parks))
      
      avg_migratory = avg_seasonalities %>% filter(Seasonality == "Migratory") %>% pull(average)
      avg_vagrant = avg_seasonalities %>% filter(Seasonality == "Vagrant") %>% pull(average)
      avg_breeder = avg_seasonalities %>% filter(Seasonality == "Breeder") %>% pull(average)
      avg_resident = avg_seasonalities %>% filter(Seasonality == "Resident") %>% pull(average)
      
      tagList(
        tags$h2("Summary Statistics for", park_info$`Park Name`),
        tags$h4("Convservation Statuses:"),
        tags$p(paste("This park has", species_count, "species.")),
        tags$p(paste("Of these,", endangered_count, "species are endangered,", recovery_count, "species are in recovery, and", extinct_count, "species are extinct.")),
        tags$h4(paste("Seasonality Statistics:")),
        tags$p(paste("There are many ways to classify seasonality, but here is information about the most prevalent categories:")),
        tags$p(paste(migrartory_count, "species are classified as migratory, meaning they travel seasonally and then return home, compared to the average across all parks of", round(avg_migratory, digits=0),
                     "migratory species.")),
        tags$p(paste(vagrant_count, "species are classified as vagrants, meaning they travel seasonally but get lost and wound up at the park, compared to the average across all parks of",
                     round(avg_vagrant, digits=0), "vagrant species.")),
        tags$p(paste(breeder_count, "species are classified as breeders, meaning they travel seasonally to breed, compared to the average across all parks of", round(avg_breeder,digits=0), "breeder
                       species.")),
        tags$p(paste(resident_count, "species are classified as residents, meaning they live in the park full-time, compared to the average across all parks of", round(avg_resident,digits=0), "resident
                       species.")),
        tags$p(paste("Disclamer: This dataset does not contain all species found in each park, and some attributes, such as 'Seasonality', 'Nativeness', and 'Abundance' (rarity) were unknown and coded as NA. Those values are excluded from calculations and summary statistics."))
        
      )
    }
  })
  
  
  
} #end of server

shinyApp(ui,server)