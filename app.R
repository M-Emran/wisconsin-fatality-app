library(tidyverse)


library(sf)
library(maps)
library(usmap)
library(viridis)
library(ggrepel)
library(patchwork)
library(ggiraph)
library(shiny)
library(bslib)




# loading and preparing data
load("fars_2020.data")

fars.df <- fars.df %>%
  select(latitude, longitud, everything()) %>%
  filter(longitud < 180 & longitud > -180,
         latitude  <  90 & latitude  > -90) %>%
  mutate(
    state  = str_pad(state,  2, pad = "0"),
    county = str_pad(county, 3, pad = "0")
  ) %>%
  unite("fips", state:county, sep = "", remove = FALSE)

# filtering for Wisconsin only
wi_fars <- fars.df %>% filter(state == "55")

# preparing county population data
wi_pop <- countypop %>%
  filter(abbr == "WI") %>%
  select(fips, county, tidyselect::matches("^pop")) %>%
  mutate(pop = coalesce(!!!select(., tidyselect::matches("^pop")))) %>%
  select(fips, county, pop)

# calculating county fatality rates per 100k
wi_rate <- wi_fars %>%
  group_by(fips) %>%
  summarise(fatal_count = n(), .groups = "drop") %>%
  left_join(wi_pop, by = "fips") %>%
  mutate(
    rate_100k = 1e5 * fatal_count / pop,
    county_title = str_to_title(county)
  ) %>%
  filter(!is.na(rate_100k))

# calculating state average
state_avg <- mean(wi_rate$rate_100k, na.rm = TRUE)

# preparing dropdown choices
county_choices <- setNames(
  wi_rate$county_title,
  wi_rate$county_title
)
county_choices <- county_choices[order(names(county_choices))]

# defining UI
ui <- page_sidebar(
  title = "Wisconsin County Fatality Rate Explorer",
  theme = bs_theme(
    version = 5,
    preset = "shiny",
    primary = "#667eea",
    bg = "#ffffff",
    fg = "#212529"
  ),
  
  sidebar = sidebar(
    title = "County Selection",
    width = 350,
    
    # creating info card
    card(
      card_body(
        class = "bg-primary-subtle",
        markdown(sprintf("**State Average:** %.1f per 100k  \n**Data Source:** FARS 2020", state_avg))
      )
    ),
    
    # creating multiple select dropdown
    selectInput(
      "selected_counties",
      "Select Counties:",
      choices = county_choices,
      selected = c("Dane", "Milwaukee", "Brown"),
      multiple = TRUE,
      selectize = TRUE
    ),
    
    # creating action buttons
    layout_columns(
      col_widths = c(6, 6),
      actionButton("select_all", "Select All", class = "btn-sm btn-primary w-100"),
      actionButton("deselect_all", "Clear All", class = "btn-sm btn-secondary w-100")
    ),
    
    hr(),
    
    # displaying selected count
    card(
      card_body(
        class = "text-center",
        textOutput("selection_summary")
      )
    ),
    
    # displaying info about selected counties
    card(
      card_header("Selected Counties Details"),
      card_body(
        style = "max-height: 300px; overflow-y: auto;",
        uiOutput("selected_info")
      )
    )
  ),
  
  # creating main content area - map takes full width
  card(
    full_screen = TRUE,
    height = 700,
    card_header(
      class = "bg-primary text-white",
      "Geographic Distribution of Fatality Rates"
    ),
    card_body(
      plotOutput("county_map", height = "100%")
    ),
    card_footer(
      "Darker colors indicate higher fatality rates per 100,000 population. Gray counties are not selected."
    )
  )
)

# defining server
server <- function(input, output, session) {
  
  # handling select all button
  observeEvent(input$select_all, {
    updateSelectInput(
      session,
      "selected_counties",
      selected = wi_rate$county_title
    )
  })
  
  # handling deselect all button
  observeEvent(input$deselect_all, {
    updateSelectInput(
      session,
      "selected_counties",
      selected = character(0)
    )
  })
  
  # rendering selection summary
  output$selection_summary <- renderText({
    n_selected <- length(input$selected_counties)
    if (n_selected == 0) {
      "No counties selected"
    } else {
      sprintf("%d %s selected", n_selected, ifelse(n_selected == 1, "county", "counties"))
    }
  })
  
  # rendering selected counties info
  output$selected_info <- renderUI({
    selected <- input$selected_counties
    
    if (length(selected) == 0) {
      p("No counties selected", style = "color: gray;")
    } else {
      info_data <- wi_rate %>%
        filter(county_title %in% selected) %>%
        arrange(desc(rate_100k))
      
      lapply(1:nrow(info_data), function(i) {
        county <- info_data[i, ]
        div(
          style = "margin-bottom: 10px; padding: 10px; background-color: #f8f9fa; border-radius: 5px;",
          strong(county$county_title, " County"), br(),
          sprintf("Rate: %.1f per 100k", county$rate_100k), br(),
          sprintf("Fatalities: %d | Pop: %s", county$fatal_count, scales::comma(county$pop))
        )
      })
    }
  })
  
  # rendering map using plot_usmap
  output$county_map <- renderPlot({
    selected <- input$selected_counties
    
    # preparing data for usmap - needs 'fips' and 'values' columns
    map_data <- wi_rate %>%
      mutate(
        is_selected = county_title %in% selected,
        values = if_else(is_selected, rate_100k, NA_real_)
      ) %>%
      select(fips, values)
    
    # creating the map using plot_usmap
    plot_usmap(
      data = map_data,
      regions = "counties",
      include = "WI",
      values = "values",
      color = "white",
      linewidth = 0.8
    ) +
      scale_fill_viridis_c(
        option = "plasma",
        direction = -1,
        name = "Fatalities\nper 100k",
        na.value = "gray85"
      ) +
      labs(
        title = sprintf("Wisconsin Traffic Fatality Rates (%d counties selected)", 
                        length(selected)),
        subtitle = sprintf("State average: %.1f per 100k population", state_avg)
      ) +
      theme(
        legend.position = "right",
        plot.title = element_text(face = "bold", size = 18, hjust = 0.5),
        plot.subtitle = element_text(size = 12, hjust = 0.5)
      )
  })
}

# running the app
shinyApp(ui = ui, server = server)
