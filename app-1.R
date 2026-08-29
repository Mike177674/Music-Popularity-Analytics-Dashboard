library(shiny)
library(tidyverse)
library(plotly)
library(lubridate)
library(mgcv)
library(packcircles)

# Reading In Data
tab1_df = read_csv("tab1_df.csv")
tab2_df = read_csv("tab2_df.csv")
tab3_df = read_csv("tab3_df.csv")
tab4_df = read_csv("tab4_df.csv")

# App Setup

# Tab 1
line = function(data, yaxis) {
  p = ggplot(data%>%mutate(s=n/100), aes_string(x = "date", y = yaxis, color = 'n', text = "Info"))+
    geom_point()+
    theme_minimal(base_size = 14) +
   
    labs(title = paste0("Average ", str_to_title(yaxis), " Over Time"),
         subtitle = "Each point represents the day of release.",
         y = str_to_title(paste0(yaxis)),
         x = "Year",
         color = "Number of Songs") +
    scale_x_date(date_breaks = "5 year", date_labels = "%Y")
  
  ggplotly(p, tooltip = "text") %>%
    style(hoveron = "fill")%>%
    config(displayModeBar = FALSE)
}


explanation = function(feature) {
  switch(feature,
         "danceability" = "Definition: Danceability - Calculated audio feature that measures how suitable a song is for dancing, 0 is least danceable, 1 is most danceable",
         "energy" = "Definition: Energy - Calculated audio feature that measures how fast and loud a song is, 0 is least energetic, 1 is most energetic",
         "loudness" = "Definition: Loudenss - Average loudness of song in decibels (dB)",
         "speechiness" = "Definition: Speechiness - Calculaed audio feature that measures how much of the song is spoken words, 0 is no words, 1 is all words",
         "tempo" = "Definition: Tempo - Speed of the song in beats per minute (BPM)",
         "valence" = "Definition: Valence - Calculaed audio feature that measures how happy the song is, 0 is negative, 1 is positive",
         "acousticness" = "Definition: Acousticness - Confidence that song is acoustic, 0 is low confidence, 1 is high confidence",
         "instrumentalness" = "Definition: Instrumentalness - Confidence that song has only instrumental music, 0 is low confidence, 1 is high confidence",
         "liveness" = "Definition: Liveness - Confidence that song was performed live, 0 is low confidence, 1 is high confidence",
         "NA")
}


# Tab 2

feature_cols = c("danceability", "energy", "loudness", "speechiness", "acousticness", 
                 "instrumentalness", "liveness", "valence", "tempo")

compute_gam_smooth = function(data, feature_name) {
  feature_data = data %>% filter(feature == feature_name)
  
  if (nrow(feature_data) < 10) { return(NULL) } 
  gam_model = gam(popularity ~ s(score), data = feature_data)
  
  score_seq = seq(min(feature_data$score, na.rm = TRUE),
                  max(feature_data$score, na.rm = TRUE),
                  length.out = 100)
  
  predictions = predict(gam_model, newdata = data.frame(score = score_seq), se.fit = TRUE)
  
  return(data.frame(
    feature = feature_name,
    score = score_seq,
    popularity = predictions$fit,
    se = predictions$se.fit,
    lower = predictions$fit - 1.96 * predictions$se.fit,
    upper = predictions$fit + 1.96 * predictions$se.fit
  ))
}

feature_palette <- c(
  "danceability"      = "#E41A1C", 
  "energy"            = "#FF7F00",  
  "valence"           = "#FFD700", 
  "instrumentalness"  = "#4DAF4A", 
  "speechiness"       = "#377EB8",  
  "acousticness"      = "#F781BF",  
  "liveness"          = "#984EA3",  
  "tempo"             = "#000000",  
  "loudness"          = "#999999"   
)



# Tab 4 
genres_4 <- sort(unique(tab4_df$genre))
genre_choices_4 <- unique(c("All", genres_4))
date_range_4 <- range(tab4_df$date, na.rm = TRUE)
max_songs_4 <- min(60L, length(unique(tab4_df$song)))


# UI

ui <- fluidPage(
  
  tags$head(
    tags$style(HTML("
      body {
        font-family: 'Inter', system-ui, -apple-system, BlinkMacSystemFont,
                     'Segoe UI', sans-serif;
      }
      h1, h2, h3, .navbar-brand {
        font-family: 'Raleway', system-ui, sans-serif;
        font-weight: 600;
      }
      .well {
        border-radius: 8px;
      }
    "))
  ),
  tabsetPanel(
    tabPanel("Dashboard Overview",
             
             fluidRow(
               column(
                 width = 6,
                 
                 div(class = "info-box",
                     tags$h2("Welcome to the Song Audio Features Dashboard"),
                     tags$p("This app explores the interactions between a song’s audio features and popularity over time and across genres."),
                     
                     tags$h3("How To Use This Dashboard:"),
                     tags$p("Navigate between all 4 tabs to explore 4 different exploration options."),
                     
                     tags$h4("Tab 1: Audio Features Over Time:"),
                     tags$ul(
                       tags$li(tags$b("Overview:"), "This tab plots a user selected song statistic across a user selected time frame."),
                       tags$li(tags$b("Data:"), "Each data point corresponds to the average statistic’s value for all of the songs released within that time frame, with the darkness of the icon representing the number of songs released."),
                       tags$li(tags$b("How to Use:"), "Select a time frequency and song statistic. Hover for time stamp and # of songs released; brush to zoom.")
                     ),
                     
                     tags$h4("Tab 2: Features and Popularity"),
                     tags$ul(
                       tags$li(tags$b("Overview:"), "This tab plots a standardized feature score versus the calculated popularity score."),
                       tags$li(tags$b("Data:"), "The line plot is a GAM smooth and the ribbon shows the 95% confidence interval."),
                       tags$li(tags$b("How to Use:"), "Select a year range and feature(s). Hover for specific values; brush to zoom.")
                     ),
                     
                     tags$h4("Tab 3: Song Theme Evolution"),
                     tags$ul(
                       tags$li(tags$b("Overview:"), "This tab plots the number of songs released with a given theme across time."),
                       tags$li(tags$b("Data:"), "Each data point represents a specific song and the year it entered the Billboard Top 100."),
                       tags$li(tags$b("How to Use:"), "Select a theme. Hover for detailed song information; brush to zoom.")
                     ),
                     
                     tags$h4("Tab 4: Rank Progression"),
                     tags$ul(
                       tags$li(tags$b("Overview:"), "Explore how songs move through the Billboard Top 100 over time across different genres. This tab shows how long each song remained on the charts and how its ranking changed week-to-week."),
                       tags$li(tags$b("Heatmap:"), "The heatmap displays each song’s weekly average rank. Darker colors represent stronger chart performance, and the horizontal length of each bar shows how long the song stayed on the charts."),
                       tags$li(tags$b("Bubbleplot:"), "Each bubble represents one song. Bubble size reflects how many weeks the song remained on the chart, and bubble color represents the song’s genre."),
                       tags$li(tags$b("How To Use:"), "Select a genre (or choose “All”), adjust the number of songs to include, and set the date range using the slider. Switch between the Heatmap and Bubble Plot to compare chart trends. Hover for song information; brush to zoom. "),
                     )
                 )
               ),
               
               column(
                 width = 6,
                 
                 div(class = "info-box",
                     tags$h2("Audio Feature Definitions"),
                     tags$h5("(Adapted from Spotify API)"),
                     
                     tags$ol(
                       tags$li(tags$b("Danceability:"), " How suitable a song is for dancing (0–1)."),
                       tags$li(tags$b("Energy:"), " Perceptual measure of intensity and activity (0–1)."),
                       tags$li(tags$b("Loudness:"), " Average loudness in decibels (typically –60 to 0 dB)."),
                       tags$li(tags$b("Speechiness:"), " Presence of spoken words (0–1)."),
                       tags$li(tags$b("Acousticness:"), " Confidence measure of how acoustic a track is (0–1)."),
                       tags$li(tags$b("Instrumentalness:"), " Likelihood that the track has no vocals (0–1)."),
                       tags$li(tags$b("Liveness:"), " Probability the track was recorded live (0–1)."),
                       tags$li(tags$b("Valence:"), " Musical positiveness of a track (0–1)."),
                       tags$li(tags$b("Tempo:"), " Beats per minute (BPM).")
                     )
                 )
               )
             )
    ),
    tabPanel("Audio Features over Time", ## Tab 1
             
             fluidRow(
               column(width = 3, 
                      selectInput("freq", "Select Frequency",
                                  choices = c("Weekly", "Monthly", "Annual"),
                                  selected = "Weekly",
                                  multiple = FALSE),
                      selectInput("yaxis", "Selected Song Statistic",
                                  choices= c("danceability", "energy", "loudness", "speechiness", "acousticness", "instrumentalness", "liveness", "valence", "tempo"),
                                  selected = 'danceability', 
                                  multiple = FALSE)
               )),
             fluidRow(
               column(width = 12, plotlyOutput("line")))),
    
    tabPanel("Features and Popularity", ## Tab 2

             sidebarLayout(
               sidebarPanel(
                 sliderInput(
                   inputId = "year_range",
                   label = "Select Release Year Range:",
                   min = min(tab2_df$release_year, na.rm = TRUE),
                   max = max(tab2_df$release_year, na.rm = TRUE),
                   value = c(min(tab2_df$release_year, na.rm = TRUE),
                             max(tab2_df$release_year, na.rm = TRUE)),
                   sep = ""
                 ),
                 selectInput(
                   inputId = "feature_select",
                   label = "Select Feature(s):",
                   choices = feature_cols,
                   selected = c("danceability", "energy", "valence"),
                   multiple = TRUE 
                 )
               ),
               mainPanel(
                 plotlyOutput("featurePlot", height = "600px")
               )
             )
    ),
    tabPanel("Song Theme Evolution", ## Tab 3

             sidebarLayout(
               sidebarPanel(
                 # Use the unique themes from the base data
                 selectInput("selected_theme", "Select Theme (Genre):",
                             choices = c(unique(tab3_df$Theme[!is.na(tab3_df$Theme)]), "All")
                 ),
                 tags$p("Each dot represents one unique song. Dots are stacked by the year the song first charted.")
               ),
               
               mainPanel(
                 plotlyOutput("timeline_plot", height = "700px", width = "100%") 
               )
             )
    ),
    tabPanel("Rank Progression", ## Tab 4
             fluidRow(column(width = 12,
                             wellPanel(
                               fluidRow(
                                 column(width = 4,
                                        selectInput("genre","Genre",
                                                    choices = genre_choices_4,
                                                    selected = "All"
                                        )),
                                 column(width = 4,
                                        numericInput("top_n","Number of songs",
                                                     value = min(10, max_songs_4),
                                                     min = 1,max = max_songs_4,
                                                     step = 1
                                        )),
                                 column(width = 4,
                                        sliderInput("date_window","Weeks shown",
                                                    min = date_range_4[1],
                                                    max = date_range_4[2],
                                                    value = date_range_4,
                                                    timeFormat = "%Y-%m-%d",
                                                    step = 7
                                        ))))),
                      tabsetPanel(
                        tabPanel("Heatmap", 
                                 plotlyOutput("trendHeatmap", height = "720px")),
                        tabPanel("Bubble Plot", 
                                 plotlyOutput("bubblePlot", height = "620px"))
                      ))))
)


server <- function(input, output, session){
  
  ## Tab 1 Server
  tab1_data = reactive({
    data = tab1_df
    if(input$freq == "Monthly"){
      data = data%>%
        mutate(date = as.Date(paste0(str_sub(date,1,7), "-01")))
    }
    if(input$freq == "Annual"){
      data = data%>%
        mutate(date = as.Date(paste0(str_sub(date,1,4), "-01-01")))
    }
    
    data%>%
      group_by(date)%>%
      summarize(n = n(),
                danceability = mean(danceability, na.rm = TRUE),
                energy = mean(energy, na.rm = TRUE),
                loudness = mean(loudness, na.rm = TRUE),
                speechiness = mean(speechiness, na.rm = TRUE),
                acousticness = mean(acousticness, na.rm = TRUE),
                instrumentalness = mean(instrumentalness, na.rm = TRUE),
                liveness = mean(liveness, na.rm = TRUE),
                valence = mean(valence, na.rm = TRUE),
                tempo = mean(tempo, na.rm = TRUE))%>%
      mutate(date = as.Date(date))%>%
      mutate(Info = paste0(date, ": ", n, " songs"))
  })
  output$line <- renderPlotly({
    line(tab1_data(), input$yaxis)
  })
  
  ## Tab 2 Server
  tab2_data <- reactive({
    tab2_df %>%
      filter(
        release_year >= input$year_range[1],
        release_year <= input$year_range[2],
        feature %in% input$feature_select
      )
  })
  
  smoothed_data = reactive({
    selected_features = input$feature_select
    
    smooth_list = lapply(selected_features, function(feat) {
      compute_gam_smooth(tab2_data(), feat)
    })
    
    bind_rows(smooth_list)
  })
  
  output$featurePlot <- renderPlotly({
    req(nrow(smoothed_data()) > 0)
    
    p <- ggplot(smoothed_data(), aes(x = score, y = popularity, 
                                     color = feature, fill = feature)) +
      geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2, color = NA) +
      geom_line(linewidth = 1.2) +
      scale_color_manual(values = feature_palette) +
      scale_fill_manual(values = feature_palette) +
      theme_minimal(base_size = 14) +
      labs(
        title = "How Song Features Relate to Popularity",
        x = "Feature Score<sup><br>**Popularity Score = # Weeks on Billboard Top 100 (Standardized) + -(Top Rank)**</sup>",
        y = "Popularity Score"
      )
    
    ggplotly(p, tooltip = c("colour", "score", "popularity")) %>% 
      style(showlegend = FALSE, hoverinfo = "skip", traces = 1:length(input$feature_select)) %>% 
      config(displayModeBar = FALSE)

  })
  
  ## Tab 3 Server
  
  filtered_data <- reactive({
    data <- tab3_df
    
    if (input$selected_theme != "All") {
      data <- data %>%
        filter(Theme == input$selected_theme)
    }
    
    data <- data %>%
      arrange(first_chart_year, Theme) %>% 
      group_by(first_chart_year) %>%
      mutate(dot_stack_y = row_number()) %>% 
      ungroup()
    
    return(data)
  })
  
  output$timeline_plot <- renderPlotly({
    
    plot_data <- filtered_data()
    
    if (nrow(plot_data) == 0) {
      return(NULL)
    }
    
    p <- ggplot(plot_data, aes(
      x = factor(first_chart_year), 
      y = dot_stack_y,             
      color = Theme, 
      group = Theme,
      text = paste("Song: ", song,
                   "<br>Artist: ", artist,
                   "<br>Theme: ", Theme,
                   "<br>Chart Entry Year: ", first_chart_year,
                   "<br>Best Peak Rank: ", best_peak_rank,
                   "<br>Max Weeks on Board: ", max_weeks_on_board)
    )) +
      geom_point(size = 3, alpha = 0.7) +
      scale_x_discrete(
        breaks = function(x) x[seq(1, length(x), by = 5)]
      ) +      
      labs(
        x = "Year of Song Entry", 
        y = "", 
        color = "Theme"
      ) +
      theme_minimal(base_size = 14) +
      theme(
        axis.text.y = element_blank(), 
        axis.ticks.y = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom"
      )
    
    ggplotly(p, tooltip = "text") %>%
      layout(
        title = paste("Songs in the '", input$selected_theme, "' Theme by Year"),
        margin = list(t = 90)
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  ## Tab 4 Server
  tab4_data <- reactive({
    data <- tab4_df
    if (input$genre != "All") {
      data <- filter(data, genre == input$genre)
    }
    window <- as.Date(input$date_window)
    data <- filter(
      data,
      date >= window[1],
      date <= window[2]
    )
    
    validate(need(nrow(data) > 0, "No songs match the current filters."))
    data
  })
  
  tab4_filtered_data <- reactive({
    data <- tab4_data()
    
    top_n <- suppressWarnings(as.integer(input$top_n))
    if (is.na(top_n) || top_n < 1) {
      top_n <- 1L
    }
    
    top_table <- data |>
      group_by(song) |>
      summarise(best_rank = min(rank, na.rm = TRUE), .groups = "drop") |>
      arrange(best_rank) |>
      mutate(song_order = row_number()) |>
      slice_head(n = top_n)
    
    validate(need(nrow(top_table) > 0, "No songs match the current filters."))
    
    filter(data, song %in% top_table$song) |>
      arrange(song, date) |>
      left_join(top_table, by = "song") |>
      mutate(song = fct_reorder(song, song_order))
  })
  
  observeEvent(tab4_data(), {
    data <- tab4_data()
    available <- min(max_songs_4, length(unique(data$song)))
    new_max <- max(1, available)
    current <- suppressWarnings(as.integer(input$top_n))
    if (is.na(current) || current < 1) {
      current <- 1L
    }
    updateNumericInput(
      session,
      "top_n",
      value = min(current, new_max),
      max = new_max
    )
  })
  
  output$trendHeatmap <- renderPlotly({
    plot_data <- tab4_filtered_data()
    req(nrow(plot_data) > 0)
    
    genre_lookup <- plot_data |>
      arrange(date) |>
      group_by(song) |>
      summarise(
        genre = first(genre),
        artist = first(artist),
        .groups = "drop"
      )
    
    weekly <- plot_data |>
      mutate(week = floor_date(date, unit = "week", week_start = 7)) |>
      group_by(song, week) |>
      summarise(avg_rank = mean(rank, na.rm = TRUE), .groups = "drop") |>
      complete(song, week, fill = list(avg_rank = NA_real_)) |>
      left_join(genre_lookup, by = "song") |>
      mutate(
        genre = coalesce(genre, "Unknown"),
        artist = coalesce(artist, "Unknown"),
        song_label = paste0(song, " — ", artist)
      ) |>
      arrange(genre, song, week)
    
    hover_text <- weekly |>
      mutate(
        hover = paste(
          "Song:", song,
          "<br>Artist:", artist,
          "<br>Week:", format(week, "%Y-%m-%d"),
          "<br>Avg rank:", round(avg_rank, 1),
          "<br>Genre:", ifelse(is.na(genre), "Unknown", genre)
        )
      ) |>
      pull(hover)
    
    plot_ly(
      weekly,
      x = ~week,
      y = ~song_label,
      z = ~avg_rank,
      text = hover_text,
      type = "heatmap",
      hoverinfo = "text",
      colorscale = "Viridis",
      reversescale = TRUE,
      showscale = TRUE,
      colorbar = list(title = "Avg Rank")
    ) |>
      layout(
        title = "Weekly Average Rank",
        margin = list(t = 100),
        xaxis = list(
          title = "Week",
          tickangle = -45,
          tickfont = list(size = 11)
        ),
        yaxis = list(
          title = "Song",
          tickfont = list(size = 10)
        ),
        coloraxis = list(reversescale = TRUE)
      ) %>% 
      config(displayModeBar = FALSE)
  })
  
  output$bubblePlot <- renderPlotly({
    bubble_data <- tab4_filtered_data() |>
      mutate(week = floor_date(date, unit = "week", week_start = 7)) |>
      group_by(song, artist, genre) |>
      summarise(
        weeks_on_chart = n_distinct(week),
        best_rank = min(rank, na.rm = TRUE),
        .groups = "drop"
      ) |>
      mutate(
        genre = coalesce(genre, "Unknown"),
        artist = coalesce(artist, "Unknown")
      ) |>
      arrange(genre, best_rank)
    
    req(nrow(bubble_data) > 0)
    
    max_weeks <- max(bubble_data$weeks_on_chart, na.rm = TRUE)
    min_weeks <- min(bubble_data$weeks_on_chart, na.rm = TRUE)
    size_metric <- if (max_weeks == min_weeks) {
      rep(1, nrow(bubble_data))
    } else {
      scaled <- (bubble_data$weeks_on_chart - min_weeks) / (max_weeks - min_weeks)
      (scaled^1.5) * 140 + 20
    }
    
    layout <- packcircles::circleProgressiveLayout(size_metric, sizetype = "area") |>
      rename(r = radius)
    bubble_data <- bind_cols(bubble_data, layout)
    
    max_radius <- max(bubble_data$r, na.rm = TRUE)
    scale_factor <- ifelse(max_radius > 0, 120 / max_radius, 1)
    
    bubble_data <- bubble_data |>
      mutate(
        x = x * scale_factor,
        y = y * scale_factor,
        r = r * scale_factor,
        diameter = 2 * r,
        size_value = pmax(diameter, 8),
        label = str_wrap(song, width = 12),
        hover_text = paste0(
          "Song: ", song,
          "<br>Artist: ", artist,
          "<br>Genre: ", genre,
          "<br>Weeks on chart: ", weeks_on_chart,
          "<br>Best rank: ", best_rank
        )
      )
    
    boundary_radius <- max(sqrt(bubble_data$x^2 + bubble_data$y^2) + bubble_data$size_value / 2, na.rm = TRUE) * 1.1
    
    plot_ly() |>
      add_markers(
        data = bubble_data,
        x = ~x,
        y = ~y,
        color = ~genre,
        colors = "Set2",
        size = ~size_value,
        marker = list(
          sizemode = "diameter",
          sizeref = 1,
          sizemin = 8,
          line = list(color = "rgba(0,0,0,0.25)", width = 1)
        ),
        text = ~hover_text,
        hovertemplate = "%{text}<extra></extra>",
        showlegend = TRUE
      ) |>
      add_text(
        data = bubble_data,
        x = ~x,
        y = ~y,
        text = ~label,
        textposition = "middle center",
        textfont = list(color = "white", size = 11, family = "Arial", weight = "bold"),
        hoverinfo = "skip",
        showlegend = FALSE,
        inherit = FALSE
      ) |>
      layout(
        title = "Song Longevity Bubble Plot",
        xaxis = list(title = "", showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
        yaxis = list(title = "", showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
        shapes = list(list(
          type = "circle",
          xref = "x",
          yref = "y",
          x0 = -boundary_radius,
          x1 = boundary_radius,
          y0 = -boundary_radius,
          y1 = boundary_radius,
          line = list(color = "rgba(0,0,0,0.15)", width = 1, dash = "dot")
        )),
        legend = list(title = list(text = "Genre")),
        margin = list(l = 40, r = 40, t = 60, b = 40)
      ) %>% 
      config(displayModeBar = FALSE)
    
  })
  
}

shinyApp(ui, server)


