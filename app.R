# STAT 440 Final Portfolio: Shiny Dashboard
# Asher Kim
# What makes a song popular, and does it depend on genre?

library(tidyverse)
library(shiny)
library(DT)
library(leaflet)


# -------
# DATA
# -------

spotify_clean <- read_csv("https://raw.githubusercontent.com/Raodame/stat440-spotify-portfolio/refs/heads/main/spotify_clean.csv")

# average popularity for each map country
country_summary <- spotify_clean |>
  drop_na(genre_country) |>
  group_by(genre_country) |>
  summarize(mean_popularity = round(mean(popularity), 1))

# latitude and longitude of each country (where each circle is centered on map)
country_coordinates <- tibble(
  genre_country = c("Argentina", "Brazil", "France", "Germany", "India", "Iran",
                    "Jamaica", "Japan", "Malaysia", "Nigeria", "Puerto Rico",
                    "South Korea", "Spain", "Sweden", "Turkey", "United Kingdom",
                    "United States of America"),
  latitude  = c(-38.4, -14.2, 46.6, 51.2, 20.6, 32.4, 18.1, 36.2, 4.2, 9.1,
                18.2, 35.9, 40.5, 60.1, 39.0, 55.4, 37.1),
  longitude = c(-63.6, -51.9, 2.2, 10.4, 78.9, 53.7, -77.3, 138.3, 102.0, 8.7,
                -66.6, 127.8, -3.7, 18.6, 35.2, -3.4, -95.7)
)
map_data <- left_join(country_summary, country_coordinates, by = "genre_country")

# summary for each genre family (same as step 6 in spotify_etl.R)
genre_family_summary <- spotify_clean |>
  group_by(genre_family) |>
  summarize(n_tracks = n(),
            mean_popularity = round(mean(popularity), 1),
            mean_danceability = round(mean(danceability), 3),
            mean_energy = round(mean(energy), 3),
            mean_valence = round(mean(valence), 3),
            percent_explicit = round(100 * sum(explicit) / n(), 1)) |>
  arrange(desc(mean_popularity))


# -------
# UI
# -------

ui <- fluidPage(
  titlePanel("What Makes a Song Popular?"),
  
  tabsetPanel(
    
    # Tab 1: Overview
    tabPanel("Overview",
             h3("Overview"),
             p("This dashboard explores which song features are related to a song's
               popularity on Spotify, and whether that depends on the song's genre."),
             p("The data has 97,553 songs from 114 genres, grouped into 10 genre families."),
             
             h4("What Does Popularity Mean?"),
             p("Popularity is Spotify's own score for each song, from 0 to 100. It is based mostly
               on how many times a song has been played and how recent those plays are, so a song
               played a lot right now scores higher than a song that was played a lot years ago."),
             
             h4("Key Takeaways"),
             p("1. No single song feature, such as danceability or energy, is strongly linked to popularity."),
             p("2. A feature can be linked to higher popularity in one genre and lower popularity in another."),
             p("3. Hip-Hop/R&B/Soul and Pop songs have the highest average popularity."),
             
             h4("How to Use This Dashboard"),
             p("Data Explorer: search and filter the songs. Results/Findings: compare song features
               and popularity by genre. About the Project: data source, methods, and limitations."),
             
             h4("Average Popularity of Regional Genres"),
             p("Each circle is a country with its own regional genre in the data, such as k-pop
               for South Korea or samba for Brazil. Bigger circles mean the songs in that genre
               have a higher average popularity. Click a circle to see its value."),
             p("K-pop (South Korea, 59.2) has the highest average popularity, followed by Indian
               and British music (both 50.1). Iranian music (6.5) and the U.S. genres in this data
               (18.8), which are country, bluegrass, honky-tonk, and house/techno styles, have the lowest."),
             p("Note: the map shows the popularity of each country's regional genre, not what people
               in that country listen to. Iran has only 340 songs left after cleaning, so its average
               is less certain."),
             leafletOutput("map0")
    ),
    
    # Tab 2: Data Explorer
    tabPanel("Data Explorer",
             h3("Data Explorer"),
             sidebarLayout(
               sidebarPanel(
                 checkboxGroupInput("family0", "Genre families:",
                                    choices = sort(unique(spotify_clean$genre_family)),
                                    selected = sort(unique(spotify_clean$genre_family))),
                 sliderInput("popularity0", "Popularity range:",
                             min = 1, max = 100, value = c(1, 100)),
                 radioButtons("explicit0", "Explicit lyrics:",
                              choices = c("All songs", "Explicit only", "Clean only")),
                 textInput("artist0", "Search for an artist:")
               ),
               mainPanel(
                 DTOutput("table0")
               )
             )
    ),
    
    # Tab 3: Results/Findings
    tabPanel("Results/Findings",
             h3("Results/Findings"),
             sidebarLayout(
               sidebarPanel(
                 radioButtons("feature0", "Song feature:",
                              choices = c("Danceability" = "danceability",
                                          "Energy" = "energy",
                                          "Happiness (valence)" = "valence",
                                          "Acousticness" = "acousticness")),
                 selectInput("family1", "Genre family (for Plot 1):",
                             choices = sort(unique(spotify_clean$genre_family)))
               ),
               mainPanel(
                 h4("Key Findings"),
                 p("1. No single song feature is strongly linked to popularity. Across all songs, every
                   correlation with popularity is weak. The strongest is instrumentalness
                   (-0.20), meaning songs with vocals tend to be more popular."),
                 p("2. The effect of a feature depends on the genre. Danceability is linked to
                   higher popularity in Metal (0.36), Pop (0.22), and Jazz/Blues/Classical (0.18).
                   Happier songs tend to be more popular in Metal (0.23) but less popular in
                   Country/Folk (-0.31)."),
                 p("3. Genre matters too. Hip-Hop/R&B/Soul (45.7) and Pop (45.0) have the highest
                   average popularity, while Mood/Other (32.9) and Metal (33.1) have the lowest."),
                 p("4. All correlations are below 0.4, so other factors not in this data, such
                   as artist fame and marketing, likely matter more."),
                 
                 h4("Plot 1: Song feature vs popularity in one genre family"),
                 p("Each dot is a song. If the dots rise from left to right, songs with more
                   of this feature tend to be more popular in this genre."),
                 plotOutput("scatter0"),
                 verbatimTextOutput("scatter_summary0"),
                 
                 h4("Plot 2: How the song feature relates to popularity in each genre family"),
                 p("Bars to the right of 0 mean the feature is linked to higher popularity in
                   that genre family. Bars to the left mean it is linked to lower popularity."),
                 plotOutput("bar0"),
                 verbatimTextOutput("bar_summary0"),
                 
                 h4("Table 2: Genre family summary"),
                 DTOutput("table1")
               )
             )
    ),
    
    # Tab 4: About the Project
    tabPanel("About the Project",
             h3("About the Project"),
             
             h4("Author"),
             p("Asher Kim, STAT 440 Statistical Data Management, Fall 2026, University of Illinois Urbana-Champaign"),
             
             h4("Research Questions"),
             p("1. Which song features are related to a song's popularity on Spotify?"),
             p("2. Does that relationship depend on the song's genre?"),
             
             h4("Data Source"),
             p("Spotify Tracks Dataset, provided by Kaggle user MaharshiPandya and collected from the Spotify API."),
             p("Original data: https://www.kaggle.com/datasets/maharshipandya/-spotify-tracks-dataset"),
             p("Hosted copy used by this app: https://github.com/Raodame/stat440-spotify-portfolio"),
             
             h4("Methods"),
             p("Extract: read the CSV from a public GitHub URL with read_csv()."),
             p("Transform: removed 1 row with missing names, songs with a length or tempo of 0,
               and 16,020 songs with a popularity of 0 (16,173 rows in total), then removed
               274 duplicate rows (97,553 songs remain). Converted song length to minutes,
               grouped 114 genres into 10 genre families, and matched regional genres to a country."),
             p("Load: saved the clean data as CSV files, loaded it into MySQL, and uploaded it to GitHub."),
             p("Analysis: compared average popularity across genre families and used correlation
               to measure how each song feature relates to popularity."),
             
             h4("Limitations"),
             p("The dataset was last updated on Kaggle about 4 years ago (around 2022), so popularity
               scores reflect that time and newer songs are not included."),
             p("Popularity is Spotify's own 0-100 score and depends on how recently a song was played."),
             p("The dataset has about 1,000 songs per genre, so it does not show how common each genre is on Spotify."),
             p("The same song can be listed under more than one genre."),
             p("The map only covers 17 countries whose regional genres are in the data."),
             p("The Kaggle page describes 125 genres, but the file contains 114."),
             p("Songs with a popularity of 0 were removed because they likely have no recent
               plays rather than being unpopular. This removed about 14% of the data."),
             p("Each genre family combines several subgenres, so some relationships may partly
               reflect differences between subgenres. For example, less danceable extreme metal
               genres are also less popular, which strengthens Metal's danceability result."),
             p("Correlations are weak, so other factors (such as artist fame) likely matter more for popularity.")
    )
  )
)


# -------
# SERVER
# -------

server <- function(input, output) {
  
  output$map0 <- renderLeaflet({
    leaflet(map_data) |>
      addTiles() |>
      addCircleMarkers(lng = ~longitude,
                       lat = ~latitude,
                       radius = ~mean_popularity / 2,
                       popup = ~paste(genre_country, "average popularity:", mean_popularity))
  })
  
  # Data Explorer (song table)
  output$table0 <- renderDT({
    songs <- spotify_clean |>
      filter(genre_family %in% input$family0,
             popularity >= input$popularity0[1],
             popularity <= input$popularity0[2])
    
    if (input$artist0 != "") {
      songs <- filter(songs, str_detect(toupper(artists), toupper(input$artist0)))
    }
    if (input$explicit0 == "Explicit only") {
      songs <- filter(songs, explicit == TRUE)
    }
    if (input$explicit0 == "Clean only") {
      songs <- filter(songs, explicit == FALSE)
    }
    
    songs |>
      select(track_name, artists, track_genre, genre_family, popularity,
             danceability, energy, valence, explicit) |>
      arrange(desc(popularity))
  })
  
  # Results: Plot 1 (scatter plot for 1 genre family)
  output$scatter0 <- renderPlot({
    songs <- filter(spotify_clean, genre_family == input$family1)
    songs$feature_value <- songs[[input$feature0]]   # user-selected feature
    
    ggplot(songs) +
      geom_point(mapping = aes(x = feature_value, y = popularity),
                 color = "#1DB954", alpha = 0.2) +
      geom_smooth(mapping = aes(x = feature_value, y = popularity),
                  method = "lm", se = FALSE, color = "#13294B", linewidth = 0.7) +      labs(title = paste("Popularity vs", input$feature0, "for", input$family1, "songs"),
           x = input$feature0, y = "Popularity") +
      theme(panel.background = element_blank(),
            panel.grid = element_line(color = "gray", linetype = 3))
  })
  
  output$scatter_summary0 <- renderText({
    songs <- filter(spotify_clean, genre_family == input$family1)
    r <- round(cor(songs[[input$feature0]], songs$popularity), 3)
    paste("Correlation between", input$feature0, "and popularity for",
          input$family1, "songs:", r)
  })
  
  # Results: Plot 2 (correlation for every genre family)
  output$bar0 <- renderPlot({
    songs <- spotify_clean
    songs$feature_value <- songs[[input$feature0]]
    
    cor_data <- songs |>
      group_by(genre_family) |>
      summarize(correlation = round(cor(feature_value, popularity), 3))
    
    ggplot(cor_data) +
      geom_col(mapping = aes(x = genre_family, y = correlation), fill = "lightgray") +
      geom_col(data = filter(cor_data, genre_family == input$family1),
               mapping = aes(x = genre_family, y = correlation), fill = "#1DB954") +
      coord_flip() +
      labs(title = paste("Correlation of", input$feature0, "with popularity"),
           subtitle = paste("Green bar =", input$family1, "(the genre family in Plot 1)"),
           x = "", y = "Correlation (-1 to 1)") +
      theme(panel.background = element_blank(),
            panel.grid = element_line(color = "gray", linetype = 3))
  })
  
  output$bar_summary0 <- renderText({
    songs <- spotify_clean
    songs$feature_value <- songs[[input$feature0]]
    
    cor_data <- songs |>
      group_by(genre_family) |>
      summarize(correlation = round(cor(feature_value, popularity), 3)) |>
      arrange(desc(correlation))
    
    paste("Higher", input$feature0, "helps popularity most in",
          cor_data$genre_family[1], "(", cor_data$correlation[1], ")",
          "and hurts it most in", cor_data$genre_family[nrow(cor_data)],
          "(", cor_data$correlation[nrow(cor_data)], ").")
  })
  
  # Results: Table 2 (genre family summary)
  output$table1 <- renderDT({
    genre_family_summary
  })
}


# -------
# RUN APP
# -------
shinyApp(ui = ui, server = server)