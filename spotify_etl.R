# STAT 440 Final Portfolio: ETL Script
# Asher Kim
# What makes a song popular, and does it depend on genre?

library(tidyverse)
library(DBI)

# -------
# EXTRACT
# -------

spotify_data <- read_csv("https://raw.githubusercontent.com/Raodame/stat440-spotify-portfolio/refs/heads/main/spotify_data.csv")

dim(spotify_data)       # rows and columns
names(spotify_data)     # column names
summary(spotify_data)   # each column (including NA counts)

# -------
# TRANSFORM
# -------

# Step 1: remove index column, missing names, 0 length/tempo, and 0 popularity
# (popularity 0 likely means not rated, since those songs sit apart from the rest)
sum(spotify_data$popularity == 0)   # songs with popularity 0

spotify_data2 <- spotify_data |>
  select(-`...1`) |>
  drop_na(artists, track_name) |>
  filter(duration_ms > 0, tempo > 0) |>
  filter(popularity > 0)

nrow(spotify_data) - nrow(spotify_data2)   # rows removed in step 1

# Step 2: remove duplicates (same song listed twice in the same genre)
spotify_data3 <- spotify_data2 |>
  distinct(track_id, track_genre, .keep_all = TRUE)

nrow(spotify_data2) - nrow(spotify_data3)   # duplicates removed

# Step 3: song length in minutes (from milliseconds)
spotify_data4 <- spotify_data3 |>
  mutate(duration_min = round(duration_ms / 60000, 2))

# Step 4: group 114 genres into 10 genre families
spotify_data5 <- spotify_data4 |>
  mutate(genre_family = case_when(
    track_genre %in% c("pop", "indie-pop", "power-pop", "synth-pop", "pop-film",
                       "k-pop", "j-pop", "j-idol", "cantopop", "mandopop") ~ "Pop",
    track_genre %in% c("rock", "alt-rock", "alternative", "hard-rock", "psych-rock",
                       "punk", "punk-rock", "grunge", "rock-n-roll", "rockabilly",
                       "j-rock", "emo", "goth", "indie", "guitar") ~ "Rock",
    track_genre %in% c("metal", "heavy-metal", "black-metal", "death-metal",
                       "metalcore", "grindcore", "hardcore", "industrial") ~ "Metal",
    track_genre %in% c("edm", "electro", "electronic", "house", "deep-house",
                       "progressive-house", "chicago-house", "techno", "detroit-techno",
                       "minimal-techno", "trance", "dubstep", "drum-and-bass",
                       "breakbeat", "garage", "hardstyle", "idm", "club", "dance",
                       "j-dance", "disco", "party", "dub", "trip-hop") ~ "Electronic/Dance",
    track_genre %in% c("hip-hop", "r-n-b", "soul", "funk", "groove", "gospel") ~ "Hip-Hop/R&B/Soul",
    track_genre %in% c("latin", "latino", "reggaeton", "salsa", "samba", "tango",
                       "forro", "pagode", "sertanejo", "mpb", "brazil", "spanish") ~ "Latin",
    track_genre %in% c("country", "bluegrass", "honky-tonk", "folk",
                       "singer-songwriter", "songwriter", "acoustic") ~ "Country/Folk",
    track_genre %in% c("jazz", "blues", "classical", "opera", "piano",
                       "new-age", "ambient") ~ "Jazz/Blues/Classical",
    track_genre %in% c("afrobeat", "dancehall", "reggae", "ska", "indian", "iranian",
                       "malay", "turkish", "world-music", "british", "french",
                       "german", "swedish", "anime") ~ "World/Regional",
    .default = "Mood/Other"))

count(spotify_data5, genre_family)   # check every genre has a family

# Step 5: match regional genres to a country (for the map)
spotify_clean <- spotify_data5 |>
  mutate(genre_country = case_when(
    track_genre %in% c("brazil", "forro", "mpb", "pagode", "samba", "sertanejo") ~ "Brazil",
    track_genre %in% c("j-pop", "j-rock", "j-idol", "j-dance", "anime") ~ "Japan",
    track_genre %in% c("country", "bluegrass", "honky-tonk",
                       "chicago-house", "detroit-techno") ~ "United States of America",
    track_genre %in% c("reggae", "dancehall", "ska") ~ "Jamaica",
    track_genre == "k-pop" ~ "South Korea",
    track_genre == "british" ~ "United Kingdom",
    track_genre == "french" ~ "France",
    track_genre == "german" ~ "Germany",
    track_genre == "spanish" ~ "Spain",
    track_genre == "swedish" ~ "Sweden",
    track_genre == "indian" ~ "India",
    track_genre == "iranian" ~ "Iran",
    track_genre == "turkish" ~ "Turkey",
    track_genre == "malay" ~ "Malaysia",
    track_genre == "tango" ~ "Argentina",
    track_genre == "afrobeat" ~ "Nigeria",
    track_genre == "reggaeton" ~ "Puerto Rico",
    .default = NA))

count(spotify_clean, genre_country)

# Step 6: summary for each genre family
genre_family_summary <- spotify_clean |>
  group_by(genre_family) |>
  summarize(n_tracks = n(),
            mean_popularity = round(mean(popularity), 1),
            mean_danceability = round(mean(danceability), 3),
            mean_energy = round(mean(energy), 3),
            mean_valence = round(mean(valence), 3),
            percent_explicit = round(100 * sum(explicit) / n(), 1)) |>
  arrange(desc(mean_popularity))

genre_family_summary

# Step 7: summary for each map country
country_summary <- spotify_clean |>
  drop_na(genre_country) |>
  group_by(genre_country) |>
  summarize(n_tracks = n(),
            mean_popularity = round(mean(popularity), 1),
            mean_danceability = round(mean(danceability), 3),
            mean_energy = round(mean(energy), 3),
            mean_valence = round(mean(valence), 3))

country_summary

# Step 8: correlation of each song feature with popularity (-1 to 1)
# (keep each song once, since some songs are in more than 1 genre)
spotify_unique <- spotify_clean |>
  distinct(track_id, .keep_all = TRUE)

spotify_unique |>
  summarize(danceability = cor(danceability, popularity),
            energy = cor(energy, popularity),
            valence = cor(valence, popularity),
            acousticness = cor(acousticness, popularity),
            instrumentalness = cor(instrumentalness, popularity),
            speechiness = cor(speechiness, popularity),
            loudness = cor(loudness, popularity),
            duration_min = cor(duration_min, popularity)) |>
  print(width = Inf)

# Step 9: correlation of each song feature with popularity, by genre family
spotify_clean |>
  group_by(genre_family) |>
  summarize(danceability = round(cor(danceability, popularity), 3),
            energy = round(cor(energy, popularity), 3),
            valence = round(cor(valence, popularity), 3),
            acousticness = round(cor(acousticness, popularity), 3)) |>
  print(width = Inf)

# -------
# LOAD
# -------

# Step 1: save clean data as CSV files (then upload to GitHub)
write_csv(spotify_clean, "spotify_clean.csv")
write_csv(genre_family_summary, "spotify_genre_family_summary.csv")
write_csv(country_summary, "spotify_country_summary.csv")

# Step 2: load clean data into the sakila database (MySQL)
# (password from .Renviron)

# no MYSQL_PASSWORD for confidentiality purposes

con <- dbConnect(
  drv = RMariaDB::MariaDB(),
  user = "root",
  password = Sys.getenv("MYSQL_PASSWORD"),
  host = "localhost",
  dbname = "sakila")

dbWriteTable(con, "spotify_tracks", spotify_clean, overwrite = TRUE)
dbListTables(con)

# SQL check: average popularity for each genre family
dbGetQuery(con, '
SELECT genre_family, COUNT(*) AS n_tracks, ROUND(AVG(popularity), 1) AS mean_popularity
FROM spotify_tracks
GROUP BY genre_family
ORDER BY mean_popularity DESC
;')

dbDisconnect(con)