# title: "Midterm 2"
# author: "Jack Danko"
# date: "2025-11-17"
library(tidyverse)     
library(sf)         
library(rnaturalearth)  
library(rnaturalearthdata)
library(viridis) 
library(gridExtra)    

options(scipen = 999)

# Problem 1

prod_url <- "https://raw.githubusercontent.com/mahsaashouri/STA309-Dataset/main/Milk-Production-Consumption/milk-production-tonnes.csv"
cons_url <- "https://raw.githubusercontent.com/mahsaashouri/STA309-Dataset/main/Milk-Production-Consumption/per-capita-milk-consumption.csv"

prod <- read_csv(prod_url) %>% clean_names()
cons <- read_csv(cons_url) %>% clean_names()

prod2 <- prod %>%
  clean_names() %>%
  rename(
    country = entity,
    iso3 = code,
    production_tonnes = milk_production_tonnes
  ) %>%
  filter(!is.na(iso3))

cons2 <- cons %>%
  clean_names() %>%
  rename(
    country = entity,
    iso3 = code,
    percapita_kg = milk_consumption_kilograms_per_year_per_capita
  ) %>%
  filter(!is.na(iso3))

latest_year <- max(prod2$year, cons2$year, na.rm = TRUE)

world <- ne_countries(scale = "medium", returnclass = "sf")

prod_map <- prod2 %>%
  filter(year == latest_year) %>%
  select(iso3, production_tonnes)

map_prod <- world %>%
  left_join(prod_map, by = c("iso_a3" = "iso3"))

cons_map <- cons2 %>%
  filter(year == latest_year) %>%
  select(iso3, percapita_kg)

map_cons <- world %>%
  left_join(cons_map, by = c("iso_a3" = "iso3"))

p1 <- ggplot(map_prod) +
  geom_sf(aes(fill = production_tonnes)) +
  scale_fill_viridis(
    option = "magma",
    trans = "sqrt",
    na.value = "gray90"
  ) +
  theme_minimal() +
  labs(
    title = paste("Global Milk Production —", latest_year),
    subtitle = "Tonnes of milk produced",
    fill = "Tonnes"
  )

p2 <- ggplot(map_cons) +
  geom_sf(aes(fill = percapita_kg)) +
  scale_fill_viridis(
    option = "viridis",
    na.value = "grey90"
  ) +
  theme_minimal() +
  labs(
    title = paste("Per-Capita Milk Consumption —", latest_year),
    subtitle = "Kilograms per person per year",
    fill = "kg/person"
  )

global_prod_ts <- prod2 %>%
  group_by(year) %>%
  summarise(world_prod = sum(production_tonnes, na.rm = TRUE))

p3 <- ggplot(global_prod_ts, aes(year, world_prod / 1e6)) +
  geom_line(linewidth = 1, color = "black") +
  theme_minimal() +
  labs(
    title = "Global Milk Production Over Time",
    x = "Year",
    y = "Million Tonnes"
  )

global_cons_ts <- cons2 %>%
  group_by(year) %>%
  summarise(world_percap = mean(percapita_kg, na.rm = TRUE))

p4 <- ggplot(global_cons_ts, aes(year, world_percap)) +
  geom_line(size = 1, color = "blue") +
  theme_minimal() +
  labs(
    title = "Global Per-Capita Milk Consumption Over Time",
    x = "Year",
    y = "kg per person"
  )

join_latest <- prod2 %>%
  filter(year == latest_year & production_tonnes > 0) %>%
  select(iso3, country, production_tonnes) %>%
  inner_join(
    cons2 %>%
      filter(year == latest_year & percapita_kg > 0) %>%
      select(iso3, percapita_kg),
    by = "iso3"
  )


print(p1)
print(p2)
print(p3)
print(p4)

print(grid.arrange(p1, p2, p3, p4, ncol = 2))

# PROBLEM 2

library(tidyverse)
library(tidytext)
library(ggwordcloud)
library(patchwork)
library(RColorBrewer)

taylor_lyrics <- read_csv("taylor_swift_genius_data.csv")
glimpse(taylor_lyrics)

taylor_spotify <- read_csv("taylor_swift_spotify_data.csv")
taylor_spotify <- taylor_spotify %>% rename(Album.y = Album)

Taylor_Swift <- "Taylor Swift"
Fearless <- "Fearless"

tidy_lyrics <- taylor_lyrics %>%
  unnest_tokens(word, Lyrics)

stopwords <- get_stopwords()

nostop_tidy_lyrics <- tidy_lyrics %>%
  anti_join(stopwords, by = "word")

album_words <- nostop_tidy_lyrics %>%
  group_by(Album, word) %>%
  summarise(N = n(), .groups = "drop")

Taylor_Swift_Words <- album_words %>%
  filter(Album == Taylor_Swift) %>%
  arrange(desc(N)) %>%
  slice(1:100)

Fearless_Words <- album_words %>%
  filter(Album == Fearless) %>%
  arrange(desc(N)) %>%
  slice(1:100)

wordcloud_1 <- ggplot(Taylor_Swift_Words, aes(label = word, size = N)) +
  geom_text_wordcloud() +
  scale_size_area(max_size = 15) +
  theme_minimal() +
  labs(title = paste(Taylor_Swift, "Word Cloud"))

wordcloud_2 <- ggplot(Fearless_Words, aes(label = word, size = N)) +
  geom_text_wordcloud() +
  scale_size_area(max_size = 15) +
  theme_minimal() +
  labs(title = paste(Fearless, "Word Cloud"))

wordcloud_1
wordcloud_2

word_sentiments <- get_sentiments("bing")

album_sentiments <- nostop_tidy_lyrics %>%
  inner_join(word_sentiments, by = "word")

album_sentiments_summary <- album_sentiments %>%
  filter(Album %in% c(Taylor_Swift, Fearless)) %>%
  group_by(Album, sentiment) %>%
  summarise(N = n(), .groups = "drop")

sentiment_bar <- ggplot(album_sentiments_summary, aes(x = Album, y = N, fill = sentiment)) +
  geom_col(position = "fill") +
  scale_fill_brewer(palette = "RdBu") +
  labs(title = "Comparison of Sentiment", subtitle = "Proportion of Positive and Negative Words") +
  theme_minimal()

song_sentiment <- album_sentiments %>%
  group_by(`Song Name`, Album) %>%
  summarise(
    positive = sum(sentiment == "positive"),
    negative = sum(sentiment == "negative"),
    sentiment_score = positive - negative,
    .groups = "drop"
  )

spotify_sentiments <- taylor_spotify %>%
  inner_join(song_sentiment, by = "Song Name")

tempo_plot <- ggplot(spotify_sentiments, aes(x = Tempo, y = sentiment_score, color = Album.y)) +
  geom_point(alpha = 0.7) +
  theme_minimal() +
  labs(title = "Song Sentiment vs Tempo", x = "Tempo (BPM)", y = "Sentiment Score")

dance_plot <- ggplot(spotify_sentiments, aes(x = Danceability, y = sentiment_score, color = Album.y)) +
  geom_point(alpha = 0.7) +
  theme_minimal() +
  labs(title = "Sentiment vs Danceability", x = "Danceability", y = "Sentiment Score")

energy_plot <- ggplot(spotify_sentiments, aes(x = Energy, y = sentiment_score, color = Album.y)) +
  geom_point(alpha = 0.7) +
  theme_minimal() +
  labs(title = "Sentiment vs Energy", x = "Energy", y = "Sentiment Score")


sentiment_dashboard <- (sentiment_bar + tempo_plot + dance_plot + energy_plot) +
  plot_annotation(
    title = "Taylor Swift Analysis Dashboard",
    subtitle = "Sentiment and Musical Attributes Comparison Across Albums"
  )

sentiment_dashboard

