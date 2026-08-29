# 🎵 Music Popularity Analytics Dashboard

An interactive R Shiny dashboard exploring how audio features, genres, and lyrical themes have shaped song popularity on the Billboard Hot 100 over six decades (1958–2021).

**[View the live app →](https://noahkornfeld.shinyapps.io/Stat436_Project/)**

---

## Overview

From Beethoven to The Beatles, music has been around for centuries, making history and inspiring generations. Though as we move through time, the way we experience and analyze music has evolved drastically. This project combines Billboard chart data with Spotify audio features to explore *why* certain songs become popular, and how those patterns have shifted over time.

Built for a broad audience (not just musicians or data scientists), the dashboard includes contextual explanations of audio features like valence, tempo, and danceability so users with no prior music-analytics background can explore the data meaningfully.

### Key Questions Explored
- Which audio features most strongly influence song popularity?
- Have popular audio feature values changed over time?
- How has genre and thematic popularity shifted across decades?
- How long do songs stay popular, and has that changed?

## Data Sources

- **[Billboard "The Hot 100" Songs](https://www.kaggle.com/datasets/dhruvildave/billboard-the-hot-100-songs)** (1958–2021) — chart rankings and weeks-on-chart data
- **[Spotify 1.2M Songs](https://www.kaggle.com/datasets/rodolfofigueroa/spotify-12m-songs)** — audio feature metadata (danceability, valence, loudness, energy, tempo, etc.)

The two datasets were joined to create a comprehensive dataset combining chart performance with audio characteristics for every Billboard Hot 100 entry.

## Dashboard Features

| Visualization | Description |
|---|---|
| **Audio Features Over Time** | Interactive scatter plot tracking average audio features (danceability, valence, loudness, etc.) of top songs by week/month/year, with hover details |
| **Song Feature Popularity** | GAM-smoothed trend lines showing how feature values relate to a computed popularity score, filterable by year range and feature |
| **Theme Evolution** | Stacked dot plot showing when songs within a lyrical/mood theme (e.g., Heartbreak, Soft/Emotional) entered the charts over time |
| **Rank Progression** | Dual heatmap + bubble plot views of chart longevity — tracking both peak intensity and overall time-on-chart per song |

## My Contribution

I designed and built the **Audio Features Over Time** visualization — an interactive scatter plot depicting the relationship between audio features and popularity over time, with:
- Dynamic feature selection (danceability, valence, loudness, tempo, etc.)
- Adjustable time aggregation (weekly/monthly/yearly)
- Hover tooltips showing date and song count per data point
- Color encoding for song volume per time period

I also contributed to the group's literature review of prior work in music-trend visualization and hit-prediction modeling, and collaborated on data wrangling to merge the Billboard and Spotify datasets.

## Tech Stack

- **R** — core data processing and analysis
- **R Shiny** — interactive web application framework
- **ggplot2** — data visualization
- **Data wrangling**: joining/cleaning Billboard chart data with Spotify audio feature metadata

## Team

Group 5 — Taylor Wilmot, Noah Kornfeld, Michal Czaja, Madalynn Ernster, Rita Veseli
*(STAT 436 course project)*
