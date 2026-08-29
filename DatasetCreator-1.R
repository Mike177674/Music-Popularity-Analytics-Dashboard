library(shiny)
library(tidyverse)
library(plotly)

songs = read_csv("~/Desktop/Stat436_Project/dataset.csv")

# Tab 1 Dataset
write_csv(songs, "~/Desktop/Stat436_Project/tab1_df.csv")


# Tab 2 Dataset

feature_cols = c("danceability", "energy", "loudness", "speechiness", "acousticness", 
                 "instrumentalness", "liveness", "valence", "tempo")

tab_2 = songs %>%
  mutate(popularity = 
           as.numeric(scale(`weeks-on-board`)) + 
           as.numeric(scale(-`peak-rank`)), 
         across(all_of(feature_cols), ~ as.numeric(scale(.x)))
  )


tab2_df = tab_2 %>%
  select(popularity, release_year, all_of(feature_cols)) %>%
  pivot_longer(
    cols = feature_cols,
    names_to = "feature", values_to = "score"
  )

write_csv(tab2_df, "~/Desktop/Stat436_Project/tab2_df.csv")



# Tab 3 Dataset

love_kw <- c(
  "love","lover","lovin","heart","kiss","together","forever","baby",
  "darlin","romance","adore","beautiful","sweetheart","my girl","my man",
  "crush","romantic","crazy in love","falling for","in love","affection"
)

heartbreak_kw <- c(
  "heartbreak","broke","broken","break up","breakup","tears","lonely",
  "cry","crying","sad","without you","missing you","hurt","goodbye",
  "gone","apart","regret","left me","lost you","goodbyes","pain","empty", "bohemian", "train food"
)

movingon_kw <- c(
  "move on","moving on","better off","over you","let go","starting over",
  "new me","i’m fine","im fine","healed","free again","recovery","growth",
  "new life","done with you","clean slate", "be alright"
)

party_kw <- c(
  "party","dance","club","tonight","friday","saturday","dancefloor",
  "remix","anthem","turn up","lit","vibe","vibes","whoopty","drunk",
  "bottle","shots","celebrate","dj","bass","night","disco","groove", "ice"
)

revenge_kw <- c(
  "hate","savage","kill","enemy","mad","angry","revenge","diss","beef",
  "shots fired","ruin","payback","fight","war","destroy","betray","burn"
)

empower_kw <- c(
  "queen","king","boss","power","strong","confidence","win","winning",
  "fighter","unstoppable","champion","independent","rise","own it",
  "control","fearless","proud","bold","courage","badass","slay", "big gangsta", "you say"
)

soft_kw <- c(
  "soft","slow","tender","gentle","quiet","calm","whisper","delicate",
  "emotional","sentimental","lullaby","soothing","melancholy","dream",
  "acoustic","sad song","slow song","mellow","comfort","warm"
)

chill_kw <- c(
  "chill","vibes","relax","easy","breeze","flow","sunday","coast",
  "mood","peace","lofi","cool","easygoing","laid back","lazy","cruise", "whoa"
)


assign_theme <- function(title, artist, dance, energy, valence, liveness, acousticness) {
  
  t <- str_to_lower(title %||% "")
  a <- str_to_lower(artist %||% "")
  
  # method 1: song title function ----------------------------------------
  if (str_detect(t, str_c(love_kw, collapse="|")))         return("Love")
  if (str_detect(t, str_c(heartbreak_kw, collapse="|")))  return("Heartbreak")
  if (str_detect(t, str_c(movingon_kw, collapse="|")))    return("Moving On")
  if (str_detect(t, str_c(party_kw, collapse="|")))       return("Party/Vibes")
  if (str_detect(t, str_c(revenge_kw, collapse="|")))     return("Revenge/Anger")
  if (str_detect(t, str_c(empower_kw, collapse="|")))     return("Empowerment")
  if (str_detect(t, str_c(soft_kw, collapse="|")))        return("Soft/Emotional")
  if (str_detect(t, str_c(chill_kw, collapse="|")))       return("Chill")
  
  # method 2: artist heuristic --------------------------------------------
  if (a %in% c("the weeknd","drake","rihanna","dua lipa","doja cat",
               "kesha","pitbull","bad bunny","usher","chris brown"))
    return("Party/Vibes")
  
  if (a %in% c("luke combs","kenny chesney","morgan wallen","dan + shay",
               "zach bryan","taylor swift","olivia rodrigo", "dean lewis"))
    return("Heartbreak")
  
  if (a %in% c("adele","tate mcrae","billie eilish","giveon","lewis capaldi",
               "ritt momney","harry styles","frank ocean","sza", "john mayer"))
    return("Soft/Emotional")
  
  if (a %in% c("megan thee stallion","cardi b","saweetie","nicki minaj","beyonce", "lauren daigle"))
    return("Empowerment")
  
  if (a %in% c("jack johnson","post malone","khalid","vance joy","lauv","vedo"))
    return("Chill")
  
  # method 3: audio feature  ------------------------------------------
  if (!is.na(dance) && !is.na(energy) && !is.na(valence)) {
    
    # Party/Vibes: high dance & energy
    if (dance > 0.6 & energy > 0.6)
      return("Party/Vibes")
    
    # Empowerment: high energy + positive valence + low acousticness
    if (energy > 0.7 & valence > 0.5 & acousticness < 0.4)
      return("Empowerment")
    
    # Love: mid-high valence & mid-high danceability
    if (valence > 0.45 & dance > 0.4)
      return("Love")
    
    # Heartbreak: low valence, mid energy (catches "So Done", "Everywhere But On")
    if (valence < 0.4 & energy > 0.45 & acousticness < 0.5)
      return("Heartbreak")
    
    # Soft/Emotional: calm and acoustic
    if (energy < 0.4 & acousticness > 0.4)
      return("Soft/Emotional")
    
    # Moving On: balanced, optimistic tone
    if (valence >= 0.4 & valence <= 0.6 & energy > 0.5)
      return("Moving On")
    
    # Chill: relaxed, mid-valence, low-energy groove
    if (valence >= 0.35 & valence <= 0.6 & energy <= 0.5 & dance >= 0.3)
      return("Chill")
  }
  
  # method 4: default -------------------------------------------------------
  return("Other")
}


df_genre = songs %>%
  mutate(
    genre = pmap_chr(
      list(
        clean_title,
        clean_artist,
        danceability,
        energy,
        valence,
        liveness,
        acousticness
      ),
      assign_theme
    )
  )

df_genre <- df_genre %>% 
  rename(
    Theme = genre,
    PeakRank = `peak-rank`,        
    WeeksOnBoard = `weeks-on-board`
  )

# Base Aggregation: Summarize each unique song's metrics (done once)

base_song_metrics <- df_genre %>%
  filter(!is.na(Theme), Theme != "", !is.na(id)) %>%
  group_by(id) %>%
  summarise(
    first_chart_year = min(chart_year, na.rm = TRUE),
    Theme = first(Theme),
    song = first(song),
    artist = first(artist),
    best_peak_rank = min(PeakRank, na.rm = TRUE),
    max_weeks_on_board = max(WeeksOnBoard, na.rm = TRUE),
    .groups = 'drop'
  )


write_csv(base_song_metrics, "~/Desktop/Stat436_Project/tab3_df.csv")



# Tab 4 Dataset
tab4_df = songs %>% 
  mutate(date = as.Date(date)) |>
  filter(!is.na(date))

if (!"rank" %in% names(df) && "peak.rank" %in% names(df)) {
  tab4_df <- mutate(df, rank = peak.rank)
}

tab4_df <- filter(df, !is.na(rank))

if (!"genre" %in% names(tab4_df)) {
  tab4_df <- tab4_df |>
    mutate(
      artist_lower = tolower(clean_artist),
      genre = case_when(
        str_detect(artist_lower, "morgan wallen|luke bryan|luke combs|jason aldean|kip moore|kenny chesney|blake shelton|zac brown|thomas rhett|carrie underwood|miranda lambert") ~ "Country",
        str_detect(artist_lower, "drake|dababy|lil |kendrick|cardi b|travis scott|future|kanye|nicki minaj|post malone|21 savage|megan thee stallion|jay-z|offset|quavo|big sean") ~ "Hip-Hop / Rap",
        str_detect(artist_lower, "bad bunny|j balvin|karol g|maluma|ozuna|rosalia|becky g|enrique iglesias|camila cabello|luis fonsi") ~ "Latin",
        str_detect(artist_lower, "imagine dragons|twenty one pilots|foo fighters|metallica|green day|paramore|linkin park|maneskin|fall out boy") ~ "Rock",
        str_detect(artist_lower, "bts|blackpink|twice|seventeen|stray kids|nct|newjeans|ateez") ~ "K-Pop",
        str_detect(song, regex("christmas|holiday|santa|snow|xmas|noel", ignore_case = TRUE)) ~ "Holiday",
        TRUE ~ "Pop / Other"
      )
    ) |>
    select(-artist_lower)
}
write_csv(tab4_df, "~/Desktop/Stat436_Project/tab4_df.csv")


