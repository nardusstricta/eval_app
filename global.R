# ============================================================================
# Bird Sound Verification App - Global Configuration
# ============================================================================

# Libraries ----
library(shiny)
library(video)
library(shinyWidgets)
library(readr)
library(dplyr)
library(DT)
library(shinymanager)

# Constants ----
AUDIO_DIR <- "data"
EXPORT_FILE <- "export.csv"
METADATA_FILE <- "metadata.csv"
SPECIES_FILE <- "arten_liste.csv"
COORDS_FILE <- "ffk_asf.csv"

# Load Species List ----
arten <- read_csv(SPECIES_FILE, show_col_types = FALSE) %>% 
  pull(art)

# Load Coordinates for Map Links ----
coords <- read_csv(COORDS_FILE, show_col_types = FALSE) %>% 
  mutate(url = paste0("https://www.google.com/maps/search/?api=1&query=", Y, ",", X)) %>% 
  select(id, url)

# Load Audio Files ----
addResourcePath("sample_audio", AUDIO_DIR)

audio_files <- data.frame(
  path = file.path("sample_audio", list.files(AUDIO_DIR, ".mp4$")),
  stringsAsFactors = FALSE
) %>%
  mutate(
    id_seq = stringi::stri_extract_first_regex(path, "[0-9]+"),
    id_numeric = as.numeric(id_seq)
  ) %>%
  arrange(id_numeric) %>%
  select(path, id_seq)

# Load Metadata ----
meta_data <- read_csv(METADATA_FILE, locale = locale(), show_col_types = FALSE) %>% 
  filter(!is.na(path)) %>% 
  select(
    prediction = art_deutsch, 
    start = begin_time_s, 
    end = end_time_s,
    species_to_check = art_to_check,
    time_stamp, 
    fk_plots_id,
    score = confidence, 
    id_seq
  ) %>% 
  mutate(
    id_seq = as.character(id_seq),
    plot_info = paste(fk_plots_id, format(time_stamp, tz = "Europe/Berlin"))
  ) %>% 
  left_join(audio_files, by = "id_seq") %>% 
  select(-time_stamp, -fk_plots_id)

# Load Previous Verifications ----
if (file.exists(EXPORT_FILE)) {
  temp_export <- read_csv(EXPORT_FILE, show_col_types = FALSE)
  
  if (nrow(temp_export) > 0) {
    temp_data <- temp_export %>%
      group_by(id_seq) %>% 
      slice_max(timestamp, n = 1, with_ties = FALSE) %>%
      ungroup() %>%
      mutate(id_seq = as.character(id_seq)) %>% 
      rename(prediction = verification)
    
    meta_data <- meta_data %>% 
      filter(!(id_seq %in% temp_data$id_seq)) %>% 
      bind_rows(temp_data)
  }
} else {
  # Create empty export file if it doesn't exist
  write_csv(
    data.frame(
      verification = character(0),
      id_seq = character(0),
      start = numeric(0),
      end = numeric(0),
      test_file = character(0),
      path = character(0),
      timestamp = character(0),
      verification_by = character(0),
      plot_info = character(0)
    ),
    EXPORT_FILE
  )
}

# Create Selection List for UI ----
mylist <- as.list(audio_files$path)
names(mylist) <- audio_files$id_seq

# Reactive Values ----
this_table <- reactiveValues(data = meta_data)

# User Credentials ----
credentials <- data.frame(
  user = c("Jan", "Fabi", "Vero", "Laura", "Gabriel"),
  password = c("FFK_2018"),
  stringsAsFactors = FALSE
)