build_spectrogram <- function(data, 
                              range = 3,
                              output_dir = "spectrograms",
                              temp_dir = tempdir(),
                              video_width = 1280,
                              video_height = 720,
                              video_res = 144,
                              overwrite = FALSE,
                              verbose = TRUE) {
  
  # Validierung ----
  required_cols <- c("time_stamp", "fk_plots_id", "begin_time_s", 
                     "path", "art_to_check", "confidence")
  
  missing_cols <- setdiff(required_cols, names(data))
  if (length(missing_cols) > 0) {
    stop("Fehlende Spalten: ", paste(missing_cols, collapse = ", "))
  }
  
  # Output-Verzeichnis erstellen
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
    if (verbose) message("✓ Output-Verzeichnis erstellt: ", output_dir)
  }
  
  # Daten vorbereiten ----
  if (verbose) message("Bereite Daten vor...")
  
  data_processed <- data %>% 
    # Eindeutige ID für jeden Clip erstellen
    group_by(time_stamp, fk_plots_id, begin_time_s) %>% 
    mutate(id_seq = cur_group_id()) %>% 
    ungroup() %>%
    
    # Zeitbereich anpassen
    mutate(
      begin_time_s = pmax(0, begin_time_s - range),  # Nicht negativ!
      total_time = (range * 2) + 3
    ) %>%
    
    # Nach art_to_check sortieren (ähnliche Arten zusammen)
    arrange(art_to_check, id_seq) %>% 
    group_by(art_to_check, id_seq) %>% 
    mutate(id_seq = cur_group_id()) %>%
    ungroup()
  
  # Clips extrahieren (distinct)
  data_clips <- data_processed %>% 
    select(id_seq, begin_time_s, path, total_time, time_stamp) %>% 
    distinct(id_seq, .keep_all = TRUE)
  
  if (verbose) {
    message("✓ ", nrow(data_clips), " Clips zu verarbeiten")
  }
  
  # Progress Bar
  if (verbose) pb <- txtProgressBar(min = 0, max = nrow(data_clips), style = 3)
  
  # Clips verarbeiten ----
  errors <- list()
  
  for (i in seq_len(nrow(data_clips))) {
    clip <- data_clips[i, ]
    output_file <- file.path(output_dir, paste0(clip$id_seq, ".mp4"))
    
    # Überspringen wenn existiert und nicht überschreiben
    if (file.exists(output_file) && !overwrite) {
      if (verbose) setTxtProgressBar(pb, i)
      next
    }
    
    # Temporäre Audio-Datei
    temp_audio <- file.path(temp_dir, paste0("temp_", clip$id_seq, ".mp3"))
    
    tryCatch({
      # Prüfe ob Quell-Datei existiert
      if (!file.exists(clip$path)) {
        stop("Quell-Datei nicht gefunden: ", clip$path)
      }
      
      # 1. Audio-Abschnitt extrahieren
      av::av_audio_convert(
        audio = clip$path,
        output = temp_audio,
        start_time = clip$begin_time_s,
        total_time = clip$total_time,
        verbose = FALSE
      )
      
      # 2. Spektrogramm-Video erstellen
      av::av_spectrogram_video(
        audio = temp_audio,
        output = output_file,
        width = video_width,
        height = video_height,
        res = video_res,
        verbose = FALSE
      )
      
      # 3. Temp-Datei löschen
      if (file.exists(temp_audio)) {
        file.remove(temp_audio)
      }
      
    }, error = function(e) {
      errors[[length(errors) + 1]] <<- list(
        id = clip$id_seq,
        path = clip$path,
        error = e$message
      )
      
      if (verbose) {
        message("\n✗ Fehler bei ID ", clip$id_seq, ": ", e$message)
      }
    })
    
    # Progress aktualisieren
    if (verbose) setTxtProgressBar(pb, i)
  }
  
  if (verbose) {
    close(pb)
    message("\n✓ Fertig!")
    
    if (length(errors) > 0) {
      message("⚠ ", length(errors), " Fehler aufgetreten")
      message("Details siehe return value $errors")
    }
  }
  
  # Metadaten speichern ----
  metadata_file <- file.path(output_dir, "metadata.csv")
  readr::write_csv(data_processed, metadata_file)
  
  if (verbose) {
    message("✓ Metadaten gespeichert: ", metadata_file)
  }
  
  # Rückgabe ----
  result <- list(
    data = data_processed,
    clips_created = sum(file.exists(file.path(output_dir, paste0(data_clips$id_seq, ".mp4")))),
    clips_total = nrow(data_clips),
    errors = if (length(errors) > 0) errors else NULL,
    output_dir = output_dir
  )
  
  return(result)
}