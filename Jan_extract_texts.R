#####################  Extract text from downloaded pdfs  ######################
##############################  Jan Bohnenstengel  #############################

# Setup ------------------------------------------------------------------------
librarian::shelf(pdftools, dplyr, stringr, purrr)


# Extracting full texts from pdfs ----------------------------------------------

## Specify pdf directories and files -------------------------------------------
pdf_dir <- "Seminar_FDI_Project/pdfs"
pdf_files <- list.files(pdf_dir, pattern = "\\.pdf$", full.names = TRUE)

## Create an extract pdf function ----------------------------------------------
extract_pdf_data_text <- function(file) {
  tryCatch({
    text_data <- pdf_data(file)
    
    # Combine all pages into a single string
    text <- sapply(text_data, function(page) paste(page$text, collapse = " "))
    text <- paste(text, collapse = "\n") |> str_squish()
    
    # Normalize accented characters to ASCII (e.g., Š -> S, ć -> c), (slavic names)
    text <- iconv(text, from = "", to = "ASCII//TRANSLIT")
    
    # Skip tiny/invalid files
    if (nchar(text) < 100) return(NA_character_)
    
    return(text)
  }, error = function(e) {
    message("Error reading ", basename(file), ": ", e$message)
    return(NA_character_)
  })
}

## Apply function to list of all pdf filenames ---------------------------------
pdf_texts <- lapply(pdf_files, extract_pdf_data_text)

## Combine into a dataframe ----------------------------------------------------
pdf_df <- data.frame(
  file = basename(pdf_files),
  text = unlist(pdf_texts),
  stringsAsFactors = FALSE
)

sum(apply(pdf_df, 1, function(row) any(is.na(row))))


# Merge texts with metadata from webscraping -----------------------------------

if (file.exists("speech_data_alt_links_incl_pdfpaths.rds")) {
  load("speech_data_alt_links_incl_pdfpaths.rds")
  
  meeting_df <- meeting_df |>
    mutate(file = paste0(gsub("/", "_", meeting_record), ".pdf"))
  
  pdf_df <- pdf_df |>
    left_join(meeting_df, by = "file")
}

save(pdf_df, file = "data/un_meetings_texts_extracted.RData")
write.csv(pdf_df, "data/un_meetings_texts_extracted.csv", row.names = FALSE)

cat("Extracted text from", sum(!is.na(pdf_df$text)), "PDFs\n")

### ------- STEP 3 - PREPARE SPEAKER INFORMATION ------- ###

# Only keeps the last name (first word) and disregards any titles from the scraped information
extract_speaker_name <- function(title) {
  title |>
    str_split(",") |>
    sapply(`[`, 1) |>
    str_remove_all("\\b(Mr\\.|Mrs\\.|Ms\\.|Miss|Dr\\.|Sir)\\b") |>
    str_remove_all("[[:punct:]]") |>
    str_squish()
}

# Apply to all titles in all_df
all_df <- all_df |>
  mutate(speaker = extract_speaker_name(title))

### ------- STEP 4 - APPEND MEETING TEXTS FOR EACH RECORD ------- ###

get_meeting_text <- function(record) {
  matched <- pdf_df |> filter(meeting_record == record)
  if (nrow(matched) == 0) return(NA_character_)
  matched$text[1]
}

### ------- STEP 5 - EXTRACT INDIVIDUAL SPEECH TEXTS ------- ###

extract_speech <- function(text, speaker) {
  # Normalize to ASCII to handle accents (e.g., Š → S, ć → c), important for slavic languages
  text_norm    <- iconv(text,    from = "", to = "ASCII//TRANSLIT")
  speaker_norm <- iconv(speaker, from = "", to = "ASCII//TRANSLIT")
  txt <- gsub("\\s+", " ", text_norm)
  
  # Main regex: match from "<title> <speaker>:" up to the next speaker cue
  pattern <- paste0(
    "(?is)",
    "\\b(?:Mr\\.|Mrs\\.|Ms\\.|Judge|Ambassador|His Excellency|Her Excellency)?\\s*",
    speaker_norm,
    "\\s*:\\s*",
    "(.*?)",
    "(?=(?:Mr\\.|Mrs\\.|Ms\\.|Judge|Ambassador|The President|His Excellency|Her Excellency|Lord)\\s[^:]{0,50}:)"
  )
  
  m <- stringr::str_match(txt, pattern)
  
  # Fallback 1: if nothing found, try start-of-text version
  if (is.na(m[1,2])) {
    pattern_start <- paste0("(?is)", speaker_norm, "\\s*:\\s*(.*)")
    m <- stringr::str_match(txt, pattern_start)
  }
  
  # Fallback 2: retry with Š instead of S (common OCR issue)
  if (is.na(m[1,2]) && grepl("^S", speaker_norm, ignore.case = TRUE)) {
    speaker_alt <- sub("^S", "Š", speaker_norm, ignore.case = TRUE)
    pattern_alt <- paste0(
      "(?is)",
      "\\b(?:Mr\\.|Mrs\\.|Ms\\.|Judge|Ambassador|His Excellency|Her Excellency)?\\s*",
      speaker_alt,
      "\\s*:\\s*",
      "(.*?)",
      "(?=(?:Mr\\.|Mrs\\.|Ms\\.|Judge|Ambassador|The President|His Excellency|Her Excellency|Lord)\\s[^:]{0,50}:)"
    )
    m <- stringr::str_match(txt, pattern_alt)
  }
  
  if (is.na(m[1,2])) return(NA_character_)
  stringr::str_squish(m[1,2])
}


# Apply to all speeches 
all_df <- all_df |>
  rowwise() |>
  mutate(
    meeting_text = get_meeting_text(meeting_record),
    speech_text  = if (!is.na(meeting_text))
      extract_speech(meeting_text, speaker)
    else NA_character_
  ) |>
  ungroup()

# Save data
save(all_df, file = "data/un_speeches_extracted.RData")
write.csv(all_df, "data/un_speeches_extracted.csv", row.names = FALSE)

# Show results
cat("Extracted speeches for", sum(!is.na(all_df$speech_text)), 
    "of", nrow(all_df), "entries\n")