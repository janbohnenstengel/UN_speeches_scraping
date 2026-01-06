#################  Scrape information and URLs of UN meetings  #################
##############################  Jan Bohnenstengel  #############################

# Setup ------------------------------------------------------------------------
rm(list = ls())

options(scipen = 999)

library(librarian)

librarian::shelf(rvest,
                 RSelenium,
                 httr,
                 stringr,
                 tidyverse,
                 readxl,
                 knitr,
                 pdftools)

# Start Selenium ---------------------------------------------------------------
ffPath <- "C:/Program Files/Mozilla Firefox/firefox.exe"

remDr <- remoteDriver(
  remoteServerAddr = "localhost",
  port = 4444L,
  browserName = "firefox",
  extraCapabilities = list(
    "moz:firefoxOptions" = list(
      binary = ffPath
    )
  )
)
remDr$open()
remDr$setWindowSize(700, 900) # IMPORTANT! Necessary to find the checkbox

query <- "former yugoslavia situation"
results_per_page <- 50
num_pages <- 10  # adjustable to go further

all_links <- list()

# Setting up website for scraping ----------------------------------------------

## Start from main search page -------------------------------------------------
base_url <- paste0(
  "https://digitallibrary.un.org/search?",
  "p=", URLencode(query),
  "&cc=Speeches&c=Speeches&ln=en"
)

remDr$navigate(base_url)
Sys.sleep(5)

## Open options menu and check box ---------------------------------------------
# (only needed once)
options_btn <- tryCatch(remDr$findElement("id", "search-options-button"), error = function(e) NULL)
if (!is.null(options_btn)) {
  options_btn$clickElement()
  Sys.sleep(4)
}

checkbox <- remDr$findElement("id", "mobilecheckbox1-fct__8-0")
if (!checkbox$isElementSelected()[[1]]) {
  checkbox$clickElement()
  Sys.sleep(4)  # wait for filtered results
}


#-------------------------------------------------------------------------------
# Get links for speech pages ---------------------------------------------------

## Scrape links from 1st page results ------------------------------------------
links_elements <- remDr$findElements("xpath", "//table[@id='main-content']//tr/td/a[1]")
page_links <- lapply(links_elements, function(x) x$getElementAttribute("href")[[1]])
all_links <- c(all_links, page_links)

## Scrape remaining pages manually ---------------------------------------------
for (i in 1:(num_pages - 1)) {
  start <- 1 + i * results_per_page

  # Construct the URL for the next page (keeping all filters)
  page_url <- paste0(
    "https://digitallibrary.un.org/search?",
    "p=", URLencode(query),
    "&cc=Speeches&c=Speeches&ln=en",
    "&fct__8=FORMER+YUGOSLAVIA+SITUATION",
    "&jrec=", start,
    "&rg=", results_per_page
  )

  remDr$navigate(page_url)
  Sys.sleep(1)

  links_elements <- remDr$findElements("xpath", "//table[@id='main-content']//tr/td/a[1]")
  page_links <- lapply(links_elements, function(x) x$getElementAttribute("href")[[1]])
  all_links <- c(all_links, page_links)
}

## Finalize step of speech pages -----------------------------------------------
all_links <- unlist(all_links)

length(all_links)
head(all_links)

length(unique(all_links))

all_links <- unique(all_links)

#-------------------------------------------------------------------------------
# Get links to meetings --------------------------------------------------------

speech_data <- list()

# test_links <- all_links[1:5]

for (i in seq_along(all_links)) {
  link <- all_links[i]
  cat("Scraping", i, "of", length(all_links), ":", link, "\n")
  
  remDr$navigate(link)
  Sys.sleep(2)
  
  meta_container <- tryCatch(
    remDr$findElement("id", "details-collapse"),
    error = function(e) NULL
  )
  
  if (!is.null(meta_container)) {
    rows <- meta_container$findChildElements("class name", "metadata-row")
    
    row_data <- list()
    meeting_record_link <- NA
    
    for (r in rows) {
      title_el <- tryCatch(r$findChildElement("class name", "title"), error = function(e) NULL)
      value_el <- tryCatch(r$findChildElement("class name", "value"), error = function(e) NULL)
      
      if (!is.null(title_el) && !is.null(value_el)) {
        title_text <- title_el$getElementText()[[1]]
        
        if (grepl("^Meeting record$", title_text, ignore.case = TRUE)) {
          # Extract displayed text
          value_text <- value_el$getElementText()[[1]]
          row_data[[title_text]] <- value_text
          
          # Extract href if it exists
          link_el <- tryCatch(value_el$findChildElement("tag name", "a"), error = function(e) NULL)
          if (!is.null(link_el)) {
            meeting_record_link <- link_el$getElementAttribute("href")[[1]]
          }
        } else {
          value_text <- value_el$getElementText()[[1]]
          row_data[[title_text]] <- value_text
        }
      }
    }
    
    speech_data[[i]] <- list(
      url = link,
      meeting_record_href = meeting_record_link,
      metadata = row_data
    )
  } else {
    cat("No metadata found for", link, "\n")
  }
}

speech_data[[1]]

saveRDS(speech_data, "data/speech_data.rds")

#-------------------------------------------------------------------------------
# Now find English PDF links from meeting records and append them --------------

filename <- file.choose() # use Seminar_FDI_project/data/speech_data.rds
speech_data <- readRDS(filename) # should be 241

base_url_pdf <- "https://digitallibrary.un.org"  # needed to complete relative URLs

for (i in seq_along(speech_data)) {
  record_link <- speech_data[[i]]$meeting_record_href
  if (is.na(record_link) || record_link == "") next

  cat("Opening meeting record", i, "of", length(speech_data), ":", record_link, "\n")
  remDr$navigate(record_link)
  Sys.sleep(1)

  # Get all tindui-app-file-download-link elements
  all_pdf_els <- tryCatch(
    remDr$findElements("css selector", "tindui-app-file-download-link"),
    error = function(e) list()
  )

  english_pdf_url <- NA

  if (length(all_pdf_els) >= 1) {
    # Get all available download URLs
    pdf_urls <- sapply(all_pdf_els, function(el) el$getElementAttribute("url")[[1]])

    # Check which one ends with EN.pdf
    english_idx <- which(grepl("EN\\.pdf$", pdf_urls, ignore.case = TRUE))[1]

    # If we found one, take it
    if (!is.na(english_idx)) {
      english_pdf_url <- pdf_urls[english_idx]
    }
  }

  # Store found URL
  speech_data[[i]]$english_pdf <- english_pdf_url

  if (!is.na(english_pdf_url)) {
    cat("English PDF found:", english_pdf_url, "\n")
  } else {
    cat("No English PDF found for", record_link, "\n")
  }

  # Save progress every 10 records
  if (i %% 10 == 0) saveRDS(speech_data, "speech_data_with_english_pdfs.rds")
}

saveRDS(speech_data, "speech_data_alt_pdflinks.rds")


library(jsonlite)
write_json(speech_data, "speech_data_alt_links.json")



# Now download pdfs ------------------------------------------------------------

# Done in Java Script
# See Jan_pdf_download.js

json_path <- "C:/Users/janni/Uni lokal/WU/Semester 3/Data_Analytics/Seminar_FDI_Project/speech_data_with pdf_paths.json"

# Read JSON
speech_data <- fromJSON(json_path, flatten = TRUE)

file.exists(json_path)

