# ==============================================================================
# PHASE 1A: SETUP AND PACKAGE INSTALLATION
# ==============================================================================

# Added 'tuber' for YouTube extraction
list_of_packages <- c("tidyverse", "tidytext", "topicmodels", "jsonlite",
                      "RedditExtractoR", "textdata", "SnowballC", "igraph", "ggraph", "tuber") 
new_packages <- list_of_packages[!(list_of_packages %in% installed.packages()[,"Package"])]
if(length(new_packages)) install.packages(new_packages)

suppressPackageStartupMessages({
  library(tidyverse)        
  library(tidytext)         
  library(jsonlite)         # Apple App Store API extractor
  library(RedditExtractoR)  # Reddit API extractor
  library(tuber)            # YouTube API extractor
})

# ==============================================================================
# PHASE 1B: AUTOMATED DATA EXTRACTION - GLOBAL APP STORE JSON API
# ==============================================================================
print("Extracting Global App Store Reviews...")

# Upgraded function to bypass the 500-review cap by looping through multiple countries
extract_global_app_reviews <- function(app_id, brand_name) {
  
  # The top 5 English-speaking App Store regions
  countries <- c("us", "gb", "ca", "au", "nz")
  
  # Apple caps the API at exactly 10 pages per country
  pages <- 1:10 
  
  all_reviews_list <- list()
  
  # Loop 1: Go through each country
  for (country in countries) {
    # Loop 2: Go through pages 1 to 10 for that specific country
    for (page in pages) {
      
      # Dynamically build the URL for the specific country and page
      url <- paste0("https://itunes.apple.com/", country, "/rss/customerreviews/page=", page, "/id=", app_id, "/sortby=mostrecent/json")
      
      # tryCatch prevents the entire script from crashing if a country has fewer than 10 pages
      raw_json <- tryCatch(jsonlite::fromJSON(url, simplifyDataFrame = TRUE), error = function(e) NULL)
      
      # If data exists on this page, clean it and save it
      if (!is.null(raw_json) && !is.null(raw_json$feed$entry)) {
        reviews_data <- raw_json$feed$entry
        
        # Build the dataframe for this specific page
        clean_page <- tibble(
          text = reviews_data$content$label,
          rating = as.numeric(reviews_data[["im:rating"]][["label"]])
        ) %>%
          filter(!is.na(rating)) %>% # Drops the app description meta-row
          mutate(
            source = paste0("App Store (", toupper(country), ")"), # Tags the region (e.g., "App Store (GB)")
            brand = brand_name
          )
        
        # Add it to our master list
        all_reviews_list[[paste(country, page)]] <- clean_page
      }
    }
  }
  
  # Combine all the pages and countries into one massive dataframe
  final_dataset <- bind_rows(all_reviews_list)
  return(final_dataset)
}

# Pull GLOBAL data for all three brands (This may take 30-60 seconds to run)
# App IDs: Nike (301521403), Adidas (1266591536), Under Armour (291890420)
nike_app_clean <- extract_global_app_reviews("301521403", "Nike")
adidas_app_clean <- extract_global_app_reviews("1266591536", "Adidas")
ua_app_clean <- extract_global_app_reviews("291890420", "Under Armour")

# Combine all App Store data
all_app_data <- bind_rows(nike_app_clean, adidas_app_clean, ua_app_clean) %>%
  mutate(doc_id = paste0("APP_", row_number()))

print(paste("Successfully extracted", nrow(all_app_data), "total Global App Store reviews!"))

# ==============================================================================
# PHASE 1C: AUTOMATED DATA EXTRACTION - REDDIT
# ==============================================================================
print("Extracting Reddit Threads...")

# Upgraded function to safely handle missing data
extract_reddit_threads <- function(keyword, brand_name) {
  # Wrap in tryCatch to prevent API connection timeouts from crashing the script
  urls <- tryCatch(
    find_thread_urls(keywords = keyword, subreddit = "Sneakers", sort_by = "new"),
    error = function(e) NULL
  )
  
  # BULLETPROOF CHECK: Is it NULL? Is it not a dataframe? Does it have 0 rows?
  if (is.null(urls) || !is.data.frame(urls) || nrow(urls) == 0) {
    print(paste("Notice: No recent r/Sneakers threads found for", brand_name))
    # Return an empty tibble with the correct schema so bind_rows() doesn't fail later
    return(tibble(text = character(), rating = numeric(), source = character(), brand = character()))
  }
  
  # Extract comments from up to the top 3 threads (handling cases where only 1 or 2 exist)
  num_threads <- min(3, nrow(urls))
  raw_data <- get_thread_content(urls$url[1:num_threads])
  
  # Second safety check: Did the threads actually have any comments in them?
  if (is.null(raw_data$comments) || nrow(raw_data$comments) == 0) {
    print(paste("Notice: Threads found, but no comments exist for", brand_name))
    return(tibble(text = character(), rating = numeric(), source = character(), brand = character()))
  }
  
  # Clean the data
  clean_data <- raw_data$comments %>%
    select(text = comment, rating = upvotes) %>%
    mutate(
      source = "Reddit",
      brand = brand_name
    )
  
  return(clean_data)
}

# Execute for all three brands
nike_reddit_clean <- extract_reddit_threads("Nike", "Nike")
adidas_reddit_clean <- extract_reddit_threads("Adidas", "Adidas")
ua_reddit_clean <- extract_reddit_threads("Under Armour", "Under Armour")

# Combine all Reddit data
all_reddit_data <- bind_rows(nike_reddit_clean, adidas_reddit_clean, ua_reddit_clean) %>%
  mutate(doc_id = paste0("RED_", row_number()))

print(paste("Successfully extracted", nrow(all_reddit_data), "Reddit comments."))

# ==============================================================================
# PHASE 1D: AUTOMATED DATA EXTRACTION - YOUTUBE (DYNAMIC SEARCH)
# ==============================================================================
print("Extracting YouTube Comments via Dynamic Search...")
library(httpuv)
# 1. Authenticate with YouTube (Replace with your actual keys)
yt_oauth(app_id = Sys.getenv("app_id"), app_secret = Sys.getenv("app_key"))

# Function to dynamically search YouTube and extract comments
extract_youtube_comments <- function(keyword, brand_name, max_videos = 3) {
  
  # Step 1: Search YouTube for the keyword
  search_res <- tryCatch(
    yt_search(term = keyword, type = "video", max_results = max_videos),
    error = function(e) NULL
  )
  
  # Safety Check: Did the search fail or return nothing?
  if (is.null(search_res) || nrow(search_res) == 0) {
    print(paste("Notice: No YouTube videos found for", brand_name))
    return(tibble(text = character(), rating = numeric(), source = character(), brand = character()))
  }
  
  video_ids <- search_res$video_id
  all_comments_list <- list()
  
  # Step 2: Loop through the found video IDs and pull comments
  for (vid in video_ids) {
    # CRITICAL: tryCatch is mandatory here because many videos have comments disabled
    vid_comments <- tryCatch(
      get_all_comments(video_id = vid),
      error = function(e) NULL
    )
    
    # If comments exist, add them to our list
    if (!is.null(vid_comments) && is.data.frame(vid_comments) && nrow(vid_comments) > 0) {
      all_comments_list[[vid]] <- vid_comments
    }
  }
  
  # Safety Check: Did all the videos have comments disabled?
  if (length(all_comments_list) == 0) {
    print(paste("Notice: Videos found, but no comments could be extracted for", brand_name))
    return(tibble(text = character(), rating = numeric(), source = character(), brand = character()))
  }
  
  # Step 3: Combine all the comments from the different videos
  combined_comments <- bind_rows(all_comments_list)
  
  # Step 4: Clean and format to match our master schema
  clean_data <- combined_comments %>%
    select(text = textOriginal, rating = likeCount) %>%
    mutate(
      rating = as.numeric(rating),
      source = "YouTube",
      brand = brand_name
    ) %>%
    filter(!is.na(text)) # Remove any empty comments
  
  return(clean_data)
}

# --- Execute the dynamic extractions ---
# NOTE: Uncomment these lines ONLY if you have run yt_oauth() above!

nike_yt_clean <- extract_youtube_comments("Nike shoe review", "Nike", max_videos = 3)
adidas_yt_clean <- extract_youtube_comments("Adidas shoe review", "Adidas", max_videos = 3)
ua_yt_clean <- extract_youtube_comments("Under Armour shoe review", "Under Armour", max_videos = 3)

# If successful, combine them:
all_youtube_data <- bind_rows(nike_yt_clean, adidas_yt_clean, ua_yt_clean) %>%
  mutate(doc_id = paste0("YT_", row_number()))

# And finally, update your Phase 1E Master Dataset to include ⁠ all_youtube_data ⁠:
#master_unstructured_data <- bind_rows(all_app_data, all_reddit_data, all_youtube_data)

# ==============================================================================
# PHASE 1E: AUTOMATED DATA EXTRACTION - GOOGLE NEWS (NO API NEEDED)
# ==============================================================================
print("Extracting News Headlines via Google News RSS...")

library(rvest)
library(xml2)

extract_google_news <- function(keyword, brand_name) {
  url <- paste0(
    "https://news.google.com/rss/search?q=",
    URLencode(keyword),
    "&hl=en-US&gl=US&ceid=US:en"
  )
  
  feed <- tryCatch(
    read_xml(url),
    error = function(e) NULL
  )
  
  if (is.null(feed)) {
    print(paste("Notice: Could not retrieve news for", brand_name))
    return(tibble(text = character(), rating = numeric(), 
                  source = character(), brand = character()))
  }
  
  titles       <- xml_text(xml_find_all(feed, "//item/title"))
  descriptions <- xml_text(xml_find_all(feed, "//item/description"))
  
  clean_data <- tibble(
    text   = paste(titles, descriptions, sep = " "),
    rating = NA_real_,
    source = "Google News",
    brand  = brand_name
  ) %>%
    filter(!is.na(text), text != " ")
  
  print(paste("Extracted", nrow(clean_data), "news articles for", brand_name))
  return(clean_data)
}

nike_news_clean   <- extract_google_news("Nike+brand", "Nike")
adidas_news_clean <- extract_google_news("Adidas+brand", "Adidas")
ua_news_clean     <- extract_google_news("Under+Armour+brand", "Under Armour")

all_news_data <- bind_rows(nike_news_clean, adidas_news_clean, ua_news_clean) %>%
  mutate(doc_id = paste0("NEWS_", row_number()))

print(paste("Successfully extracted", nrow(all_news_data), "total news headlines!"))

# ==============================================================================
# PHASE 1F: MASTER DATASET - ALL SOURCES COMBINED
# ==============================================================================
master_unstructured_data <- bind_rows(
  all_app_data,      # Source 1: App Store
  all_reddit_data,   # Source 2: Reddit
  all_youtube_data,  # Source 3: YouTube
  all_news_data      # Source 4: Google News
) %>%
  mutate(doc_id = paste0("DOC_", row_number()))

print(paste("TOTAL RECORDS COLLECTED:", nrow(master_unstructured_data)))

# ==============================================================================
# PHASE 1G: DATA VERIFICATION
# ==============================================================================
master_unstructured_data %>%
  group_by(brand, source) %>%
  summarise(
    count = n(),
    avg_rating = mean(rating, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print()

missing_text <- sum(is.na(master_unstructured_data$text))
print(paste("Records with missing text:", missing_text))

glimpse(master_unstructured_data)

# ==============================================================================
# PHASE 1H: SAVE RAW DATA
# ==============================================================================
write_csv(master_unstructured_data, "nike_raw_data.csv")
print(paste("Saved", nrow(master_unstructured_data), "total records to nike_raw_data.csv"))

table(master_unstructured_data$source, master_unstructured_data$brand)

#================================================================================
#--------------------------------------------------------------------------------
