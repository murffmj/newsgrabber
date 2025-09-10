# News Headlines Scraper
# This script fetches top news headlines from major news sources using RSS feeds

# Load required libraries
library(httr)
library(xml2)
library(dplyr)
library(lubridate)

# Function to scrape headlines from RSS feed
scrape_rss_headlines <- function(rss_url, source_name) {
  tryCatch({
    # Fetch RSS feed
    response <- GET(rss_url)
    
    # Check if request was successful
    if (status_code(response) != 200) {
      warning(paste("Failed to fetch RSS from", source_name))
      return(data.frame())
    }
    
    # Parse XML content
    xml_content <- content(response, "text", encoding = "UTF-8")
    doc <- read_xml(xml_content)
    
    # Extract headlines and publication times
    items <- xml_find_all(doc, "//item")
    
    if (length(items) == 0) {
      # Try alternative RSS structure
      items <- xml_find_all(doc, "//entry")
    }
    
    headlines <- data.frame(
      title = character(0),
      link = character(0),
      pub_date = character(0),
      source = character(0),
      stringsAsFactors = FALSE
    )
    
    for (item in items[1:min(10, length(items))]) {
      title <- xml_text(xml_find_first(item, ".//title"))
      link <- xml_text(xml_find_first(item, ".//link"))
      
      # Try different date field names
      pub_date <- xml_text(xml_find_first(item, ".//pubDate"))
      if (is.na(pub_date) || pub_date == "") {
        pub_date <- xml_text(xml_find_first(item, ".//published"))
      }
      if (is.na(pub_date) || pub_date == "") {
        pub_date <- xml_text(xml_find_first(item, ".//updated"))
      }
      
      if (!is.na(title) && title != "") {
        headlines <- rbind(headlines, data.frame(
          title = title,
          link = ifelse(is.na(link), "", link),
          pub_date = ifelse(is.na(pub_date), "", pub_date),
          source = source_name,
          stringsAsFactors = FALSE
        ))
      }
    }
    
    return(headlines)
    
  }, error = function(e) {
    warning(paste("Error scraping", source_name, ":", e$message))
    return(data.frame())
  })
}

# Function to rank headlines by importance (simplified scoring)
rank_headlines <- function(headlines_df) {
  # Simple importance scoring based on keywords
  importance_keywords <- c(
    "breaking", "urgent", "major", "crisis", "emergency", "alert",
    "president", "prime minister", "election", "war", "attack",
    "covid", "pandemic", "economic", "market", "stock",
    "climate", "disaster", "earthquake", "hurricane"
  )
  
  headlines_df$importance_score <- 0
  
  for (i in 1:nrow(headlines_df)) {
    title_lower <- tolower(headlines_df$title[i])
    
    # Score based on keyword presence
    for (keyword in importance_keywords) {
      if (grepl(keyword, title_lower)) {
        headlines_df$importance_score[i] <- headlines_df$importance_score[i] + 1
      }
    }
    
    # Boost score for recent articles (if date is available)
    if (headlines_df$pub_date[i] != "") {
      tryCatch({
        pub_time <- parse_date_time(headlines_df$pub_date[i], 
                                   orders = c("a, d b Y H:M:S", "Y-m-d H:M:S", "Y-m-dTH:M:S"))
        if (!is.na(pub_time)) {
          hours_ago <- as.numeric(difftime(Sys.time(), pub_time, units = "hours"))
          if (hours_ago < 24) {
            headlines_df$importance_score[i] <- headlines_df$importance_score[i] + 2
          } else if (hours_ago < 48) {
            headlines_df$importance_score[i] <- headlines_df$importance_score[i] + 1
          }
        }
      }, error = function(e) {
        # Ignore date parsing errors
      })
    }
  }
  
  return(headlines_df)
}

# Main function to get top 3 headlines
get_top_news_headlines <- function() {
  cat("Fetching news headlines...\n")
  
  # RSS feeds from major news sources
  news_sources <- list(
    "BBC News" = "http://feeds.bbci.co.uk/news/rss.xml",
    "Reuters" = "http://feeds.reuters.com/reuters/topNews",
    "AP News" = "https://rsshub.app/ap/topics/apf-topnews",
    "CNN" = "http://rss.cnn.com/rss/edition.rss",
    "NPR" = "https://feeds.npr.org/1001/rss.xml"
  )
  
  all_headlines <- data.frame()
  
  # Scrape headlines from each source
  for (source_name in names(news_sources)) {
    cat(paste("Scraping", source_name, "...\n"))
    headlines <- scrape_rss_headlines(news_sources[[source_name]], source_name)
    all_headlines <- rbind(all_headlines, headlines)
    Sys.sleep(1) # Be respectful to servers
  }
  
  if (nrow(all_headlines) == 0) {
    cat("No headlines were successfully retrieved.\n")
    return(invisible())
  }
  
  # Remove duplicates based on similar titles
  all_headlines <- all_headlines[!duplicated(all_headlines$title), ]
  
  # Rank headlines by importance
  ranked_headlines <- rank_headlines(all_headlines)
  
  # Get top 3 most important headlines
  top_headlines <- ranked_headlines %>%
    arrange(desc(importance_score), desc(pub_date)) %>%
    slice_head(n = 3)
  
  # Display results
  cat("\n" %+% paste(rep("=", 60), collapse = "") %+% "\n")
  cat("TOP 3 MOST IMPORTANT NEWS HEADLINES\n")
  cat(paste(rep("=", 60), collapse = "") %+% "\n\n")
  
  for (i in 1:nrow(top_headlines)) {
    cat(paste0(i, ". ", top_headlines$title[i], "\n"))
    cat(paste0("   Source: ", top_headlines$source[i], "\n"))
    if (top_headlines$link[i] != "") {
      cat(paste0("   Link: ", top_headlines$link[i], "\n"))
    }
    if (top_headlines$pub_date[i] != "") {
      cat(paste0("   Published: ", top_headlines$pub_date[i], "\n"))
    }
    cat(paste0("   Importance Score: ", top_headlines$importance_score[i], "\n"))
    cat("\n")
  }
  
  return(top_headlines)
}

# Helper function for string concatenation
"%+%" <- function(x, y) paste0(x, y)

# Run the script
if (!interactive()) {
  # Install required packages if not already installed
  required_packages <- c("httr", "xml2", "dplyr", "lubridate")
  new_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
  if(length(new_packages)) install.packages(new_packages)
  
  # Execute main function
  top_headlines <- get_top_news_headlines()
} else {
  cat("Script loaded. Run 'get_top_news_headlines()' to fetch news.\n")
  cat("Required packages: httr, xml2, dplyr, lubridate\n")
}