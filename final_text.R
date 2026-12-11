
# =============================================================================
# TEXT ANALYSIS WORKFLOW IN R 
# MGIS 650: Introduction to Data Analytics & Business Intelligence 
# Group 6: Emma Kane, Lucas Vaidean, and Julian Zea 
# CNN and Wall of Street Tweets: Sentiment Analysis
# =============================================================================

# ---- 0. SETUP ---------------------------------------------------------------

library(tidyverse)      # dplyr, ggplot2, readr, stringr, tidyr ...
library(lubridate)
library(tidytext)
library(textstem)       # lemmatize_words
library(topicmodels)    # LDA
library(wordcloud)
library(RColorBrewer)


cnn_tweets <- read.csv("~/Downloads/CNN_tweets_2023 (1).csv")

wallstreet_tweets <- read.csv("~/Downloads/Wolfofwallst_tweets_2023.csv") 

# View the Data
wallstreet_tweets
cnn_tweets 

# ---- 2. Cleaning Data ----------------------------------------------------- 

# Create a cleaning function

clean_tweets <- function(data, text_col) {
  
  text <- as.character(data[[text_col]])
  
  # Remove missing and empty tweets
  data <- data[!is.na(text) & text != "", ]
  text <- as.character(data[[text_col]])
  
  # Remove retweet prefixes
  text <- gsub("^(RT|via)\\s+@\\w+\\s*", "", text, ignore.case = TRUE)
  
  # Remove URLs, HTML tags, and usernames
  text <- gsub("https?://\\S+|www\\.\\S+", "", text)
  text <- gsub("<[^>]+>", "", text)
  text <- gsub("@\\w+", "", text)
  
  # Preserve hashtag words but remove the hashtag symbol
  text <- gsub("#", "", text)
  
  # Convert to lowercase
  text <- tolower(text) 
  
  # Remove possible stray words
  text <- gsub("[’']", "", text)
  
  # Remove punctuation and numbers
  text <- gsub("[[:punct:]]", " ", text)
  text <- gsub("[0-9]+", " ", text)
  
  # Remove extra spaces
  text <- stringr::str_squish(text)
  
  # Add cleaned text
  data$clean_text <- text
  
  #Convert Dates 
  data[["created_at"]] <- lubridate::ymd_hms(data[["created_at"]], quiet = TRUE)
  data$date <- as.Date(data[["created_at"]])
  return(data)
}

cnn_clean <- clean_tweets(cnn_tweets, "text")

wallstreet_clean <- clean_tweets(wallstreet_tweets,"text")


# Create analysis dataset 

cnn_analysis <- cnn_clean %>%
  mutate(tweet_id = row_number()) %>%
  select(tweet_id, date, clean_text, favorite_count, retweet_count,reply_count,followers_count)

wallstreet_analysis <- wallstreet_clean %>%
  mutate(tweet_id = row_number()) %>%
  select(tweet_id, date, clean_text, favorite_count, retweet_count,reply_count,followers_count)

# ---- 3. Preparing Data ----------------------------------------------------- 

# Drop rows with blank text 

cnn_analysis_2 <- cnn_analysis %>%
  filter(clean_text != "") %>%
  mutate(account = "CNN")

wallstreet_analysis_2 <- wallstreet_analysis %>%
  filter(clean_text != "") %>%
  mutate(account = "Wolf of Wall Street")

 # Create a CSV file for analysis 


combined_analysis <- bind_rows(cnn_analysis_2, wallstreet_analysis_2) %>%
  mutate(
    # make sure the count columns are numeric
    across(c(favorite_count, retweet_count, reply_count, followers_count),
           ~ readr::parse_number(as.character(.x))),
    engagement      = favorite_count + retweet_count,
    engagement_rate = 100 * engagement / followers_count,
    word_count      = stringr::str_count(clean_text, "\\S+")
  )

write.csv(combined_analysis,"combined_analysis.csv")  

account_baseline <- combined_analysis %>%
  group_by(account) %>%
  summarize(
    baseline_engagement_rate = median(engagement_rate, na.rm = TRUE),
    baseline_engagement      = median(engagement, na.rm = TRUE),
    .groups = "drop"
  )
# ---- 4. Tokenization  -------- 

# Remove custom stop words 

wall_custom_stopwords <- c(
  "wolfofwallstreet",
  "wolfofwallst",
  "jordanbelfort",
  "applepodcasts",
  "amp"
)

cnn_custom_stopwords <- c(
  "president",
  "live",
  "cnn", 
  "house",
  "people",
  "follow", 
  "update"
)

# Create Tokens   
cnn_tokens <- cnn_analysis_2%>%
  unnest_tokens(word, clean_text) %>%                 # 1. tokenize
  mutate(word = lemmatize_words(word)) %>%            # 2. lemmatize
  anti_join(stop_words, by = "word") %>%              # 3. remove stopwords 
  filter(!word %in% cnn_custom_stopwords) %>%         # 4. filter frequent words 
  filter(nchar(word) > 2)   

wallstreet_tokens <- wallstreet_analysis_2 %>% 
  unnest_tokens(word, clean_text) %>%                 # 1. tokenize
  mutate(word = lemmatize_words(word)) %>%            # 2. lemmatize
  anti_join(stop_words, by = "word") %>%              # 3. remove stopwords 
  filter(!word %in% wall_custom_stopwords) %>%         # 4. filter frequent words 
  filter(nchar(word) > 2)   

cnn_tokens <- cnn_tokens %>%
  mutate(account = "CNN")

wallstreet_tokens <- wallstreet_tokens %>%
  mutate(account = "Wolf of Wall Street")

combined_tokens <- bind_rows(
  cnn_tokens,
  wallstreet_tokens
)

write.csv(combined_tokens,"combined_tokens.csv")
 
# ---- 5. Topics Analysis --------- 
cnn_dtm <- cnn_tokens %>%
  count(tweet_id, word) %>%
  cast_dtm(tweet_id, word, n)

wallstreet_dtm <- wallstreet_tokens %>%
  count(tweet_id, word) %>%
  cast_dtm(tweet_id, word, n)

# Fit the models (this was missing before). k = 4 topics each.
set.seed(123)
cnn_lda        <- LDA(cnn_dtm,        k = 4, control = list(seed = 123))
wallstreet_lda <- LDA(wallstreet_dtm, k = 4, control = list(seed = 123))

# Dominant topic per tweet (document is character -> convert to integer)
dominant_topic <- function(lda_model, account_name) {
  tidy(lda_model, matrix = "gamma") %>%
    group_by(document) %>%
    slice_max(gamma, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    transmute(tweet_id = as.integer(document),
              account  = account_name,
              topic, gamma)
}

dominant_topic <- function(lda_model, account_name) {
  tidy(lda_model, matrix = "gamma") %>%
    group_by(document) %>%
    slice_max(gamma, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    transmute(
      tweet_id = as.integer(document),
      account = account_name,
      topic,
      gamma
    )
}

dominant_topics <- bind_rows(
  dominant_topic(cnn_lda, "CNN"),
  dominant_topic(wallstreet_lda, "Wolf of Wall Street")
) %>%
  mutate(
    Topic_Name = case_when(
      account == "CNN" & topic == 1 ~ "Crime & Law Enforcement",
      account == "CNN" & topic == 2 ~ "U.S. Politics & Elections",
      account == "CNN" & topic == 3 ~ "Government & Public Affairs",
      account == "CNN" & topic == 4 ~ "International Conflict & Major Events",
      
      account == "Wolf of Wall Street" & topic == 1 ~ "Personal Success & Motivation",
      account == "Wolf of Wall Street" & topic == 2 ~ "Business & Entrepreneurship",
      account == "Wolf of Wall Street" & topic == 3 ~ "Vision, Growth & Leadership",
      account == "Wolf of Wall Street" & topic == 4 ~ "Sales & Influence",
      
      TRUE ~ "Other"
    )
  )

# LDA  
# Top 10 terms 

cnn_topic_terms <- terms(cnn_lda, 10)
wall_topic_terms <- terms(wallstreet_lda, 10)

# Create keywords table 

cnn_topics_table <- data.frame(
  Topic = paste("Topic", 1:ncol(cnn_topic_terms)),
  Theme = c(
    "U.S. Politics",
    "Crime and Public Safety",
    "International Affairs",
    "Health and Society"
  ),
  Keywords = apply(cnn_topic_terms, 2, paste, collapse = ", "),
  stringsAsFactors = FALSE
)

wall_topics_table <- data.frame(
  Topic = paste("Topic", 1:ncol(wall_topic_terms)),
  Theme = c(
    "Entrepreneurship",
    "Personal Development",
    "Financial Success",
    "Leadership and Motivation"
  ),
  Keywords = apply(wall_topic_terms, 2, paste, collapse = ", "),
  stringsAsFactors = FALSE
) 

# Topic Summary Table 

cnn_tableau <- tidy(cnn_lda, matrix = "beta") %>%
  group_by(topic) %>%
  slice_max(beta, n = 10) %>%
  ungroup() %>%
  mutate(
    Theme = case_when(
      topic == 1 ~ "U.S. Politics",
      topic == 2 ~ "Crime and Public Safety",
      topic == 3 ~ "International Affairs",
      topic == 4 ~ "Health and Society"
    ),
    Account = "CNN"
  ) %>%
  arrange(topic, desc(beta))

wall_tableau <- tidy(wallstreet_lda, matrix = "beta") %>%
  group_by(topic) %>%
  slice_max(beta, n = 10) %>%
  ungroup() %>%
  mutate(
    Theme = case_when(
      topic == 1 ~ "Entrepreneurship",
      topic == 2 ~ "Personal Development",
      topic == 3 ~ "Financial Success",
      topic == 4 ~ "Leadership and Motivation"
    ),
    Account = "Wolf of Wall Street"
  ) %>%
  arrange(topic, desc(beta))

# Combine both datasets

combined_topics <- bind_rows(cnn_tableau, wall_tableau) 

#Write a CSV file 

write_csv(combined_topics, "combined_topics_tableau.csv")

# ---- 6. Sentiment Text Analaysis --------------------------------------------

combined_tweet_sentiment <- combined_tokens %>%
  inner_join(get_sentiments("afinn"), by = "word") %>%
  group_by(tweet_id, account) %>%
  summarize(
    sentiment_score = mean(value),
    .groups = "drop"
  ) %>%
  mutate(
    sentiment = case_when(
      sentiment_score > 0 ~ "Positive",
      sentiment_score < 0 ~ "Negative",
      TRUE ~ "Neutral"
    )
  ) %>%
  left_join(
    combined_analysis %>%
      select(
        tweet_id,
        account,
        date,
        engagement,
        followers_count,
        engagement_rate,
        word_count
      ),
    by = c("tweet_id", "account")
  ) %>%
  left_join(
    dominant_topics %>%
      select(tweet_id, account, topic),
    by = c("tweet_id", "account")
  ) %>%
  mutate(
    Theme = case_when(
      account == "CNN" & topic == 1 ~ "U.S. Politics",
      account == "CNN" & topic == 2 ~ "Crime and Public Safety",
      account == "CNN" & topic == 3 ~ "International Affairs",
      account == "CNN" & topic == 4 ~ "Health and Society",
      
      account == "Wolf of Wall Street" & topic == 1 ~ "Entrepreneurship",
      account == "Wolf of Wall Street" & topic == 2 ~ "Personal Development",
      account == "Wolf of Wall Street" & topic == 3 ~ "Financial Success",
      account == "Wolf of Wall Street" & topic == 4 ~ "Leadership and Motivation",
      
      TRUE ~ "Other"
    )
  )

write_csv(combined_tweet_sentiment, "combined_tweet_sentiment.csv")   # -> Tableau

# Sentiment mix per account (percent is within each account)
sentiment_dist <- combined_tweet_sentiment %>%
  count(account, sentiment) %>%
  group_by(account) %>%
  mutate(percent = round(100 * n / sum(n), 1)) %>%
  ungroup()

write_csv(sentiment_dist, "tweet_sentiment_dist.csv")

# Monthly sentiment (one row per month and account; use this for trend lines)
monthly_tweet_sentiment <- combined_tweet_sentiment %>%
  mutate(month = lubridate::floor_date(date, "month")) %>%
  group_by(month, account) %>%
  summarize(
    tweets              = n(),
    avg_sentiment_score = mean(sentiment_score, na.rm = TRUE),
    pct_positive        = 100 * mean(sentiment == "Positive"),
    pct_negative        = 100 * mean(sentiment == "Negative"),
    median_engagement   = median(engagement, na.rm = TRUE),
    median_engagement_rate = median(engagement_rate, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(monthly_tweet_sentiment, "monthly_sentiment_combined.csv")


cnn_positive <- cnn_tokens %>%
  inner_join(get_sentiments("bing"), by = "word") %>%
  filter(sentiment == "positive") %>%
  count(word, sort = TRUE)

wordcloud(
  words = cnn_positive$word,
  freq = cnn_positive$n,
  max.words = 75,
  colors = "darkgreen",
  random.order = FALSE
) 

cnn_negative <- cnn_tokens %>%
  inner_join(get_sentiments("bing"), by = "word") %>%
  filter(sentiment == "negative") %>%
  count(word, sort = TRUE)

wordcloud(
  words = cnn_negative$word,
  freq = cnn_negative$n,
  max.words = 75,
  colors = "red",
  random.order = FALSE
)


wall_positive <- wallstreet_tokens %>%
  inner_join(get_sentiments("bing"), by = "word") %>%
  filter(sentiment == "positive") %>%
  count(word, sort = TRUE)

wordcloud(
  words = wall_positive$word,
  freq = wall_positive$n,
  max.words = 75,
  colors = "darkgreen",
  random.order = FALSE
)

# Negative words
wall_negative <- wallstreet_tokens %>%
  inner_join(get_sentiments("bing"), by = "word") %>%
  filter(sentiment == "negative") %>%
  count(word, sort = TRUE)

wordcloud(
  words = wall_negative$word,
  freq = wall_negative$n,
  max.words = 75,
  colors = "red",
  random.order = FALSE
)

 
# ---- 7. Word Level Sentiment Analysis ---- 

word_sentiment_scored <- combined_tokens %>%
  count(account, word, name = "n") %>%
  left_join(get_sentiments("afinn"), by = "word") %>%
  rename(afinn_value = value) %>%
  left_join(get_sentiments("bing"), by = "word") %>%
  rename(bing_sentiment = sentiment) %>%
  mutate(
    contribution = n * afinn_value,
    afinn_class = case_when(afinn_value > 0 ~ "Positive",
                            afinn_value < 0 ~ "Negative",
                            TRUE ~ NA_character_)
  ) %>%
  filter(!is.na(afinn_value) | !is.na(bing_sentiment))

# One row per word per tweet, so repeats inside a tweet do not count twice
word_engagement <- combined_tokens %>%
  distinct(account, tweet_id, word) %>%
  inner_join(
    combined_analysis %>%
      select(account, tweet_id, engagement, engagement_rate),
    by = c("account", "tweet_id")
  ) %>%
  group_by(account, word) %>%
  summarize(
    tweets                 = n(),
    total_engagement       = sum(engagement, na.rm = TRUE),
    avg_engagement         = mean(engagement, na.rm = TRUE),
    median_engagement      = median(engagement, na.rm = TRUE),
    median_engagement_rate = median(engagement_rate, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(account_baseline, by = "account") %>%
  mutate(engagement_score = median_engagement_rate / baseline_engagement_rate) %>%
  filter(tweets >= 10)            # ignore words seen in very few tweets

word_sentiment_engagement <- word_sentiment_scored %>%
  left_join(word_engagement, by = c("account", "word")) %>%
  mutate(
    across(c(n, afinn_value, contribution, tweets, total_engagement,
             avg_engagement, median_engagement, median_engagement_rate,
             baseline_engagement_rate, baseline_engagement, engagement_score),
           as.numeric)
  )

glimpse(word_sentiment_engagement)   # numeric columns should show <dbl>

write_csv(word_sentiment_engagement, "word_sentiment_engagement.csv")  # -> Tableau

# Top positive / negative Bing words per account (for bar charts)
top_words_bing <- combined_tokens %>%
  inner_join(get_sentiments("bing"), by = "word") %>%
  count(account, sentiment, word, sort = TRUE)

write_csv(top_words_bing, "top_words_bing.csv")

# ---- 6. Graphs and Table Outputs --------------------------------------------
bing_words <- function(tokens, sentiment_type) {
  tokens %>%
    inner_join(get_sentiments("bing"), by = "word") %>%
    filter(sentiment == sentiment_type) %>%
    count(word, sort = TRUE)
}

cnn_positive  <- bing_words(cnn_tokens, "positive")
wall_positive <- bing_words(wallstreet_tokens, "positive")
wall_negative <- bing_words(wallstreet_tokens, "negative")

make_cloud_png <- function(file, left, right, left_title, right_title, color) {
  png(file, width = 3000, height = 1500, res = 300)
  par(mfrow = c(1, 2), mar = c(0, 0, 4, 0))
  wordcloud(left$word, left$n, max.words = 75, scale = c(4, 0.6),
            colors = color, random.order = FALSE)
  title(left_title, cex.main = 1.8)
  wordcloud(right$word, right$n, max.words = 75, scale = c(4, 0.6),
            colors = color, random.order = FALSE)
  title(right_title, cex.main = 1.8)
  dev.off()
}

make_cloud_png("positive_wordclouds.png", cnn_positive, wall_positive,
               "CNN Positive Words", "Wolf of Wall Street Positive Words",
               "darkgreen")

make_cloud_png("negative_wordclouds.png", cnn_negative, wall_negative,
               "CNN Negative Words", "Wolf of Wall Street Negative Words",
               "red")



# Create a specialized dataset to produce dataset 

topic_scatter <- combined_tweet_sentiment %>%
  group_by(account, Theme) %>%
  summarize(
    avg_sentiment = mean(sentiment_score, na.rm = TRUE),
    median_engagement_rate = median(engagement_rate, na.rm = TRUE),
    tweets = n(),
    .groups = "drop"
  )

write_csv(topic_scatter, "topic_scatter.csv")
 


# Summary for engagement 

topic_summary <- combined_tweet_sentiment %>%
  group_by(account, Theme) %>%
  summarize(
    Tweets = n(),
    Avg_Sentiment = mean(sentiment_score, na.rm = TRUE),
    Median_Engagement_Rate =
      median(engagement_rate, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(topic_summary,
          "topic_summary.csv")
 


