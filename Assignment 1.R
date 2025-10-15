# Assignment 1: Analysis of drug-related chatter

# Load required libraries
library(rtweet)
library(tm)
library(SnowballC)
library(wordcloud)
library(ggplot2)
library(dplyr)
library(tidyr)
library(RColorBrewer)


### Task 1: Load data, date ranges, information, and languages ###

# Load data
set1 <- read.csv("TADA_A1_set1.csv", stringsAsFactors = FALSE)  
set2 <- read.csv("TADA_A1_set2.csv", stringsAsFactors = FALSE)

# Convert to date format
set1$date <- as.Date(set1$date)
set2$date <- as.Date(set2$date)

# Date ranges 
set1_date_range <- range(set1$date, na.rm = TRUE)
set2_date_range <- range(set2$date, na.rm = TRUE)

print("Set 1-Date Range")
print(set1_date_range)
print("Set 2-Date Range")
print(set2_date_range)

# Info provided
print("Set 1 columns")
print(colnames(set1))
print("Set 2 columns")
print(colnames(set2))

# Languages in tweets
set1_languages <- table(set1$lang)
set2_languages <- table(set2$lang)

print("Set 1 Language")
print(set1_languages)
print("Set 2 Languages")
print(set2_languages)

### Task 2: Total number of posts in each set ###

total_set1 <- nrow(set1)
total_set2 <- nrow(set2)

print(paste("Total in Set 1", total_set1))
print(paste("Total in Set 2", total_set2))

### Task 3: Count tweets for methadone, Suboxone, and fentanyl ###

# Combine both datasets
all_tweets <- rbind(set1, set2)
tweet_texts <- all_tweets$text

# Count mentions
methadone_count <- sum(grepl("methadone", tweet_texts, ignore.case = TRUE))
suboxone_count <- sum(grepl("suboxone|buprenorphine|bupe", tweet_texts, ignore.case = TRUE))
fentanyl_count <- sum(grepl("fentanyl|fent|fetty", tweet_texts, ignore.case = TRUE))

print(paste("Methadone tweets", methadone_count))
print(paste("Suboxone tweets", suboxone_count))
print(paste("Fentanyl tweets", fentanyl_count))

### Task 4: Check for fentanyl analogs ###

# Fentanyl analogs
carfentanil <- "carfentanil|carfentanyl"
sufentanil <- "sufentanil|sufentanyl"
alfentanil <- "alfentanil|alfentanyl"
remifentanil <- "remifentanil|remifentanyl"

carfentanil_count <- sum(grepl(carfentanil, tweet_texts, ignore.case = TRUE))
sufentanil_count <- sum(grepl(sufentanil, tweet_texts, ignore.case = TRUE))
alfentanil_count <- sum(grepl(alfentanil, tweet_texts, ignore.case = TRUE))
remifentanil_count <- sum(grepl(remifentanil, tweet_texts, ignore.case = TRUE))

print("Fentanyl Analogs")
print(paste("Carfentanil", carfentanil_count))
print(paste("Sufentanil", sufentanil_count))
print(paste("Alfentanil", alfentanil_count))
print(paste("Remifentanil", remifentanil_count))

### Task 5: Topics associated with each substance ###

# Find associated topics for a substance
find_topics <- function(texts, pattern, substance_name, top_n = 10) {
  # Filter tweets mentioning the substance
  substance_tweets <- texts[grepl(pattern, texts, ignore.case = TRUE)]
  
  if(length(substance_tweets) == 0) {
    print(paste("No tweets found for", substance_name))
    return(NULL)
  }
  
  # Create corpus
  corpus <- Corpus(VectorSource(substance_tweets))
  corpus <- tm_map(corpus, content_transformer(tolower))
  corpus <- tm_map(corpus, removePunctuation)
  corpus <- tm_map(corpus, removeNumbers)
  
  # Remove stop words (including Catalan stop words)
  catalan_stop_words <- c("que", "per", "del", "amb", "les", "és", "una", "tot", 
                          "com", "molt", "els", "més", "també", "però", 
                          "aquesta", "aquest", "són", "està", "han", "fer", "va",
                          "seu", "seva", "si", "ja", "quan", "només", "sense",
                          "sobre", "altres", "entre", "dos", "tres", "any", "anys")
  
  stop_words <- c(stopwords(), "rt", "amp", tolower(substance_name),
                  "methadone", "suboxone", "fentanyl", "fent", "bupe", 
                  "buprenorphine", "fetty", catalan_stop_words)
  corpus <- tm_map(corpus, removeWords, stop_words)
  corpus <- tm_map(corpus, stemDocument)
  corpus <- tm_map(corpus, stripWhitespace)
  
  # Create document term matrix
  dtm <- DocumentTermMatrix(corpus)
  # Change sparsity from 0.95 to 0.99 to keep more terms
  dtm <- removeSparseTerms(dtm, 0.99)
  
  # Get term frequencies
  term_freq <- colSums(as.matrix(dtm))
  term_freq_sorted <- sort(term_freq, decreasing = TRUE)
  
  return(head(term_freq_sorted, top_n))
}

# Find topics for each substance
methadone_topics <- find_topics(tweet_texts, "methadone", "methadone")
suboxone_topics <- find_topics(tweet_texts, "suboxone|buprenorphine|bupe", "suboxone")
fentanyl_topics <- find_topics(tweet_texts, "fentanyl|fent|fetty", "fentanyl")

print("Top topics associated with Methadone")
print(methadone_topics)
print("Top topics associated with Suboxone")
print(suboxone_topics)
print("Top topics associated with Fentanyl")
print(fentanyl_topics)

### Task 6: Generate word clouds for each set ###

# Generate word cloud
create_wordcloud <- function(texts, title, filename) {
  corpus <- Corpus(VectorSource(texts))
  corpus <- tm_map(corpus, content_transformer(tolower))
  corpus <- tm_map(corpus, removePunctuation)
  corpus <- tm_map(corpus, removeNumbers)
  
  stop_words <- c(stopwords(), "rt", "amp", "https", "http")
  corpus <- tm_map(corpus, removeWords, stop_words)
  corpus <- tm_map(corpus, stemDocument)
  
  png(filename, width = 800, height = 800)
  wordcloud(corpus, min.freq = 5, max.words = 200, 
            scale = c(4, 0.5), random.order = FALSE, 
            colors = brewer.pal(8, "Dark2"))
  title(main = title, font.main = 2, cex.main = 1.5)
  dev.off()
  
  
  wordcloud(corpus, min.freq = 5, max.words = 200, 
            scale = c(4, 0.5), random.order = FALSE, 
            colors = brewer.pal(8, "Dark2"))
  title(main = title)
}

# Create word clouds
create_wordcloud(set1$text, "Set 1: Pre-COVID", "wordcloud_set1.png")
create_wordcloud(set2$text, "Set 2: Post-COVID", "wordcloud_set2.png")

### Task 7: Compare frequencies of substance mentions ###

# Count mentions in each set
set1_texts <- set1$text
set2_texts <- set2$text

# Set 1 counts
set1_methadone <- sum(grepl(methadone_pattern, set1_texts, ignore.case = TRUE))
set1_suboxone <- sum(grepl(suboxone_pattern, set1_texts, ignore.case = TRUE))
set1_fentanyl <- sum(grepl(fentanyl_pattern, set1_texts, ignore.case = TRUE, perl = TRUE))

# Set 2 counts
set2_methadone <- sum(grepl(methadone_pattern, set2_texts, ignore.case = TRUE))
set2_suboxone <- sum(grepl(suboxone_pattern, set2_texts, ignore.case = TRUE))
set2_fentanyl <- sum(grepl(fentanyl_pattern, set2_texts, ignore.case = TRUE, perl = TRUE))

# Data frme
freq_data <- data.frame(
  Substance = rep(c("Methadone", "Suboxone", "Fentanyl"), 2),
  Count = c(set1_methadone, set1_suboxone, set1_fentanyl,
            set2_methadone, set2_suboxone, set2_fentanyl),
  Dataset = rep(c("Pre-COVID", "Post-COVID"), each = 3)
)

# Grouped bar chart
p1 <- ggplot(freq_data, aes(x = Substance, y = Count, fill = Dataset)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Substance Mentions: Pre-COVID vs Post-COVID",
       x = "Substance", y = "Number of Mentions") +
  theme_minimal() +
  scale_fill_brewer(palette = "Set1") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14))

print(p1)
ggsave("substance_comparison.png", width = 10, height = 6)

# Normalized version
freq_data_norm <- freq_data %>%
  group_by(Dataset) %>%
  mutate(Percentage = (Count / sum(Count)) * 100)

p2 <- ggplot(freq_data_norm, aes(x = Substance, y = Percentage, fill = Dataset)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Substance Mentions (Percentage): Pre-COVID vs Post-COVID",
       x = "Substance", y = "Percentage of Total Mentions") +
  theme_minimal() +
  scale_fill_brewer(palette = "Set1") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14))

print(p2)
ggsave("substance_comparison_percentage.png", width = 10, height = 6)

### Task 8: Top 10 bigrams for each substance ###

# Load additional package for n-grams
library(NLP)

# Function to extract bigrams
get_bigrams <- function(texts, pattern, top_n = 10) {
  # Filter tweets
  substance_tweets <- texts[grepl(pattern, texts, ignore.case = TRUE)]
  
  if(length(substance_tweets) == 0) {
    return(NULL)
  }
  
  # Create corpus
  corpus <- Corpus(VectorSource(substance_tweets))
  corpus <- tm_map(corpus, content_transformer(tolower))
  corpus <- tm_map(corpus, removePunctuation)
  corpus <- tm_map(corpus, removeNumbers)
  
  # Create stop word vector
  catalan_stop_words <- c("que", "per", "del", "amb", "les", "és", "una", "tot", 
                          "com", "molt", "els", "més", "també", "però")
  myStopWords <- c(stopwords(), "rt", "amp", "https", "http", catalan_stop_words)
  corpus <- tm_map(corpus, removeWords, myStopWords)
  
  # Create bigram tokenizer
  BigramTokenizer <- function(x) {
    unlist(lapply(ngrams(words(x), 2), paste, collapse = " "), use.names = FALSE)
  }
  
  # Create DTM with bigrams
  dtm <- DocumentTermMatrix(corpus, control = list(tokenize = BigramTokenizer))
  
  dtm <- removeSparseTerms(dtm, 0.99)
  
  # Get bigram frequencies
  bigram_freq <- colSums(as.matrix(dtm))
  bigram_freq_sorted <- sort(bigram_freq, decreasing = TRUE)
  
  return(head(bigram_freq_sorted, top_n))
}

# Get bigrams for each substance
methadone_bigrams <- get_bigrams(tweet_texts, "methadone")
suboxone_bigrams <- get_bigrams(tweet_texts, "suboxone|buprenorphine|bupe")
fentanyl_bigrams <- get_bigrams(tweet_texts, "fentanyl|fent|fetty")

print("Top bigrams for Methadone")
print(methadone_bigrams)
print("\nTop bigrams for Suboxone")
print(suboxone_bigrams)
print("\nTop bigrams for Fentanyl")
print(fentanyl_bigrams)

# Plot bigrams for methadone
if(!is.null(methadone_bigrams) && length(methadone_bigrams) > 0) {
  bigram_df_methadone <- data.frame(
    Bigram = names(methadone_bigrams),
    Frequency = as.numeric(methadone_bigrams)
  )
  
  p3 <- ggplot(bigram_df_methadone, aes(x = reorder(Bigram, Frequency), y = Frequency)) +
    geom_bar(stat = "identity", fill = "steelblue") +
    coord_flip() +
    labs(title = "Top 10 Bigrams: Methadone",
         x = "Bigram", y = "Frequency") +
    theme_minimal() +
    theme(plot.title = element_text(hjust = 0.5, face = "bold"))
  
  print(p3)
  ggsave("bigrams_methadone.png", width = 10, height = 6)
}

# Plot bigrams for suboxone
if(!is.null(suboxone_bigrams) && length(suboxone_bigrams) > 0) {
  bigram_df_suboxone <- data.frame(
    Bigram = names(suboxone_bigrams),
    Frequency = as.numeric(suboxone_bigrams)
  )
  
  p4 <- ggplot(bigram_df_suboxone, aes(x = reorder(Bigram, Frequency), y = Frequency)) +
    geom_bar(stat = "identity", fill = "darkgreen") +
    coord_flip() +
    labs(title = "Top 10 Bigrams: Suboxone",
         x = "Bigram", y = "Frequency") +
    theme_minimal() +
    theme(plot.title = element_text(hjust = 0.5, face = "bold"))
  
  print(p4)
  ggsave("bigrams_suboxone.png", width = 10, height = 6)
}

# Plot bigrams for fentanyl
if(!is.null(fentanyl_bigrams) && length(fentanyl_bigrams) > 0) {
  bigram_df_fentanyl <- data.frame(
    Bigram = names(fentanyl_bigrams),
    Frequency = as.numeric(fentanyl_bigrams)
  )
  
  p5 <- ggplot(bigram_df_fentanyl, aes(x = reorder(Bigram, Frequency), y = Frequency)) +
    geom_bar(stat = "identity", fill = "darkred") +
    coord_flip() +
    labs(title = "Top 10 Bigrams: Fentanyl",
         x = "Bigram", y = "Frequency") +
    theme_minimal() +
    theme(plot.title = element_text(hjust = 0.5, face = "bold"))
  
  print(p5)
  ggsave("bigrams_fentanyl.png", width = 10, height = 6)
}
