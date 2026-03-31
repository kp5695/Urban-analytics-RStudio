# Package names
packages <- c("RedditExtractoR", "anytime", "magrittr", "httr", "tidytext", "tidyverse", "igraph", "ggraph", "wordcloud2", "textdata", "here", "stringi","sentimentr","syuzhet","wordcloud")
# Install packages not yet installed
installed_packages <- packages %in% rownames(installed.packages())
if (any(installed_packages == FALSE)) {
  install.packages(packages[!installed_packages])
}

# Load packages
invisible(lapply(packages, library, character.only = TRUE))

# Describe in one sentence what you aim to examine using user-generated text data and sentiment analysis.
# 

# using keyword
threads <- find_thread_urls(keywords = 'Haruki Murakami', 
                              sort_by = 'relevance', 
                              period = 'all') %>% 
  drop_na()

rownames(threads) <- NULL

colnames(threads)
head(threads, 3) %>% knitr::kable()

threads$subreddit %>% table() %>% sort(decreasing = T) %>% head(20)


# search for subreddits
subreddit_list <- RedditExtractoR::find_subreddits('Haruki Murakami')
subreddit_list %>% 
  arrange(desc(subscribers)) %>% 
  .[1:25,c('subreddit','title','subscribers')] %>% 
  knitr::kable()

# using both subreddit and keyword
t_1 <- find_thread_urls(keywords= 'Haruki Murakami', 
                              subreddit = 'murakami', 
                              sort_by = 'relevance', 
                              period = 'all') %>% 
  drop_na()

rownames(t_1) <- NULL

t_2 <- find_thread_urls(keywords= 'Haruki Murakami', 
                        subreddit = 'HarukiMurakami', 
                        sort_by = 'relevance', 
                        period = 'all') %>% 
  drop_na()

rownames(t_2) <- NULL

t_3 <- find_thread_urls(keywords= 'Haruki Murakami', 
                        subreddit = 'MurakamiBookClub', 
                        sort_by = 'relevance', 
                        period = 'all') %>% 
  drop_na()

rownames(t_3) <- NULL


threads <- rbind(t_1, t_2, t_3)
save(threads, file = "Murakami.RData")

load("Murakami.RData")
# Sanitize text
threads %<>% 
  mutate(across(
    where(is.character),
    ~ .x %>%
      str_replace_all("\\|", "/") %>% 
      str_replace_all("\\n", " ") %>% 
      str_squish() 
  ))

head(threads, 3) %>% knitr::kable()

# get individual comments
threads_content <- get_thread_content(threads$url[1:4])
names(threads_content)
# check upvotes and downvotes
print(threads_content$threads[,c('upvotes','downvotes','up_ratio')])

# Sanitize text
threads_content$comments %<>%
  mutate(across(
    where(is.character),
    ~ .x %>%
      str_replace_all("\\|", "/") %>% 
      str_replace_all("\\n", " ") %>% 
      str_squish() 
  ))

head(threads_content$comments, 3) %>% knitr::kable()

# create new column: date
threads%<>% 
  mutate(date = as.POSIXct(date_utc)) %>%
  filter(!is.na(date))

# number of threads by year
threads %>% 
  ggplot(aes(x = date)) +
  geom_histogram(color="black", position = 'stack', binwidth = 3153600) +
  scale_x_datetime(date_labels = "%y",
                   breaks = seq(min(threads$date, na.rm = T), 
                                max(threads$date, na.rm = T), 
                                by = "1 year")) +
  theme_minimal()


# Word tokenization

# load list of stop words - from the tidytext package
data("stop_words")
# view random 50 words
print(stop_words$word[sample(1:nrow(stop_words), 100)])

# Regex that matches URL-type string
replace_reg <- "http[s]?://[A-Za-z\\d/\\.]+|&amp;|&lt;|&gt;"

words_clean <- threads %>% 
  # drop URLs
  mutate(text = str_replace_all(text, replace_reg, "")) %>%
  # Tokenization (word tokens)
  unnest_tokens(word, text, token = 'words') %>% 
  # drop stop words
  anti_join(stop_words, by = "word") %>% 
  # drop non-alphabet-only strings
  filter(str_detect(word, "[a-z]"))

# Check the number of rows after removal of the stop words. There should be fewer words now
print(
  glue::glue("Before: {nrow(words)}, After: {nrow(words_clean)}")
)

words_clean %>%
  count(word, sort = TRUE) %>%
  top_n(20, n) %>%
  mutate(word = reorder(word, n)) %>%
  ggplot(aes(x = word, y = n)) +
  geom_col() +
  xlab(NULL) +
  coord_flip() +
  labs(x = "words",
       y = "counts",
       title = "Unique wordcounts")

n <- 20 # number of words with color
h <- runif(n, 0, 1) # any color
s <- runif(n, 0.6, 1) # vivid
v <- runif(n, 0.3, 0.7) # neither too dark or bright

df_hsv <- data.frame(h = h, s = s, v = v)
pal <- apply(df_hsv, 1, function(x) hsv(x['h'], x['s'], x['v']))
pal <- c(pal, rep("grey", 10000))

words_clean %>% 
  count(word, sort = TRUE) %>% 
  wordcloud2(color = pal, 
             minRotation = 0, 
             maxRotation = 0, 
             ellipticity = 0.8)

# --- Tri-gram ---
words_3gram <- threads %>%
  mutate(text = str_replace_all(text, replace_reg, "")) %>%
  select(text) %>%
  unnest_tokens(output = paired_words,
                input = text,
                token = "ngrams",
                n = 3)
# Show ngrams with sorted values
words_3gram %>%
  count(paired_words, sort = TRUE) %>% 
  head(20) %>% 
  knitr::kable()

#separate the paired words into three columns
words_3gram_pair <- words_3gram %>%
  separate(paired_words, c("word1", "word2", "word3"), sep = " ")

# filter rows where there are stop words under word 1 column and word 2 column
words_3gram_pair_filtered <- words_3gram_pair %>%
  # drop stop words
  filter(!word1 %in% stop_words$word & !word2 %in% stop_words$word & !word3 %in% stop_words$word) %>% 
  # drop non-alphabet-only strings
  filter(str_detect(word1, "[a-z]") & str_detect(word2, "[a-z]") & str_detect(word3, "[a-z]"))

# Filter out words that are not encoded in ASCII
words_3gram_pair_filtered %<>% 
  filter(stri_enc_isascii(word1) & stri_enc_isascii(word2) & stri_enc_isascii(word3))

# Sort the new bi-gram (n=2) counts:
words_counts_3 <- words_3gram_pair_filtered %>%
  count(word1, word2, word3) %>%
  arrange(desc(n))

head(words_counts_3, 20) %>% 
  knitr::kable()

# plot word network
words_counts_3 %>%
  filter(n >= 3) %>%
  graph_from_data_frame() %>% 
  ggraph(layout = "fr") +
  geom_edge_link(aes(edge_alpha = .6, edge_width = n)) +
  geom_node_point(color = "darkslategray4", size = 3) +
  geom_node_text(aes(label = name), vjust = 1.8) +
  labs(title = "Word Networks",
       x = "", y = "")


# --- Bi-gram ---
words_2gram <- threads %>%
  mutate(text = str_replace_all(text, replace_reg, "")) %>%
  select(text) %>%
  unnest_tokens(output = paired_words,
                input = text,
                token = "ngrams",
                n = 2)
# Show ngrams with sorted values
words_2gram %>%
  count(paired_words, sort = TRUE) %>% 
  head(20) %>% 
  knitr::kable()

#separate the paired words into three columns
words_2gram_pair <- words_2gram %>%
  separate(paired_words, c("word1", "word2"), sep = " ")

# filter rows where there are stop words under word 1 column and word 2 column
words_2gram_pair_filtered <- words_2gram_pair %>%
  # drop stop words
  filter(!word1 %in% stop_words$word & !word2 %in% stop_words$word) %>% 
  # drop non-alphabet-only strings
  filter(str_detect(word1, "[a-z]") & str_detect(word2, "[a-z]"))

# Filter out words that are not encoded in ASCII
words_2gram_pair_filtered %<>% 
  filter(stri_enc_isascii(word1) & stri_enc_isascii(word2))

# Sort the new bi-gram (n=2) counts:
words_counts_2 <- words_2gram_pair_filtered %>%
  count(word1, word2) %>%
  arrange(desc(n))

head(words_counts_2, 20) %>% 
  knitr::kable()

# plot word network
words_counts_2 %>%
  filter(n >= 10) %>%
  graph_from_data_frame() %>% 
  ggraph(layout = "fr") +
  geom_edge_link(aes(edge_alpha = .6, edge_width = n)) +
  geom_node_point(color = "darkslategray4", size = 3) +
  geom_node_text(aes(label = name), vjust = 1.8) +
  labs(title = "Word Networks",
       x = "", y = "")


# --- Sentiment Analysis ---
threads_sentiment <- threads %>%
  filter(comments > 0) %>% 
  mutate(year = year(date_utc)) %$%
  sentiment_by(text, list(year)) %>% arrange(desc(year)) 

threads_sentiment %>% arrange(desc(ave_sentiment)) %>% knitr::kable()

plot(threads_sentiment)

ggplot(threads_sentiment, 
       aes(x = factor(year, levels = sort(unique(year), decreasing = TRUE)),
           y = ave_sentiment)) +
  geom_point() +
  geom_line(aes(group = 1)) +
  labs(x = "Year", y = "Average sentiment")


set.seed(123)   # optional: makes the random sample reproducible

sample_texts <- threads %>%
  filter(comments > 0) %>%                   # keep only posts used in your analysis
  slice_sample(n = 10) %>%                   # randomly select 10 posts
  mutate(sentiment = sentiment_by(text)$ave_sentiment)

sample_texts %>%
  select(date_utc, title, text, sentiment) %>% 
  knitr::kable(caption = "Random Sample of 10 Posts with Sentiment Scores")


# --- Plot 1: Sentiment frequency ---
threads_sentiments <- words_clean %>%
  inner_join(get_sentiments("nrc"), by = "word") %>%
  count(sentiment, sort = TRUE)

threads_sentiments %>%
  ggplot(aes(x = sentiment, y = n, fill = sentiment)) +
  geom_col(show.legend = FALSE) +
  labs(title = "Sentiment Analysis of Comments by NRC Categories", x = "Sentiment", y = "Frequency")


# --- Plot 2: Distribution of Sentiment Scores by Subreddits ---

# Calculate sentiment scores for each post
threads_sentiment_scores <- threads %>%
  filter(comments > 0) %>%
  select(subreddit, text, timestamp) %>%
  rowwise() %>%
  mutate(sentiment_score = sentiment_by(text)$ave_sentiment) %>%
  ungroup()

# Plot distribution curves for each subreddit
ggplot(threads_sentiment_scores, aes(x = sentiment_score, color = subreddit, fill = subreddit)) +
  geom_density(alpha = 0.3) +   # semi-transparent fill
  labs(
    title = "Distribution of Sentiment Scores Across Subreddits",
    x = "Sentiment Score",
    y = "Density",
    color = "Subreddit",
    fill = "Subreddit"
  ) +
  theme_minimal()


# --- Plot 3: Word cloud of positive words and negative words
# Prepare data again
nrc_posneg <- get_sentiments("nrc") %>%
  filter(sentiment %in% c("positive", "negative"))

words_sentiment <- words_clean %>%
  inner_join(nrc_posneg, by = "word")

positive_words <- words_sentiment %>%
  filter(sentiment == "positive") %>%
  count(word, sort = TRUE)

negative_words <- words_sentiment %>%
  filter(sentiment == "negative") %>%
  count(word, sort = TRUE)

# Create a side-by-side plotting window
par(mfrow = c(1, 2))

# Positive word cloud
wordcloud(
  words = positive_words$word,
  freq = positive_words$n,
  max.words = 150,
  scale = c(3, 0.5),
  colors = brewer.pal(8, "Greens")
)

title("Positive Words")

# Negative word cloud
wordcloud(
  words = negative_words$word,
  freq = negative_words$n,
  max.words = 150,
  scale = c(3, 0.5),
  colors = brewer.pal(8, "Reds")
)

title("Negative Words")

  
# Get NRC sentiments joined with your cleaned token list
words_sentiment <- words_clean %>%
  inner_join(get_sentiments("nrc"), by = "word") %>%
  filter(sentiment %in% c("positive", "negative"))

# Count frequencies for each sentiment type
word_compare <- words_sentiment %>%
  count(sentiment, word, sort = TRUE)

# Take top 20 from each category
top_compare <- word_compare %>%
  group_by(sentiment) %>%
  slice_max(n, n = 20) %>%
  ungroup()

# Visualize: side-by-side bar chart
ggplot(top_compare, aes(x = reorder(word, n), y = n, fill = sentiment)) +
  geom_col(show.legend = TRUE, position = "dodge") +
  coord_flip() +
  labs(
    title = "Comparison of Words in Positive vs Negative Texts",
    x = "Words",
    y = "Frequency",
    fill = "Sentiment"
  ) +
  theme_minimal()






# Reset plotting layout
par(mfrow = c(1, 1))












