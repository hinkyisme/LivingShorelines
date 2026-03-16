require(tidyverse)x # general data wrangling
require(ggpubr) # general plotting
require(janitor) # for tabyl() to get counts of various things
require(tidytext) # for word analysis in tidyverse
require(wordcloud) # for word clouds

test <- read_csv("LivingShorelinesAcceptanceSurvey.csv")

custom_stop <- tibble(
  word = c("living", "shoreline", "shorelines", "ls", "livingshoreline")
) # this is to remove words that are common specifically to our dataset regarding
# sentiment, and word cloud(s)

tabyl(test$`What is your current major?`) # to see if we can parse responses based off major, probably not enough n's.

word_test <- test %>% unnest_tokens(word, `What aspects of the media might prevent acceptance of living shorelines?`) %>% 
  anti_join(stop_words, by = "word") %>% anti_join(custom_stop) # unnest words in a response, In your own words, describe what a living shoreline is.

word_counts <- word_test %>% count(word, sort = TRUE) %>% filter(!is.na(word)) # count those words and put them into a table

p1 <- word_counts %>%
  top_n(15) %>%
  ggplot(aes(x = reorder(word, n), y = n)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs( x = "Word", y = "Frequency") + theme_bw() + theme(plot.margin = margin(20, 10, 10, 10))
# plot most common words

sentiment_scores <- word_counts %>%
  inner_join(get_sentiments("bing"), by = "word") %>%
  count(word, sentiment, sort = TRUE)
# get sentiments

p2 <- sentiment_scores %>%
  ggplot(aes(x = sentiment, fill = sentiment)) +
  geom_bar() +
  labs(x = "Sentiment", y = "Count") + theme_bw() + theme(plot.margin = margin(20, 10, 10, 10))
  
# plot sentiment scores

p3 <- word_counts %>%
  count(word) %>%
  with(wordcloud(word, n, max.words = 100))
# wordcloud for word counts

# combine sentiment with commonly used words.

multiplot <- ggarrange(p1, p2, ncol = 2, nrow = 1) #, padding = 0.02
annotate_figure(multiplot, top = text_grob("What Prevents Living Shoreline Implementation?", face = "bold", size = 18)) # , padding = unit(c(1, 1, 1, 1), "cm")
# to combine more questions together into a plot

test_long <- test %>%
  pivot_longer(everything(), names_to = "question",
               values_to = "response")

word_counts <- test_long %>%
  unnest_tokens(word, response) %>%
  anti_join(stop_words) %>%
  count(question, word, sort = TRUE)

top_words <- word_counts %>%
  group_by(question) %>%
  slice_max(n, n = 10) %>%
  ungroup()

top_words %>%
  ggplot(aes(x = reorder_within(word, n, question), 
             y = n, 
             fill = question)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~question, scales = "free_y") +
  scale_x_reordered() +
  labs(x = "Word", y = "Count", 
       title = "Top Words Across Survey Questions") +
  coord_flip()

