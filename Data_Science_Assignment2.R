##############################################################
# Male Lonliness Project - Explorartory Data Analysis
##############################################################

#load packages
library(tidyverse)
library(dplyr)
library(tidyr)
library(ggplot2)
library(stringr)
library(car)
library(nortest)

#view and rename dataset
View(analysis_sample_no_F_tags)
eda_df <- analysis_sample_no_F_tags
summary(eda_df)

##############################################################
# Reddit EDA
##############################################################

#convert variables to numerical variables
eda_df <- eda_df %>%
  mutate(
    doc_id = as.character(doc_id),
    subreddit = factor(subreddit),
    doc_type = factor(doc_type),
    n_words = as.numeric(n_words),
    score = as.numeric(score),
    num_comments = as.numeric(num_comments),
    datetime_utc = as.POSIXct(
      sub("\\+00:00$", "", as.character(date)),
      format = "%Y-%m-%d %H:%M:%S",
      tz = "UTC"),
    year = as.integer(format(datetime_utc, "%Y")),
    hour_utc = as.integer(format(datetime_utc, "%H")),
    weekday_number = as.POSIXlt(datetime_utc)$wday,
    weekday_utc = factor(
      weekday_number,
      levels = 0:6,
      labels = c("Sunday", "Monday", "Tuesday", "Wednesday",
                 "Thursday", "Friday", "Saturday"),
      ordered = TRUE))

##############################################################
# 1. Data checks
##############################################################

#Check sample size, unique IDs, duplicate IDs/text, and blank text
eda_df %>%
  summarise(
    rows = n(),
    unique_documents = n_distinct(doc_id),
    duplicate_ids = sum(duplicated(doc_id)),
    repeated_text_rows = sum(duplicated(text)),
    missing_or_blank_text = sum(is.na(text) | trimws(text) == ""),
    unparsed_timestamps = sum(is.na(datetime_utc)))

#One repeated text row identified, check to see if it's a duplicate 
repeated_text_rows <- eda_df %>%
  add_count(text, name = "copies_of_text") %>%
  filter(copies_of_text > 1) %>%
  select(doc_id, subreddit, doc_type, date, title, copies_of_text, text) %>%
  arrange(text)

repeated_text_rows 
#same post but from 2 different subreddits (r/exredpill and r/ForeverAlone), therefore will retain both 

#Missingness in the main analysis fields
key_vars <- c(
  "text", "subreddit", "doc_type", "date",
  "year", "n_words", "score", "num_comments")

missing_table <- tibble(
  variable = key_vars,
  missing_n = vapply(key_vars, function(v) {
    x <- eda_df[[v]]
    sum(is.na(x) | (v == "text" & trimws(as.character(x)) == ""))}, 
    numeric(1))) %>%
  mutate(missing_percent = 100 * missing_n / nrow(eda_df))

missing_table #no missingness 


##############################################################
# 2. Dataset composition
##############################################################

#Counts and percentages by subreddit and document type
sample_composition <- eda_df %>%
  count(subreddit, doc_type) %>%
  group_by(subreddit) %>%
  mutate(percent_within_subreddit = 100 * n / sum(n)) %>%
  ungroup()

sample_composition

##############################################################
# 3. Distribution across years
##############################################################

year_summary <- eda_df %>%
  count(subreddit, year) %>%
  group_by(subreddit) %>%
  mutate(percent_within_subreddit = 100 * n / sum(n)) %>%
  ungroup()

print(year_summary, n=28)

ggplot(
  year_summary,
  aes(
    x = year,
    y = percent_within_subreddit,
    colour = subreddit,
    group = subreddit)) +
  geom_line() +
  geom_point() +
  scale_colour_manual(values = c(
    "AskMen" = "indianred",
    "exredpill" = "darkgreen",
    "ForeverAlone" = "cornflowerblue",
    "lonely" = "mediumpurple4")) +
  labs(
    x = "Year",
    y = "Percent of that subreddit’s sample",
    colour = "Subreddit") #ggplot showing increased number of posts from r/lonely in 2024

##############################################################
# 4. Time of day
##############################################################

#Hourly distribution within each subreddit/document type
hour_summary <- eda_df %>%
  count(subreddit, doc_type, hour_utc) %>%
  group_by(subreddit, doc_type) %>%
  mutate(percent = 100 * n / sum(n)) %>%
  ungroup()

ggplot(hour_summary, aes(x = hour_utc, y = percent, colour = subreddit)) +
  geom_line() +
  geom_point() +
  facet_wrap(~ doc_type) +
  scale_x_continuous(breaks = 0:23) +
  scale_colour_manual(values = c(
    "AskMen" = "indianred",
    "exredpill" = "darkgreen",
    "ForeverAlone" = "cornflowerblue",
    "lonely" = "mediumpurple4")) +
  labs(
    x = "Hour of day (UTC)",
    y = "Percent within subreddit and document type",
    colour = "Subreddit") #ggplot showing frequent time users post/comment

##############################################################
# 5. Engagement data
# num_comments is summarized among posts only.
##############################################################

eda_df %>%
  group_by(subreddit, doc_type) %>%
  summarise(
    n = n(),
    score_mean = mean(score, na.rm = TRUE),
    score_median = median(score, na.rm = TRUE),
    score_q1 = quantile(score, 0.25, na.rm = TRUE),
    score_q3 = quantile(score, 0.75, na.rm = TRUE),
    score_min = min(score, na.rm = TRUE),
    score_max = max(score, na.rm = TRUE),
    score_range = score_max - score_min,
    score_IQR = IQR(score, na.rm = TRUE),
    .groups = "drop") #reddit score

posts <- eda_df %>%
  filter(doc_type == "post")

posts %>%
  group_by(subreddit) %>%
  summarise(
    n_posts = n(),
    comments_mean = mean(num_comments, na.rm = TRUE),
    comments_median = median(num_comments, na.rm = TRUE),
    comments_q1 = quantile(num_comments, 0.25, na.rm = TRUE),
    comments_q3 = quantile(num_comments, 0.75, na.rm = TRUE),
    comments_min = min(num_comments, na.rm = TRUE),
    comments_max = max(num_comments, na.rm = TRUE),
    comments_range = comments_max - comments_min,
    .groups = "drop") #number of comments 

##############################################################
# 6. Distributions and assumptions
##############################################################

#Post measures from the three post subreddits
posts_only <- eda_df %>%
  filter(doc_type == "post")

post_measures <- posts_only %>%
  select(subreddit, doc_type, score, num_comments) %>%
  pivot_longer(
    cols = c(score, num_comments),
    names_to = "measure",
    values_to = "value")

#Add AskMen comment scores as their own group
askmen_score <- eda_df %>%
  filter(subreddit == "AskMen", doc_type == "comment") %>%
  transmute(
    subreddit,
    doc_type,
    measure = "score",
    value = score)

#Combine for plots and normality checks; keep group labels clear
assumption_measures <- bind_rows(post_measures, askmen_score) %>%
  filter(!is.na(value)) %>%
  mutate(group = interaction(subreddit, doc_type, sep = " — ", drop = TRUE))

#Histograms
ggplot(assumption_measures, aes(x = value)) +
  geom_histogram(bins = 40) +
  facet_grid(measure ~ group, scales = "free") +
  labs(x = "Value", y = "Number of records") #right skewed data

#Q–Q plots
ggplot(assumption_measures, aes(sample = value)) +
  stat_qq() +
  stat_qq_line() +
  facet_grid(measure ~ group, scales = "free") +
  labs(title = "Q–Q plots of numeric measures by subreddit and document type") #violates normality assumptions

#Kolmogorov–Smirnov tests
assumption_measures %>%
  group_by(measure, subreddit, doc_type) %>%
  summarise(
    n = sum(!is.na(value)),
    lillie_p = nortest::lillie.test(value[!is.na(value)])$p.value,
    .groups = "drop") #violates normality assumption

#Levene's test

#These compare the three post subreddits only
car::leveneTest(score ~ subreddit, data = posts_only)
car::leveneTest(num_comments ~ subreddit, data = posts_only)

#Correlations among numeric measures for posts
post_numeric <- posts_only %>%
  select(n_words, score, num_comments)

cor(post_numeric, use = "pairwise.complete.obs", method = "spearman")
cov(post_numeric, use = "pairwise.complete.obs")

##############################################################
# 7. Group comparisons
##############################################################

#Group comaprisons for number of comments
comments_data <- posts_only %>%
  filter(!is.na(subreddit), !is.na(num_comments)) %>%
  mutate(subreddit = droplevels(subreddit))

kw_comments <- kruskal.test(num_comments ~ subreddit, data = comments_data)
kw_comments

H_comments <- unname(kw_comments$statistic)
k_comments <- n_distinct(comments_data$subreddit)
n_comments <- nrow(comments_data)

epsilon_squared_comments <- max(0,
  (H_comments - k_comments + 1) / (n_comments - k_comments))
epsilon_squared_comments

pairwise.wilcox.test(
  comments_data$num_comments,
  comments_data$subreddit,
  p.adjust.method = "holm")

#Group comparisons for Reddit score
score_data <- posts_only %>%
  filter(!is.na(subreddit), !is.na(score)) %>%
  mutate(subreddit = droplevels(subreddit))

kw_score <- kruskal.test(score ~ subreddit, data = score_data)
kw_score

H_score <- unname(kw_score$statistic)
k_score <- n_distinct(score_data$subreddit)
n_score <- nrow(score_data)

epsilon_squared_score <- max(0,
  (H_score - k_score + 1) / (n_score - k_score))
epsilon_squared_score

pairwise.wilcox.test(
  score_data$score,
  score_data$subreddit,
  p.adjust.method = "holm")
