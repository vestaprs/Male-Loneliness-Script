##############################################################
# Male Lonlieness Project Analysis
##############################################################

#Load packages
library(dplyr)
library(stringr)
library(readr)
library(tidytext)
library(topicmodels)
library(lda)
library(tidyr)
library(ggplot2)
library(slam)
library(sandwich)
library(Matrix)
library(clue)

#Load and rename dataset
analysis_sample_no_F_tags <- readr::read_csv(
  "analysis_sample_no_F_tags.csv",
  show_col_types = FALSE)
View(analysis_sample_no_F_tags)

reddit_data <- analysis_sample_no_F_tags %>%
  mutate(subreddit = factor(subreddit),
         year = as.integer(year),
         text = coalesce(text, ""),
         year_index = year - 2020,
         log_words = log1p(n_words))

##############################################################
# EXPLORATORY DATA ANALYSIS
##############################################################

#1. Check missing values and duplicate text
missing_values <- tibble(
  variable = names(reddit_data),
  missing = sapply(reddit_data, function(x) sum(is.na(x))))
missing_values
sum(duplicated(reddit_data$text))
sum(!nzchar(str_trim(reddit_data$text)))
count(reddit_data, gender_tag)
count(reddit_data, subreddit, doc_type)

#2. Table 1: overall and by subreddit
print(table1 <- bind_rows(
  reddit_data %>% mutate(group = "Overall"),
  reddit_data %>% mutate(group = as.character(subreddit))) %>%
  group_by(group) %>%
  summarise(
    n = n(),
    posts = sum(doc_type == "post"),
    comments = sum(doc_type == "comment"),
    male_tag = sum(gender_tag == "M", na.rm = TRUE),
    mean_words = mean(n_words),
    sd_words = sd(n_words),
    median_words = median(n_words),
    q1_words = quantile(n_words, .25),
    q3_words = quantile(n_words, .75),
    median_score = median(score, na.rm = TRUE),
    q1_score = quantile(score, .25, na.rm = TRUE),
    q3_score = quantile(score, .75, na.rm = TRUE),
    median_post_comments = median(num_comments[doc_type == "post"], na.rm = TRUE), #comment counts are summarized for posts only
    .groups = "drop"))

#3. Annual distribution of sampled documents
print(year_summary <- reddit_data %>%
        count(subreddit, year) %>%
        group_by(subreddit) %>%
        mutate(percent_within_subreddit = 100 * n / sum(n)) %>%
        ungroup())

ggplot(year_summary,
  aes(x = year, y = percent_within_subreddit, colour = subreddit, group = subreddit)) +
  geom_line() +
  geom_point() +
  scale_colour_manual(values = c(
    "AskMen" = "indianred",
    "exredpill" = "darkgreen",
    "ForeverAlone" = "cornflowerblue",
    "lonely" = "mediumpurple4")) +
  labs(x = "Year", y = "Percent of that subreddit’s sample", colour = "Subreddit")

##############################################################
# Topic Modelling 
##############################################################

#1. Prepare one row of text per document
topic_data <- reddit_data %>%
  select(doc_id, text, subreddit, doc_type, year) %>%
  filter(str_trim(text) != "")

#2. Tokenize and remove stop words
custom_stop_words <- tibble(word = c("people", "life", "time", "lot"))

topic_tokens <- topic_data %>%
  select(doc_id, text) %>%
  unnest_tokens(word, text) %>%
  anti_join(stop_words, by = "word") %>%
  anti_join(custom_stop_words, by = "word") %>%
  filter(str_detect(word, "^[a-z]{2,}$")) %>%
  count(doc_id, word)

#3. Split documents before choosing the vocabulary
set.seed(42)
thread_ids <- unique(reddit_data$post_id)
train_threads <- sample(thread_ids, floor(.8 * length(thread_ids)))
train_ids <- reddit_data$doc_id[reddit_data$post_id %in% train_threads]

#Remove very rare and very common terms using training data only
vocabulary <- topic_tokens %>%
  filter(doc_id %in% train_ids) %>%
  group_by(word) %>%
  summarise(doc_frequency = n(), total_frequency = sum(n), .groups = "drop") %>%
  filter(doc_frequency >= 10,
         doc_frequency <= .65 * sum(topic_data$doc_id %in% train_ids)) %>%
  arrange(desc(total_frequency), word) %>%
  slice_head(n = 5000)

#4. Construct document-term matrix (same vocabulary for all models)
dtm <- topic_tokens %>%
  semi_join(vocabulary, by = "word") %>%
  cast_dtm(document = doc_id, term = word, value = n)
train_dtm <- dtm[rownames(dtm) %in% train_ids, ]
test_dtm <- dtm[!rownames(dtm) %in% train_ids, ]

cat("Documents in dataset:", nrow(reddit_data), "\n")
cat("Documents modelled:", nrow(dtm), "\n")
cat("Documents excluded:", nrow(reddit_data) - nrow(dtm), "\n")
cat("Terms:", ncol(dtm), "\n")
cat("Training documents:", nrow(train_dtm), "\n")
cat("Test documents:", nrow(test_dtm), "\n")
stopifnot(nrow(train_dtm) > 0, nrow(test_dtm) > 0, ncol(dtm) >= 15)

##############################################################
# TOPIC MODEL EVALUATION
##############################################################

#1. Helper functions for model fitting and top words
fit_lda <- function(data, k, seed = 42L, alpha = 0.5) {LDA(data, k = k, method = "Gibbs",
      control = list(seed = as.integer(seed), alpha = alpha, burnin = 500L,
                     iter = 1000L, thin = 1000L))}

get_top_words <- function(model, n_words = 10) {tidy(model, matrix = "beta") %>%
    group_by(topic) %>%
    slice_max(beta, n = n_words, with_ties = FALSE) %>%
    arrange(topic, desc(beta)) %>%
    ungroup()}

#2. Binary training DTM for UMass coherence
binary_dtm <- sparseMatrix(
  i = train_dtm$i, j = train_dtm$j,
  x = rep(1, length(train_dtm$v)),
  dims = dim(train_dtm), dimnames = dimnames(train_dtm))

document_frequency <- Matrix::colSums(binary_dtm)

#Mean log((co-occurrence + 1) / frequency of earlier-ranked word)
calculate_coherence <- function(words) {
  positions <- match(words, colnames(binary_dtm))
  cooccurrence <- as.matrix(Matrix::crossprod(binary_dtm[, positions, drop = FALSE]))
  pairs <- which(lower.tri(cooccurrence), arr.ind = TRUE)
  mean(log((cooccurrence[pairs] + 1) / document_frequency[positions[pairs[, 2]]]))}

calculate_jaccard <- function(a, b) {length(intersect(a, b)) / length(union(a, b))}

#3. Compare candidate topic counts
k_values <- c(6, 8, 10, 12)
model_results <- list()
candidate_words <- list()

for (k in k_values) {
  cat("Fitting k =", k, "\n")
  model_k <- fit_lda(train_dtm, k)
  words_k <- get_top_words(model_k)
  word_sets <- split(words_k$term, words_k$topic)
  
  coherence <- sapply(word_sets, calculate_coherence)
  diversity <- n_distinct(words_k$term) / nrow(words_k)
  pairs <- combn(seq_along(word_sets), 2)
  overlap <- apply(pairs, 2, function(pair) {calculate_jaccard(word_sets[[pair[1]]], word_sets[[pair[2]]])})
  
  model_results[[as.character(k)]] <- tibble(k = k,
    perplexity = topicmodels::perplexity(model_k, newdata = test_dtm),
    coherence = mean(coherence),
    diversity = diversity,
    mean_jaccard = mean(overlap),
    max_jaccard = max(overlap))
  
  candidate_words[[as.character(k)]] <- words_k %>% mutate(k = k)}

print(model_diagnostics <- bind_rows(model_results))
print(candidate_topics <- bind_rows(candidate_words))

#4. Plot model diagnostics
diagnostic_plot <- model_diagnostics %>%
  pivot_longer(-k, names_to = "metric", values_to = "value") %>%
  ggplot(aes(k, value)) +
  geom_line() + geom_point(size = 3) +
  facet_wrap(~metric, scales = "free_y") +
  scale_x_continuous(breaks = k_values) +
  labs(x = "Number of topics (k)", y = NULL) + theme_minimal()

diagnostic_plot #based on model diagnostics, k = 8 appears to be the most feasible
View(candidate_topics) #view candidate topic words

##############################################################
# FINAL TOPIC MODEL - k = 8
##############################################################

lda_model <- LDA(dtm, k = 8, method = "Gibbs",  
    control = list(seed = 42L, alpha = 0.5, burnin = 500L, iter = 1000L, thin = 1000L)) #8 topics
topic_words <- get_top_words(lda_model, 10) #top 10 words for each topic
print(topic_words, n = Inf)

#Summarize the top words for each topic
print(topic_summary <- topic_words %>%
  arrange(topic, desc(beta)) %>%
  group_by(topic) %>%
  summarise(
    top_words = paste(term, collapse = ", "),
    .groups = "drop"))

#1. Topic stability across random seeds
reference_top <- get_top_words(lda_model)
reference_words <- split(reference_top$term,
                         reference_top$topic)

seeds <- c(101L, 202L, 303L, 404L)
stability_results <- list()

for (seed in seeds) {alternative_model <- fit_lda(dtm, 8, seed, alpha = 0.5)
  alternative_top <- get_top_words(alternative_model)
  alternative_words <- split(alternative_top$term,
                             alternative_top$topic)
   similarity <- matrix(0, 8, 8)
  
  for (i in seq_len(8)) {for (j in seq_len(8)) {
      similarity[i, j] <- calculate_jaccard(
        reference_words[[i]], alternative_words[[j]])}}
  
  matched_topics <- as.integer(
    clue::solve_LSAP(similarity, maximum = TRUE))
  
  stability_results[[as.character(seed)]] <- tibble(seed = seed, topic = seq_len(8),
    matched_topic = matched_topics,
    jaccard = similarity[cbind(seq_len(8), matched_topics)])}

stability_table <- bind_rows(stability_results) #combine results across random seeds

#jaccard similarity for each topic
print(stability_summary <- stability_table %>%
  group_by(topic) %>%
  summarise(mean_jaccard = mean(jaccard),
    .groups = "drop")) #topic 1 and 6 have the highest stability, topics 3 and 4 have low stability
mean(stability_summary$mean_jaccard) #overall mean topic stability

#2. Representative documents for independent topic review
topic_scores <- tidy(lda_model, matrix = "gamma")
set.seed(42)
high_documents <- topic_scores %>%
  group_by(topic) %>%
  slice_max(gamma, n = 10, with_ties = FALSE) %>%
  ungroup()
moderate_documents <- topic_scores %>%
  filter(gamma >= .20, gamma <= .50) %>%
  anti_join(high_documents, by = c("topic", "document")) %>%
  group_by(topic) %>% slice_sample(n = 5) %>% ungroup()

topic_documents <- bind_rows(high_documents, moderate_documents) %>%
  left_join(topic_data, by = c("document" = "doc_id")) %>%
  select(topic, gamma, subreddit, doc_type, text) %>%
  mutate(proposed_label = "", notes = "")

#3. Topic labels and prevalence
topic_labels <- tibble(
  topic = 1:8, label = c("Personal relationship experiences",
    "Sexual and romantic relationships",
    "Friendship and social connection",
    "Dating and physical attractiveness",
    "Emotional experiences and distress",
    "Red Pill and gender ideology",
    "Mental health and psychological well-being",
    "Family, employment and life circumstances"))

print(topic_prevalence <- topic_scores %>%
  group_by(topic) %>%
  summarise(percent = 100 * mean(gamma), .groups = "drop") %>%
  left_join(topic_labels, by = "topic") %>%
  left_join(topic_words %>% group_by(topic) %>%
              summarise(top_words = paste(term, collapse = ", "), .groups = "drop"),
            by = "topic"))

#4. Topic prevalence by subreddit and year
topic_metadata <- topic_scores %>%
  left_join(topic_data %>% select(doc_id, subreddit, year), by = c("document" = "doc_id")) %>%
  left_join(topic_labels, by = "topic")

topics_by_subreddit <- topic_metadata %>%
  group_by(subreddit, topic, label) %>%
  summarise(percent = 100 * mean(gamma), .groups = "drop")

topics_by_year <- topic_metadata %>%
  group_by(year, topic, label) %>%
  summarise(percent = 100 * mean(gamma), .groups = "drop")

print(heatmap <- ggplot(topics_by_subreddit, aes(subreddit, label, fill = percent)) +
  geom_tile() + geom_text(aes(label = round(percent, 1))) +
  labs(x = NULL, y = NULL, fill = "%") + scale_fill_gradient(
    low = "white",
    high = "steelblue",
    name = "%"))

print(topic_trends <- ggplot(topics_by_year, aes(year, percent)) +
  geom_line() + geom_point() + facet_wrap(~label, scales = "free_y") +
  labs(x = "Year", y = "Mean topic membership (%)", caption = "2026 is incomplete.") + theme_minimal())


##############################################################
# DICTIONARY-BASED ANALYSIS
##############################################################

#1. Keyword dictionaries 
lexicon <- c(
  politics = "politic\\w*|government\\w*|election\\w*|vot(?:e|es|ed|ing|er|ers)|democrat\\w*|republican\\w*|conservative\\w*|liberal\\w*|left.wing|right.wing|far.right|far.left|political part(?:y|ies)|public polic(?:y|ies)|trump|biden|trudeau|politician\\w*|socialis\\w*|capitalis\\w*|populis\\w*",
  gender_ideology = "feminis\\w*|misogyn\\w*|misandr\\w*|patriarch\\w*|red[ -]?pill\\w*|black[ -]?pill\\w*|manosphere|incel\\w*|mgtow|andrew tate|gender roles?|traditional masculinity|toxic masculinity",
  economic = "cost of living|inflation|afford\\w*|unemploy\\w*|jobless\\w*|financial\\w*|poverty|minimum wage|wages?|housing|rent(?:s|al|ing)?|mortgage\\w*|debt\\w*|layoffs?|laid off|economic\\w*|recession\\w*|homeless\\w*|paycheck\\w*",
  loneliness = "lonel\\w*|alone|isolat\\w*|social disconnect\\w*|no friends?|no one to talk to|nobody to talk to|no social life",
  anger = "angry|anger|rage|furious|resent\\w*|hatred|hate|bitter\\w*",
  sadness = "sad\\w*|depress\\w*|hopeless\\w*|miserab\\w*|despair\\w*|grief|cry(?:ing)?|worthless\\w*",
  hope = "hopeful\\w*|optimis\\w*|encourag\\w*|recover\\w*|healing|improv\\w*|getting better",
  politics_strict = "politic\\w*|government\\w*|elections?|political part(?:y|ies)|public polic(?:y|ies)|trump|biden|trudeau|politician\\w*|left.wing|right.wing|far.right|far.left|socialis\\w*|capitalis\\w*|populis\\w*",
  economic_strict = "cost of living|inflation|unemploy\\w*|jobless\\w*|financial (?:stress|insecurity|hardship|struggle\\w*|problem\\w*|difficult\\w*|burden|instability)|poverty|minimum wage|housing (?:cost\\w*|crisis|insecurity|affordability)|rent (?:increase\\w*|cost\\w*|price\\w*)|(?:can.t|cannot|couldn.t|unable to) afford|mortgage\\w*|debt\\w*|layoffs?|laid off|economic (?:insecurity|hardship|crisis|downturn|inequality)|recession\\w*|homeless\\w*|paycheck\\w*")

#2. Create binary dictionary indicators
for (category in names(lexicon)) {
  pattern <- paste0(
    "(*UCP)\\b(?:", lexicon[[category]], ")\\b")
  
  reddit_data[[category]] <- as.integer(
    grepl(
      pattern,
      reddit_data$text,
      perl = TRUE,
      ignore.case = TRUE))}

#Select primary categories
primary_categories <- c(
  "politics",
  "economic",
  "gender_ideology",
  "loneliness")

colSums(reddit_data[primary_categories]) #dictionary matches

#3. Compare broad and strict dictionary trends
dictionary_sensitivity <- reddit_data %>%
  select(year,
    politics,
    politics_strict,
    economic,
    economic_strict) %>%
  pivot_longer(
    -year,
    names_to = "dictionary",
    values_to = "mention") %>%
  group_by(year, dictionary) %>%
  summarise(
    n = n(),
    matches = sum(mention),
    percent = 100 * mean(mention),
    .groups = "drop") %>%
  mutate(
    category = if_else(
      str_detect(dictionary, "^politics"),
      "Political references",
      "Economic references"),
    
    definition = if_else(
      str_detect(dictionary, "_strict$"),
      "Strict",
      "Broad"))

#Plot sensitivity analysis
ggplot(dictionary_sensitivity,
       aes(x = year,
           y = percent,
           colour = definition)) +
  geom_line() +
  geom_point(size = 2) +
  facet_wrap(~category) +
  scale_x_continuous(breaks = 2020:2026) +
  labs(
    x = "Year",
    y = "Documents with keyword mentions (%)",
    colour = "Dictionary definition",
    caption = "2026 is incomplete.") +
  theme_minimal()

##############################################################
# DICTIONARY TRENDS AND REGRESSION
##############################################################

#1. Annual and subreddit-specific keyword proportions
keyword_data <- reddit_data %>%
  select(doc_id, year, subreddit, all_of(primary_categories)) %>%
  pivot_longer(all_of(primary_categories), names_to = "category", values_to = "mention")

annual_mentions <- keyword_data %>%
  group_by(year, category) %>%
  summarise(n = n(), matches = sum(mention), percent = 100 * mean(mention), .groups = "drop")

subreddit_mentions <- keyword_data %>%
  group_by(subreddit, year, category) %>%
  summarise(n = n(), matches = sum(mention), percent = 100 * mean(mention), .groups = "drop")

print(keyword_trends <- ggplot(annual_mentions, aes(year, percent, colour = category)) +
  geom_line() + geom_point() +
  labs(x = "Year", y = "Documents with keyword mentions (%)", colour = NULL,
       caption = "Sample proportions; 2026 is incomplete.") + theme_minimal())

#Plot annual keyword trends by category
ggplot(annual_mentions, aes(x = year, y = percent)) +
  geom_line(colour = "steelblue") +
  geom_point(colour = "steelblue", size = 2) +
  facet_wrap(~category,
    scales = "free_y",
    ncol = 2,
    labeller = as_labeller(c(
      economic = "Economic references",
      politics = "Political references",
      gender_ideology = "Gender ideology",
      loneliness = "Loneliness references"))) +
  scale_x_continuous(breaks = 2020:2026) +
  labs(x = "Year", y = "Documents with keyword mentions (%)",
    caption = "Sample proportions; 2026 is incomplete.") + theme_minimal()

#2. Adjusted logistic regression helper
fit_odds_ratio <- function(data, outcome, predictors, term, sample_name) {
  data <- droplevels(data)
  if (nlevels(data$subreddit) < 2) predictors <- setdiff(predictors, "subreddit")
  if (sum(data[[outcome]]) < 20 || sum(1 - data[[outcome]]) < 20 ||
      n_distinct(data[[term]]) < 2 || any(table(data$subreddit, data[[outcome]]) == 0)) return(NULL)
  
  model <- glm(reformulate(predictors, response = outcome), data = data, family = binomial())
  if (!model$converged || any(!is.finite(coef(model))) || any(abs(coef(model)) > 20)) return(NULL)
  
  variance <- sandwich::vcovCL(model, cluster = data$post_id, type = "HC1")
  estimate <- unname(coef(model)[term])
  se <- sqrt(variance[term, term])
  if (!is.finite(se) || se <= 0) return(NULL)
  
  tibble(sample = sample_name, outcome = outcome, predictor = term,
         n = nrow(data), events = sum(data[[outcome]]),
         OR = exp(estimate), lower = exp(estimate - 1.96 * se),
         upper = exp(estimate + 1.96 * se), p = 2 * pnorm(-abs(estimate / se)))}

#3. Temporal models: odds of a keyword mention per calendar year
outcomes <- c("politics", "economic", "gender_ideology")
print(trend_models <- bind_rows(lapply(outcomes, function(outcome) {
  fit_odds_ratio(reddit_data, outcome, c("year_index", "subreddit", "log_words"),
                 "year_index", "All documents")})) %>% mutate(p_BH = p.adjust(p, method = "BH")))

print(forest_plot <- ggplot(trend_models, aes(OR, outcome)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_segment(aes(x = lower, xend = upper, yend = outcome)) +
  geom_point(size = 3) + scale_x_log10() +
  labs(x = "Adjusted odds ratio per year (95% CI)", y = NULL) + theme_minimal())

#4. Sensitivity analyses
sensitivity_samples <- list(
  exclude_exredpill = filter(reddit_data, subreddit != "exredpill"),
  exclude_2026 = filter(reddit_data, year < 2026),
  posts_only = filter(reddit_data, doc_type == "post"),
  explicit_loneliness = filter(reddit_data, loneliness == 1))

sensitivity_results <- list()
for (sample_name in names(sensitivity_samples)) {
  sensitivity_results[[sample_name]] <- bind_rows(lapply(outcomes, function(outcome) {
    fit_odds_ratio(sensitivity_samples[[sample_name]], outcome,
                   c("year_index", "subreddit", "log_words"), "year_index", sample_name)}))}
strict_results <- bind_rows(lapply(c("politics_strict", "economic_strict"), function(outcome) {
  fit_odds_ratio(reddit_data, outcome, c("year_index", "subreddit", "log_words"),
                 "year_index", "Strict definitions")}))
print(sensitivity_table <- bind_rows(bind_rows(sensitivity_results), strict_results) %>%
  group_by(sample) %>% mutate(p_BH = p.adjust(p, method = "BH")) %>% ungroup())

#5. Secondary analysis: economic and political/ideological co-occurrence
print(cooccurrence <- reddit_data %>%
  group_by(economic) %>%
  summarise(n = n(), political_mentions = sum(politics),
            political_percent = 100 * mean(politics), .groups = "drop"))

print(association_models <- bind_rows(lapply(c("politics", "gender_ideology"), function(outcome) {
  fit_odds_ratio(reddit_data, outcome,
                 c("economic", "loneliness", "year_index", "subreddit", "log_words"),
                 "economic", "All documents")})) %>% mutate(p_BH = p.adjust(p, method = "BH")))

##############################################################
#Overall prevalence of emotion-related keywords
##############################################################

emotion_categories <- c("anger", "sadness", "hope")

print(emotion_summary <- reddit_data %>%
  select(all_of(emotion_categories)) %>%
  pivot_longer(everything(),
    names_to = "emotion",
    values_to = "mention") %>%
  group_by(emotion) %>%
  summarise(n = n(),
    matches = sum(mention),
    percent = 100 * mean(mention),
    .groups = "drop"))

#1. Emotion-related keyword mentions over time
print(emotion_trends <- reddit_data %>%
  select(year, all_of(emotion_categories)) %>%
  pivot_longer(-year,
    names_to = "emotion",
    values_to = "mention") %>%
  group_by(year, emotion) %>%
  summarise(n = n(),
    matches = sum(mention),
    percent = 100 * mean(mention),
    .groups = "drop"))

#2. Plot emotional language over time
ggplot(emotion_trends, aes(x = year, y = percent, colour = emotion)) +
  geom_line() + geom_point(size = 2) + scale_colour_manual(values = c(
      anger = "indianred",
      sadness = "steelblue",
      hope = "seagreen"),
    labels = c(
      anger = "Anger",
      sadness = "Sadness",
      hope = "Hope")) +
  scale_x_continuous(breaks = 2020:2026) +
  labs(x = "Year", y = "Documents with keyword mentions (%)",
    colour = NULL,
    caption = "Sample proportions; 2026 is incomplete.") + theme_minimal()

#3. Emotion-related keyword mentions by subreddit
print(emotion_by_subreddit <- reddit_data %>%
  select(subreddit, all_of(emotion_categories)) %>%
  pivot_longer(-subreddit,
    names_to = "emotion",
    values_to = "mention") %>%
  group_by(subreddit, emotion) %>%
  summarise(n = n(),
    matches = sum(mention),
    percent = 100 * mean(mention),
    .groups = "drop"))

#4. Heatmap of emotional language by subreddit
ggplot(emotion_by_subreddit, aes(x = subreddit, y = emotion, fill = percent)) +
  geom_tile(colour = "white") + geom_text(aes(label = sprintf("%.1f", percent))) +
  scale_fill_gradient(
    low = "white",
    high = "steelblue",
    name = "%") +
  scale_y_discrete(labels = c(
      anger = "Anger",
      sadness = "Sadness",
      hope = "Hope")) +
  labs(x = "Subreddit", y = NULL) +
  theme_minimal() +
  theme(panel.grid = element_blank())
