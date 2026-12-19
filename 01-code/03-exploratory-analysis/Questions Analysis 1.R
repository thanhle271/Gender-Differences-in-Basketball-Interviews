#import the data
install.packages("tidytext")
library(tidyverse)
library(tidytext)

all_data <- read_csv("all_data.csv")
all_data

# ------------------------------------------------------------
# 3. CHECK THE DATA
# ------------------------------------------------------------

# View the first few rows
head(all_data)

# Check number of rows and columns
dim(all_data)

# Check column names
names(all_data)

# Look at the structure of the dataset
glimpse(all_data)


# ------------------------------------------------------------
# 4. CHECK THE FOUR RESEARCH GROUPS
# ------------------------------------------------------------

# Count the number of questions in each group:
#
# College Female
# College Male
# Pro Female
# Pro Male

all_data %>%
  count(League, Gender)


# ------------------------------------------------------------
# 5. CREATE QUESTION WORD COUNT
# ------------------------------------------------------------

# Count the number of words in each question.
#
# "\\S+" means a sequence of non-space characters.
# This gives us an approximate number of words in each question.
#
# Example:
# "How did you feel about the game?"
# -> 7 words

all_data <- all_data %>%
  mutate(
    Question_Word_Count = str_count(Question, "\\S+")
  )

all_data
# ------------------------------------------------------------
# 6. CREATE A UNIQUE EVENT ID
# ------------------------------------------------------------

# We decided that an interview event should be identified by:
#
# Event + Date + City
#
# We combine these three variables into Event_ID.
#
# This prevents two interviews with the same Event name
# but different dates or locations from being treated as
# the same event.

all_data <- all_data %>%
  mutate(
    Event_ID = paste(Event, Date, City, sep = "_")
  )

# ------------------------------------------------------------
# 7. COUNT UNIQUE EVENTS FOR EACH GROUP
# ------------------------------------------------------------

# Count how many unique interview events are represented
# in each of the four groups.

all_data %>%
  group_by(League, Gender) %>%
  summarise(
    Unique_Events = n_distinct(Event_ID),
    .groups = "drop"
  )


# ------------------------------------------------------------
# 8. CREATE DESCRIPTIVE SUMMARY
# ------------------------------------------------------------

# Before doing text mining, we need to understand the size
# and structure of each group.
#
# Questions:
# Total number of questions in the group.
#
# Unique_Events:
# Number of unique Event + Date + City combinations.
#
# Total_Words:
# Total number of words appearing in questions.
#
# Mean_Words:
# Average question length.
#
# Median_Words:
# Median question length. This is useful because extremely
# long questions can affect the mean.
#
# Min_Words / Max_Words:
# Shortest and longest questions.

summary <- all_data %>%
  group_by(League, Gender) %>%
  summarise(
    Questions = n(),
    Unique_Events = n_distinct(Event_ID),
    Total_Words = sum(Question_Word_Count),
    Mean_Words = mean(Question_Word_Count),
    Median_Words = median(Question_Word_Count),
    Min_Words = min(Question_Word_Count),
    Max_Words = max(Question_Word_Count),
    .groups = "drop"
  )

# ------------------------------------------------------------
# 9. DISPLAY THE SUMMARY
# ------------------------------------------------------------

summary

# ============================================================
# 10. TOKENIZE THE INTERVIEW QUESTIONS
# ============================================================

# PURPOSE:
#
# Right now, each row in all_data represents ONE complete
# interview question.
#
# Example:
#
# ID                 League    Gender    Question
# ---------------------------------------------------------------
# college_female_1   College   Female    How did you feel about
#                                         the game?
#
#
# For text analysis, we want to break each question into
# individual words.
#
# This process is called TOKENIZATION.
#
#
# unnest_tokens() comes from the tidytext package.
#
# output = word
#     Creates a new column called "word"
#
# input = Question
#     Tells R that the text we want to tokenize is stored
#     in the Question column.


question_words <- all_data %>%
  unnest_tokens(
    output = word,
    input = Question
  )


# ============================================================
# WHAT HAPPENED?
# ============================================================

# Before tokenization:
#
# Question:
#
# "How did you feel about the game?"
#
#
# After tokenization:
#
# word
# -----
# how
# did
# you
# feel
# about
# the
# game
#
#
# Each word is now its OWN ROW.
#
# Importantly, variables such as:
#
# ID
# Interviewee
# League
# Gender
# Event
# Date
# City
# Event_ID
#
# remain attached to the word.
#
# This allows us to later compare words between:
#
# College Female
# College Male
# Pro Female
# Pro Male


# ============================================================
# CHECK THE RESULT
# ============================================================

# Display the first 20 words

question_words %>%
  select(
    ID,
    League,
    Gender,
    word
  ) %>%
  head(20)
# ============================================================
# 11. REMOVE STOP WORDS
# ============================================================

# Stop words are extremely common words that usually provide
# little information about the TOPIC of a text.
#
# Examples:
#
# the
# a
# an
# and
# of
# to
# is
# was
# in
#
# If we count words without removing stop words, our most
# frequent words will probably be words such as "the", "you",
# "and", etc.
#
# That makes it difficult to identify meaningful topics.
#
#
# tidytext contains a dataset called "stop_words".
#
# anti_join() removes every word from question_words that
# appears in the stop_words dataset.
#
#
# IMPORTANT:
#
# We create a NEW dataframe called question_words_clean.
#
# We DO NOT change question_words.
#
# Therefore:
#
# question_words
#     = ALL words
#
# question_words_clean
#     = words after standard stop words are removed


question_words_clean <- question_words %>%
  anti_join(
    stop_words,
    by = "word"
  )


# Look at the first 20 cleaned words

question_words_clean %>%
  select(ID, League, Gender, word) %>%
  head(20)



# ============================================================
# 12. COUNT WORD FREQUENCY
# ============================================================

# Now we want to know:
#
# "Which words appear most frequently in questions?"
#
# But we DON'T want to mix all interviews together.
#
# We want separate counts for:
#
# College Female
# College Male
# Pro Female
# Pro Male
#
#
# count() groups observations according to:
#
# League
# Gender
# word
#
# and creates a variable called "n".
#
# "n" tells us how many times that word appears.


word_counts <- question_words_clean %>%
  count(
    League,
    Gender,
    word,
    sort = TRUE
  )


# Display results

word_counts



# ============================================================
# HOW TO READ word_counts
# ============================================================

# You may see something like:
#
#
# League     Gender     word        n
# ------------------------------------
# Pro        Male       game       500
# Pro        Male       team       420
# College    Female     game       120
# College    Female     team       100
#
#
# "n" is the RAW NUMBER OF TIMES the word appears.
#
#
# HOWEVER:
#
# We should NOT immediately conclude:
#
# "Male athletes are asked about games more often."
#
# Why?
#
# Because your datasets have different sizes.
#
# Your Pro Male dataset contains substantially more questions
# than some of the other groups.
#
# More text naturally produces larger word counts.
#
# Therefore, we need RELATIVE FREQUENCY.



# ============================================================
# 13. CALCULATE RELATIVE WORD FREQUENCY
# ============================================================

# This is one of the most important steps in your analysis.
#
#
# Suppose:
#
# Pro Male contains 20,000 cleaned words
#
# and "team" appears 400 times.
#
#
# Frequency:
#
# 400 / 20,000 = 0.02
#
# So "team" represents 2% of the cleaned words.
#
#
# We can make this easier to interpret by reporting the
# frequency per 1,000 words:
#
# 0.02 * 1000 = 20
#
#
# Interpretation:
#
# "team" appears approximately 20 times per 1,000
# cleaned words.
#
#
# This allows groups of different sizes to be compared
# more fairly.


word_frequency <- word_counts %>%
  
  # Perform the calculation separately for each of our
  # four research groups
  
  group_by(League, Gender) %>%
  
  mutate(
    
    # Total number of CLEANED word tokens in the group
    #
    # Example:
    # College Female = 4,000 cleaned words
    
    Total = sum(n),
    
    
    # Relative frequency of this particular word
    #
    # Example:
    # team = 100
    # total = 4,000
    #
    # 100 / 4000 = 0.025
    
    Proportion = n / Total,
    
    
    # Convert the proportion into occurrences
    # per 1,000 cleaned words
    #
    # 0.025 * 1000 = 25
    
    Per_1000_Words = Proportion * 1000
  ) %>%
  
  ungroup()


# Display results

view(word_frequency)



# ============================================================
# HOW TO READ word_frequency
# ============================================================

# You will now have columns similar to:
#
#
# League   Gender   word   n    Total    Proportion   Per_1000_Words
#
#
# Example:
#
# College  Female   team   100   4000      .025            25
#
#
# Interpretation:
#
# The word "team" appeared:
#
# 100 times total
#
# and
#
# 25 times per 1,000 cleaned words.
#
#
# For comparisons between groups, Per_1000_Words is much
# more useful than n.



# ============================================================
# 14. FIND THE TOP 15 WORDS FOR EACH GROUP
# ============================================================

# Now we want to identify the most frequently used
# content words within each group.
#
#
# We first group by:
#
# League + Gender
#
#
# Then slice_max() selects the 15 words with the highest
# Per_1000_Words value from EACH group.


top_words <- word_frequency %>%
  
  group_by(League, Gender) %>%
  
  slice_max(
    
    # Rank words according to relative frequency
    
    order_by = Per_1000_Words,
    
    
    # Keep the top 15
    
    n = 15,
    
    
    # Make sure exactly 15 are returned even if
    # some words have identical frequencies
    
    with_ties = FALSE
  ) %>%
  
  ungroup()


# Display the result

top_words_display <- top_words %>%
  mutate(
    Group = paste(League, Gender)
  ) %>%
  group_by(Group) %>%
  arrange(desc(Per_1000_Words)) %>%
  mutate(Rank = row_number()) %>%
  ungroup() %>%
  select(Rank, Group, word) %>%
  pivot_wider(
    names_from = Group,
    values_from = word
  )

view(top_words_display)



# ============================================================
# WHAT top_words TELLS US
# ============================================================

# You should now have 15 words for each group:
#
#
# COLLEGE FEMALE
# ----------------
# game
# team
# players
# ...
#
#
# COLLEGE MALE
# ----------------
# game
# team
# season
# ...
#
#
# PRO FEMALE
# ----------------
# draft
# team
# career
# ...
#
#
# PRO MALE
# ----------------
# game
# defense
# season
# ...
#
#
# NOTE:
#
# Those are only examples.
#
# Your actual results determine what conclusions we can make.



# ============================================================
# 15. SORT THE TOP WORDS
# ============================================================

# Arrange the results so they are easier to read.
#
# First:
# League
#
# Then:
# Gender
#
# Then:
# Highest relative frequency to lowest


top_words <- top_words %>%
  arrange(
    League,
    Gender,
    desc(Per_1000_Words)
  )


# Display

top_words



# ============================================================
# 16. CREATE A SINGLE GROUP VARIABLE
# ============================================================

# Right now we have two variables:
#
# League:
#     College
#     Pro
#
# Gender:
#     Female
#     Male
#
#
# For later text-analysis methods, it is convenient to
# combine these into ONE variable.
#
#
# The new variable will contain:
#
# College Female
# College Male
# Pro Female
# Pro Male


all_data <- all_data %>%
  mutate(
    Group = paste(League, Gender)
  )


# Check that the four groups were created correctly

all_data %>%
  count(Group)



# ============================================================
# 17. ADD GROUP TO THE TOKENIZED DATA
# ============================================================

# We also want our tokenized dataset to contain Group.
#
# Since League and Gender already exist in question_words,
# we can create Group directly.


question_words <- question_words %>%
  mutate(
    Group = paste(League, Gender)
  )


question_words_clean <- question_words_clean %>%
  mutate(
    Group = paste(League, Gender)
  )


# Check

question_words_clean %>%
  count(Group)



# ============================================================
# 18. CHECK HOW MANY CLEANED WORDS EACH GROUP HAS
# ============================================================

# This tells us the total number of tokens remaining
# AFTER stop words have been removed.
#
# This is useful because it shows how different the
# amount of text is across the four groups.


clean_word_totals <- question_words_clean %>%
  count(
    League,
    Gender,
    name = "Clean_Words"
  )


clean_word_totals



# ============================================================
# 19. CHECK VOCABULARY SIZE
# ============================================================

# Vocabulary size = number of UNIQUE words used in each group.
#
# For example:
#
# If "game" appears 500 times, it still counts as only
# ONE unique vocabulary word.
#
#
# This gives us a basic description of the language used
# in each group.


vocabulary_size <- question_words_clean %>%
  group_by(League, Gender) %>%
  summarise(
    Unique_Words = n_distinct(word),
    .groups = "drop"
  )


vocabulary_size



# ============================================================
# 20. COMBINE BASIC TEXT STATISTICS
# ============================================================

# Combine cleaned word totals and vocabulary size
# into one table.


text_summary <- clean_word_totals %>%
  left_join(
    vocabulary_size,
    by = c("League", "Gender")
  )


text_summary


# ============================================================
# 17. COMPARE FEMALE VS. MALE WORD FREQUENCY
# ============================================================

# PURPOSE:
#
# So far, we have looked at the most common words in each
# of the four groups:
#
# College Female
# College Male
# Pro Female
# Pro Male
#
# Now we want to DIRECTLY compare Female vs. Male.
#
# We do this separately for:
#
# 1. College
# 2. Pro
#
#
# IMPORTANT:
#
# We use Per_1000_Words instead of raw word counts (n).
#
# This is necessary because the groups contain different
# amounts of text.
#
# Example:
#
# Female:
# "coach" = 20 times per 1,000 words
#
# Male:
# "coach" = 10 times per 1,000 words
#
# This tells us "coach" is relatively more common in
# questions in the Female group.


gender_comparison <- word_frequency %>%
  
  # Keep only the variables needed for this comparison
  select(
    League,
    Gender,
    word,
    n,
    Per_1000_Words
  ) %>%
  
  # Put Female and Male values into separate columns
  #
  # Before:
  #
  # League   Gender   word   n    Per_1000_Words
  # College  Female   game   58       29.7
  # College  Male     game   40       20.1
  #
  #
  # After:
  #
  # League   word   Female_Frequency   Male_Frequency
  # College  game        29.7               20.1
  
  pivot_wider(
    names_from = Gender,
    values_from = c(n, Per_1000_Words),
    values_fill = 0
  )


# View the result
gender_comparison



# ============================================================
# 18. RENAME COLUMNS FOR EASIER READING
# ============================================================

# pivot_wider() creates columns such as:
#
# n_Female
# n_Male
# Per_1000_Words_Female
# Per_1000_Words_Male
#
# We rename the frequency columns to make later code
# easier to understand.


gender_comparison <- gender_comparison %>%
  rename(
    Female_Count = n_Female,
    Male_Count = n_Male,
    Female_Per_1000 = Per_1000_Words_Female,
    Male_Per_1000 = Per_1000_Words_Male
  )


gender_comparison



# ============================================================
# 19. CALCULATE THE FEMALE - MALE DIFFERENCE
# ============================================================

# Calculate:
#
# Female frequency - Male frequency
#
#
# If Difference > 0:
#
# The word appears relatively MORE often in questions
# in the Female group.
#
#
# If Difference < 0:
#
# The word appears relatively MORE often in questions
# in the Male group.
#
#
# If Difference is close to 0:
#
# The word is used at approximately the same rate.


gender_comparison <- gender_comparison %>%
  mutate(
    Difference = Female_Per_1000 - Male_Per_1000
  )


gender_comparison



# ============================================================
# 20. REMOVE EXTREMELY RARE WORDS
# ============================================================

# Rare words can create misleading results.
#
# For example:
#
# A word appearing:
#
# Female = 2 times
# Male   = 0 times
#
# technically has a gender difference, but there is not
# enough evidence to consider it an important pattern.
#
#
# Therefore, we require a word to appear at least
# 5 times across Female + Male within that League.
#
# You can change 5 later if necessary.


gender_comparison_filtered <- gender_comparison %>%
  mutate(
    Total_Count = Female_Count + Male_Count
  ) %>%
  filter(
    Total_Count >= 5
  )


gender_comparison_filtered



# ============================================================
# 21. COLLEGE:
# WORDS RELATIVELY MORE COMMON IN FEMALE QUESTIONS
# ============================================================

# Positive Difference means the word is relatively
# more frequent in College Female questions.


college_more_female <- gender_comparison_filtered %>%
  
  filter(
    League == "College",
    Difference > 0
  ) %>%
  
  arrange(
    desc(Difference)
  ) %>%
  
  slice_head(
    n = 15
  )


college_more_female



# ============================================================
# 22. COLLEGE:
# WORDS RELATIVELY MORE COMMON IN MALE QUESTIONS
# ============================================================

# Negative Difference means the word is relatively
# more frequent in College Male questions.
#
# arrange(Difference) puts the most negative values first.


college_more_male <- gender_comparison_filtered %>%
  
  filter(
    League == "College",
    Difference < 0
  ) %>%
  
  arrange(
    Difference
  ) %>%
  
  slice_head(
    n = 15
  )


college_more_male



# ============================================================
# 23. PRO:
# WORDS RELATIVELY MORE COMMON IN FEMALE QUESTIONS
# ============================================================


pro_more_female <- gender_comparison_filtered %>%
  
  filter(
    League == "Pro",
    Difference > 0
  ) %>%
  
  arrange(
    desc(Difference)
  ) %>%
  
  slice_head(
    n = 15
  )


pro_more_female



# ============================================================
# 24. PRO:
# WORDS RELATIVELY MORE COMMON IN MALE QUESTIONS
# ============================================================


pro_more_male <- gender_comparison_filtered %>%
  
  filter(
    League == "Pro",
    Difference < 0
  ) %>%
  
  arrange(
    Difference
  ) %>%
  
  slice_head(
    n = 15
  )


pro_more_male



# ============================================================
# 25. CREATE CLEAN DISPLAY TABLES
# ============================================================

# Keep only the most useful columns so the results are
# easier to read.


college_more_female_display <- college_more_female %>%
  select(
    word,
    Female_Count,
    Male_Count,
    Female_Per_1000,
    Male_Per_1000,
    Difference
  )


college_more_male_display <- college_more_male %>%
  select(
    word,
    Female_Count,
    Male_Count,
    Female_Per_1000,
    Male_Per_1000,
    Difference
  )


pro_more_female_display <- pro_more_female %>%
  select(
    word,
    Female_Count,
    Male_Count,
    Female_Per_1000,
    Male_Per_1000,
    Difference
  )


pro_more_male_display <- pro_more_male %>%
  select(
    word,
    Female_Count,
    Male_Count,
    Female_Per_1000,
    Male_Per_1000,
    Difference
  )



# ============================================================
# 26. DISPLAY THE RESULTS
# ============================================================

# College - words more associated with Female questions
view(college_more_female_display)


# College - words more associated with Male questions
college_more_male_display


# Pro - words more associated with Female questions
pro_more_female_display


# Pro - words more associated with Male questions
pro_more_male_display



# ============================================================
# 27. OPTIONAL: OPEN TABLES IN RSTUDIO DATA VIEWER
# ============================================================

# This makes the results easier to inspect.

View(college_more_female_display)

View(college_more_male_display)

View(pro_more_female_display)

View(pro_more_male_display)



# ============================================================
# 28. ROUND NUMBERS FOR CLEANER DISPLAY
# ============================================================

# The frequency values may contain many decimal places.
#
# Round them to 2 decimal places.


college_more_female_display <- college_more_female_display %>%
  mutate(
    across(
      c(Female_Per_1000, Male_Per_1000, Difference),
      ~ round(.x, 2)
    )
  )


college_more_male_display <- college_more_male_display %>%
  mutate(
    across(
      c(Female_Per_1000, Male_Per_1000, Difference),
      ~ round(.x, 2)
    )
  )


pro_more_female_display <- pro_more_female_display %>%
  mutate(
    across(
      c(Female_Per_1000, Male_Per_1000, Difference),
      ~ round(.x, 2)
    )
  )


pro_more_male_display <- pro_more_male_display %>%
  mutate(
    across(
      c(Female_Per_1000, Male_Per_1000, Difference),
      ~ round(.x, 2)
    )
  )


# ============================================================
# 29. VIEW FINAL CLEAN RESULTS
# ============================================================

college_more_female_display
college_more_male_display

pro_more_female_display
pro_more_male_display

# ============================================================
# 30. CREATE BIGRAMS
# ============================================================

# PURPOSE:
#
# So far, we analyzed individual words (unigrams).
#
# Now we analyze BIGRAMS.
#
# A bigram is a sequence of TWO consecutive words.
#
# Example:
#
# "How do you feel about the game"
#
# becomes:
#
# how do
# do you
# you feel
# feel about
# about the
# the game
#
#
# Bigrams give us more context than individual words.
#
# This can help identify topics and phrases that appear
# frequently in questions asked to male and female
# interviewees.


question_bigrams <- all_data %>%
  unnest_tokens(
    output = bigram,
    input = Question,
    token = "ngrams",
    n = 2
  )


# Check the first 20 bigrams

question_bigrams %>%
  select(
    ID,
    League,
    Gender,
    bigram
  ) %>%
  head(20)


# ============================================================
# 31. SEPARATE EACH BIGRAM INTO TWO WORDS
# ============================================================

# Each bigram currently looks like:
#
# "national championship"
# "head coach"
# "the game"
# "your team"
#
#
# We temporarily separate the bigram into:
#
# word1
# word2
#
# This allows us to identify whether either word is
# a stop word.


bigrams_separated <- question_bigrams %>%
  separate(
    bigram,
    into = c("word1", "word2"),
    sep = " ",
    remove = FALSE
  )


# Check the result

bigrams_separated %>%
  select(
    League,
    Gender,
    bigram,
    word1,
    word2
  ) %>%
  head(20)



# ============================================================
# 32. REMOVE BIGRAMS CONTAINING STOP WORDS
# ============================================================

# Stop words include common words such as:
#
# the
# a
# an
# and
# of
# to
#
#
# For this first bigram analysis, we are interested mainly
# in CONTENT phrases.
#
# Examples we might want to retain:
#
# national championship
# head coach
# regular season
# basketball team
#
#
# We remove a bigram if word1 OR word2 is a standard
# stop word.


bigrams_clean <- bigrams_separated %>%
  filter(
    !word1 %in% stop_words$word,
    !word2 %in% stop_words$word
  )


# Check cleaned bigrams

bigrams_clean %>%
  select(
    ID,
    League,
    Gender,
    bigram
  ) %>%
  head(20)



# ============================================================
# IMPORTANT NOTE
# ============================================================

# DO NOT delete question_bigrams.
#
# question_bigrams contains ALL bigrams.
#
# bigrams_clean contains bigrams after stop-word removal.
#
#
# We need both.
#
# Later, we will specifically analyze QUESTION FRAMING.
#
# Phrases such as:
#
# how do
# do you
# you feel
# your family
# your team
# what did
#
# may be extremely important for studying whether reporters
# frame questions differently for male and female interviewees.
#
# Standard stop-word removal may remove these phrases.
#
# Therefore:
#
# question_bigrams = framing analysis
#
# bigrams_clean = content/topic analysis



# ============================================================
# 33. COUNT BIGRAMS BY GROUP
# ============================================================

# Count how many times each bigram occurs separately for:
#
# College Female
# College Male
# Pro Female
# Pro Male


bigram_counts <- bigrams_clean %>%
  count(
    League,
    Gender,
    bigram,
    sort = TRUE
  )


# Display results

bigram_counts



# ============================================================
# HOW TO READ bigram_counts
# ============================================================

# Example:
#
# League     Gender     bigram                  n
# ------------------------------------------------
# College    Female     national championship   15
# College    Female     head coach              12
# College    Male       regular season          18
#
#
# n = raw number of times the bigram appears.
#
#
# IMPORTANT:
#
# Just like our individual-word analysis, we should NOT
# directly compare raw counts.
#
# The four groups contain different amounts of text.
#
# Therefore, we calculate relative bigram frequencies.



# ============================================================
# 34. CALCULATE RELATIVE BIGRAM FREQUENCY
# ============================================================

# Calculate how frequently each bigram occurs within
# its own group.
#
#
# We report frequency per 1,000 CLEANED bigrams.
#
#
# Example:
#
# Suppose College Female contains 2,000 cleaned bigrams.
#
# "national championship" occurs 20 times.
#
# 20 / 2000 = 0.01
#
# 0.01 * 1000 = 10
#
#
# Interpretation:
#
# "national championship" occurs approximately
# 10 times per 1,000 cleaned bigrams.


bigram_frequency <- bigram_counts %>%
  
  group_by(
    League,
    Gender
  ) %>%
  
  mutate(
    
    # Total number of cleaned bigram tokens in this group
    
    Total_Bigrams = sum(n),
    
    
    # Proportion represented by this bigram
    
    Proportion = n / Total_Bigrams,
    
    
    # Frequency per 1,000 cleaned bigrams
    
    Per_1000_Bigrams = Proportion * 1000
  ) %>%
  
  ungroup()


# Display

bigram_frequency



# ============================================================
# 35. FIND TOP 15 BIGRAMS FOR EACH GROUP
# ============================================================

# Find the 15 most frequent content bigrams separately for:
#
# College Female
# College Male
# Pro Female
# Pro Male


top_bigrams <- bigram_frequency %>%
  
  group_by(
    League,
    Gender
  ) %>%
  
  slice_max(
    order_by = Per_1000_Bigrams,
    n = 15,
    with_ties = FALSE
  ) %>%
  
  ungroup() %>%
  
  arrange(
    League,
    Gender,
    desc(Per_1000_Bigrams)
  )


# Display all 60 rows:
#
# 15 bigrams x 4 groups = 60 rows

print(top_bigrams, n = 60)



# ============================================================
# 36. CREATE A SIDE-BY-SIDE DISPLAY
# ============================================================

# Instead of looking at 60 rows vertically, create a table
# where the four groups appear next to each other.
#
#
# The table will look approximately like:
#
# Rank | College Female | College Male | Pro Female | Pro Male
# -------------------------------------------------------------
#  1   | ...            | ...          | ...        | ...
#  2   | ...            | ...          | ...        | ...
#  ...
# 15   | ...            | ...          | ...        | ...


top_bigrams_display <- top_bigrams %>%
  
  # Create four-group variable
  
  mutate(
    Group = paste(League, Gender)
  ) %>%
  
  # Rank bigrams within each group
  
  group_by(Group) %>%
  
  arrange(
    desc(Per_1000_Bigrams)
  ) %>%
  
  mutate(
    Rank = row_number()
  ) %>%
  
  ungroup() %>%
  
  # Keep variables needed for display
  
  select(
    Rank,
    Group,
    bigram
  ) %>%
  
  # Turn groups into separate columns
  
  pivot_wider(
    names_from = Group,
    values_from = bigram
  )


# Display

top_bigrams_display


# Open in RStudio Data Viewer

View(top_bigrams_display)



# ============================================================
# 37. CREATE SIDE-BY-SIDE TABLE WITH FREQUENCY
# ============================================================

# It is better to display not only the bigram but also
# its relative frequency.
#
#
# Example:
#
# national championship (8.32)
#
# means:
#
# 8.32 occurrences per 1,000 cleaned bigrams.


top_bigrams_frequency_display <- top_bigrams %>%
  
  mutate(
    
    Group = paste(League, Gender),
    
    
    # Combine bigram and frequency into one display value
    
    Bigram_Frequency = paste0(
      bigram,
      " (",
      round(Per_1000_Bigrams, 2),
      ")"
    )
  ) %>%
  
  group_by(Group) %>%
  
  arrange(
    desc(Per_1000_Bigrams)
  ) %>%
  
  mutate(
    Rank = row_number()
  ) %>%
  
  ungroup() %>%
  
  select(
    Rank,
    Group,
    Bigram_Frequency
  ) %>%
  
  pivot_wider(
    names_from = Group,
    values_from = Bigram_Frequency
  )


# Open the final table

View(top_bigrams_frequency_display)



# ============================================================
# 38. COMPARE FEMALE VS. MALE BIGRAM FREQUENCIES
# ============================================================

# Now directly compare Female vs. Male within:
#
# College
#
# and
#
# Pro
#
#
# This works similarly to our individual-word comparison.


bigram_gender_comparison <- bigram_frequency %>%
  
  select(
    League,
    Gender,
    bigram,
    n,
    Per_1000_Bigrams
  ) %>%
  
  pivot_wider(
    names_from = Gender,
    values_from = c(n, Per_1000_Bigrams),
    values_fill = 0
  )



# ============================================================
# 39. RENAME THE COLUMNS
# ============================================================

bigram_gender_comparison <- bigram_gender_comparison %>%
  rename(
    Female_Count = n_Female,
    Male_Count = n_Male,
    Female_Per_1000 = Per_1000_Bigrams_Female,
    Male_Per_1000 = Per_1000_Bigrams_Male
  )


bigram_gender_comparison



# ============================================================
# 40. CALCULATE FEMALE - MALE DIFFERENCE
# ============================================================

# Positive Difference:
#
# Bigram is relatively more common in Female questions.
#
#
# Negative Difference:
#
# Bigram is relatively more common in Male questions.


bigram_gender_comparison <- bigram_gender_comparison %>%
  mutate(
    
    Difference = Female_Per_1000 - Male_Per_1000,
    
    # Total number of times the phrase appears across
    # Female + Male within the same League
    
    Total_Count = Female_Count + Male_Count
  )



# ============================================================
# 41. REMOVE VERY RARE BIGRAMS
# ============================================================

# Bigrams naturally occur less frequently than individual
# words.
#
# Therefore, use a slightly lower minimum-frequency threshold.
#
# Here we require the phrase to appear at least 3 times
# across Female + Male within the League.
#
# This is an exploratory threshold and can be changed later.


bigram_gender_filtered <- bigram_gender_comparison %>%
  filter(
    Total_Count >= 3
  )



# ============================================================
# 42. COLLEGE - MORE COMMON IN FEMALE QUESTIONS
# ============================================================

college_bigrams_female <- bigram_gender_filtered %>%
  
  filter(
    League == "College",
    Difference > 0
  ) %>%
  
  arrange(
    desc(Difference)
  ) %>%
  
  slice_head(
    n = 15
  )


college_bigrams_female



# ============================================================
# 43. COLLEGE - MORE COMMON IN MALE QUESTIONS
# ============================================================

college_bigrams_male <- bigram_gender_filtered %>%
  
  filter(
    League == "College",
    Difference < 0
  ) %>%
  
  arrange(
    Difference
  ) %>%
  
  slice_head(
    n = 15
  )


college_bigrams_male



# ============================================================
# 44. PRO - MORE COMMON IN FEMALE QUESTIONS
# ============================================================

pro_bigrams_female <- bigram_gender_filtered %>%
  
  filter(
    League == "Pro",
    Difference > 0
  ) %>%
  
  arrange(
    desc(Difference)
  ) %>%
  
  slice_head(
    n = 15
  )


pro_bigrams_female



# ============================================================
# 45. PRO - MORE COMMON IN MALE QUESTIONS
# ============================================================

pro_bigrams_male <- bigram_gender_filtered %>%
  
  filter(
    League == "Pro",
    Difference < 0
  ) %>%
  
  arrange(
    Difference
  ) %>%
  
  slice_head(
    n = 15
  )


pro_bigrams_male



# ============================================================
# 46. CREATE CLEAN DISPLAY TABLES
# ============================================================

# Keep only the useful variables and round the frequencies
# to two decimal places.


college_bigrams_female_display <- college_bigrams_female %>%
  select(
    bigram,
    Female_Count,
    Male_Count,
    Female_Per_1000,
    Male_Per_1000,
    Difference
  ) %>%
  mutate(
    across(
      c(Female_Per_1000, Male_Per_1000, Difference),
      ~ round(.x, 2)
    )
  )


college_bigrams_male_display <- college_bigrams_male %>%
  select(
    bigram,
    Female_Count,
    Male_Count,
    Female_Per_1000,
    Male_Per_1000,
    Difference
  ) %>%
  mutate(
    across(
      c(Female_Per_1000, Male_Per_1000, Difference),
      ~ round(.x, 2)
    )
  )


pro_bigrams_female_display <- pro_bigrams_female %>%
  select(
    bigram,
    Female_Count,
    Male_Count,
    Female_Per_1000,
    Male_Per_1000,
    Difference
  ) %>%
  mutate(
    across(
      c(Female_Per_1000, Male_Per_1000, Difference),
      ~ round(.x, 2)
    )
  )


pro_bigrams_male_display <- pro_bigrams_male %>%
  select(
    bigram,
    Female_Count,
    Male_Count,
    Female_Per_1000,
    Male_Per_1000,
    Difference
  ) %>%
  mutate(
    across(
      c(Female_Per_1000, Male_Per_1000, Difference),
      ~ round(.x, 2)
    )
  )



# ============================================================
# 47. VIEW FINAL BIGRAM COMPARISONS
# ============================================================

# College Female
View(college_bigrams_female_display)

# College Male
View(college_bigrams_male_display)

# Pro Female
View(pro_bigrams_female_display)

# Pro Male
View(pro_bigrams_male_display)



# ============================================================
# END OF BIGRAM CONTENT ANALYSIS
# ============================================================

# ============================================================
# 48. QUESTION-FRAMING BIGRAM ANALYSIS
# ============================================================

# PURPOSE:
#
# Previously, we analyzed content bigrams after removing
# stop words.
#
# Example content bigrams:
#
# national championship
# head coach
# regular season
#
#
# Now we want to study HOW interviewers frame questions.
#
# For this analysis, stop words are IMPORTANT.
#
# Examples:
#
# how do
# how did
# what do
# what was
# do you
# did you
# you feel
# you think
# your team
# your family
#
#
# Therefore, we use question_bigrams, NOT bigrams_clean.



# ============================================================
# 49. IDENTIFY QUESTION-FRAMING BIGRAMS
# ============================================================

# We will focus on bigrams containing words commonly
# involved in question framing.
#
# These include:
#
# Question words:
# how, what, why, when, where, who, which
#
# Pronouns:
# you, your, yourself
#
# Auxiliary/modal verbs:
# do, did, does, can, could, would, will, were, was,
# are, is, have, has, had
#
#
# We keep a bigram when EITHER word is one of these
# framing words.


framing_words <- c(
  "how",
  "what",
  "why",
  "when",
  "where",
  "who",
  "which",
  "you",
  "your",
  "yourself",
  "do",
  "did",
  "does",
  "can",
  "could",
  "would",
  "will",
  "were",
  "was",
  "are",
  "is",
  "have",
  "has",
  "had"
)



# ============================================================
# 50. SEPARATE ALL BIGRAMS INTO TWO WORDS
# ============================================================

# question_bigrams was created earlier from the original
# Question column.
#
# Each row currently contains something like:
#
# "how do"
# "do you"
# "you feel"
#
#
# Separate each bigram so we can examine both words.


framing_bigrams <- question_bigrams %>%
  
  separate(
    bigram,
    into = c("word1", "word2"),
    sep = " ",
    remove = FALSE
  ) %>%
  
  # Keep the bigram if EITHER word is a framing word
  
  filter(
    word1 %in% framing_words |
      word2 %in% framing_words
  )


# Look at the first 30 results

framing_bigrams %>%
  select(
    ID,
    League,
    Gender,
    bigram,
    word1,
    word2
  ) %>%
  head(30)



# ============================================================
# 51. COUNT QUESTION-FRAMING BIGRAMS
# ============================================================

# Count each framing phrase separately for:
#
# College Female
# College Male
# Pro Female
# Pro Male


framing_counts <- framing_bigrams %>%
  
  count(
    League,
    Gender,
    bigram,
    sort = TRUE
  )


framing_counts



# ============================================================
# 52. CALCULATE TOTAL NUMBER OF FRAMING BIGRAMS
# ============================================================

# The four groups have different amounts of text.
#
# Therefore, raw counts should NOT be directly compared.
#
# We calculate relative frequency instead.


framing_frequency <- framing_counts %>%
  
  group_by(
    League,
    Gender
  ) %>%
  
  mutate(
    
    # Total framing bigrams in this group
    
    Total_Framing_Bigrams = sum(n),
    
    
    # Proportion of all framing bigrams represented
    # by this particular phrase
    
    Proportion = n / Total_Framing_Bigrams,
    
    
    # Frequency per 1,000 framing bigrams
    
    Per_1000_Framing = Proportion * 1000
  ) %>%
  
  ungroup()


framing_frequency



# ============================================================
# 53. FIND TOP 15 FRAMING BIGRAMS FOR EACH GROUP
# ============================================================

# Find the most frequently used framing phrases in:
#
# College Female
# College Male
# Pro Female
# Pro Male


top_framing <- framing_frequency %>%
  
  group_by(
    League,
    Gender
  ) %>%
  
  slice_max(
    order_by = Per_1000_Framing,
    n = 15,
    with_ties = FALSE
  ) %>%
  
  ungroup() %>%
  
  arrange(
    League,
    Gender,
    desc(Per_1000_Framing)
  )


# Print all 60 rows

print(top_framing, n = 60)



# ============================================================
# 54. CREATE SIDE-BY-SIDE TOP-15 TABLE
# ============================================================

# This makes it easier to visually compare:
#
# College Female | College Male | Pro Female | Pro Male


top_framing_display <- top_framing %>%
  
  mutate(
    
    # Create group name
    
    Group = paste(
      League,
      Gender
    ),
    
    
    # Combine phrase and frequency
    #
    # Example:
    #
    # "how do (25.30)"
    
    Framing_Frequency = paste0(
      bigram,
      " (",
      round(Per_1000_Framing, 2),
      ")"
    )
  ) %>%
  
  group_by(Group) %>%
  
  arrange(
    desc(Per_1000_Framing)
  ) %>%
  
  mutate(
    Rank = row_number()
  ) %>%
  
  ungroup() %>%
  
  select(
    Rank,
    Group,
    Framing_Frequency
  ) %>%
  
  pivot_wider(
    names_from = Group,
    values_from = Framing_Frequency
  )


# View the table

View(top_framing_display)



# ============================================================
# 55. DIRECTLY COMPARE FEMALE VS. MALE
# ============================================================

# Now we want to directly compare the same framing phrase
# between Female and Male.
#
#
# Example:
#
#                  Female       Male
#
# "how do"          25.4        17.2
# "your team"       20.1        24.7
#
#
# This makes gender differences much easier to see.


framing_gender_comparison <- framing_frequency %>%
  
  select(
    League,
    Gender,
    bigram,
    n,
    Per_1000_Framing
  ) %>%
  
  pivot_wider(
    
    names_from = Gender,
    
    values_from = c(
      n,
      Per_1000_Framing
    ),
    
    values_fill = 0
  )



# ============================================================
# 56. RENAME COLUMNS
# ============================================================

framing_gender_comparison <- framing_gender_comparison %>%
  
  rename(
    
    Female_Count = n_Female,
    
    Male_Count = n_Male,
    
    Female_Per_1000 = Per_1000_Framing_Female,
    
    Male_Per_1000 = Per_1000_Framing_Male
  )


view(framing_gender_comparison)



# ============================================================
# 57. CALCULATE FEMALE - MALE DIFFERENCE
# ============================================================

# Difference =
#
# Female frequency - Male frequency
#
#
# Positive Difference:
#
# phrase is relatively more common in Female questions
#
#
# Negative Difference:
#
# phrase is relatively more common in Male questions


framing_gender_comparison <- framing_gender_comparison %>%
  
  mutate(
    
    Difference =
      Female_Per_1000 -
      Male_Per_1000,
    
    
    # Number of times the phrase occurs across
    # Female + Male
    
    Total_Count =
      Female_Count +
      Male_Count
  )


framing_gender_comparison



# ============================================================
# 58. REMOVE VERY RARE FRAMING PHRASES
# ============================================================

# We don't want a phrase that appears only once to look
# like an important gender difference.
#
# Require at least 5 occurrences across Female + Male
# within the same League.
#
#
# Example:
#
# Female = 1
# Male = 0
#
# would be removed.
#
#
# Female = 8
# Male = 2
#
# would remain.


framing_gender_filtered <- framing_gender_comparison %>%
  
  filter(
    Total_Count >= 5
  )


framing_gender_filtered



# ============================================================
# 59. COLLEGE:
# FRAMING PHRASES MORE COMMON IN FEMALE QUESTIONS
# ============================================================

college_framing_female <- framing_gender_filtered %>%
  
  filter(
    League == "College",
    Difference > 0
  ) %>%
  
  arrange(
    desc(Difference)
  ) %>%
  
  slice_head(
    n = 15
  )


college_framing_female



# ============================================================
# 60. COLLEGE:
# FRAMING PHRASES MORE COMMON IN MALE QUESTIONS
# ============================================================

college_framing_male <- framing_gender_filtered %>%
  
  filter(
    League == "College",
    Difference < 0
  ) %>%
  
  arrange(
    Difference
  ) %>%
  
  slice_head(
    n = 15
  )


college_framing_male



# ============================================================
# 61. PRO:
# FRAMING PHRASES MORE COMMON IN FEMALE QUESTIONS
# ============================================================

pro_framing_female <- framing_gender_filtered %>%
  
  filter(
    League == "Pro",
    Difference > 0
  ) %>%
  
  arrange(
    desc(Difference)
  ) %>%
  
  slice_head(
    n = 15
  )


pro_framing_female



# ============================================================
# 62. PRO:
# FRAMING PHRASES MORE COMMON IN MALE QUESTIONS
# ============================================================

pro_framing_male <- framing_gender_filtered %>%
  
  filter(
    League == "Pro",
    Difference < 0
  ) %>%
  
  arrange(
    Difference
  ) %>%
  
  slice_head(
    n = 15
  )


pro_framing_male



# ============================================================
# 63. CREATE CLEAN DISPLAY TABLES
# ============================================================

college_framing_female_display <- college_framing_female %>%
  
  select(
    bigram,
    Female_Count,
    Male_Count,
    Female_Per_1000,
    Male_Per_1000,
    Difference
  ) %>%
  
  mutate(
    across(
      c(
        Female_Per_1000,
        Male_Per_1000,
        Difference
      ),
      ~ round(.x, 2)
    )
  )



college_framing_male_display <- college_framing_male %>%
  
  select(
    bigram,
    Female_Count,
    Male_Count,
    Female_Per_1000,
    Male_Per_1000,
    Difference
  ) %>%
  
  mutate(
    across(
      c(
        Female_Per_1000,
        Male_Per_1000,
        Difference
      ),
      ~ round(.x, 2)
    )
  )



pro_framing_female_display <- pro_framing_female %>%
  
  select(
    bigram,
    Female_Count,
    Male_Count,
    Female_Per_1000,
    Male_Per_1000,
    Difference
  ) %>%
  
  mutate(
    across(
      c(
        Female_Per_1000,
        Male_Per_1000,
        Difference
      ),
      ~ round(.x, 2)
    )
  )



pro_framing_male_display <- pro_framing_male %>%
  
  select(
    bigram,
    Female_Count,
    Male_Count,
    Female_Per_1000,
    Male_Per_1000,
    Difference
  ) %>%
  
  mutate(
    across(
      c(
        Female_Per_1000,
        Male_Per_1000,
        Difference
      ),
      ~ round(.x, 2)
    )
  )



# ============================================================
# 64. VIEW THE FINAL RESULTS
# ============================================================

# College:
# framing phrases relatively more common in Female questions

View(college_framing_female_display)


# College:
# framing phrases relatively more common in Male questions

View(college_framing_male_display)


# Pro:
# framing phrases relatively more common in Female questions

View(pro_framing_female_display)


# Pro:
# framing phrases relatively more common in Male questions

View(pro_framing_male_display)



# ============================================================
# 65. PRINT RESULTS IN CONSOLE
# ============================================================

college_framing_female_display

college_framing_male_display

pro_framing_female_display

pro_framing_male_display