library(SentimentAnalysis)
library(RedditExtractoR)
IndiaNewsThreads <- find_thread_urls(subreddit="indianews", sort_by="new", period = "month")
IndiaNewsComments <- get_thread_content(IndiaNewsThreads$url)

IndiaNewsThreads$title <- iconv(IndiaNewsThreads$title, from = "UTF-8", to = "UTF-8", sub = "")
IndiaNewsThreads$text <- iconv(IndiaNewsThreads$text, from = "UTF-8", to = "UTF-8", sub = "")
keywords <- c(
  "BJP", "Congress", "INC",
  "Modi", "Narendra Modi", "NaMo", "Amit Shah", "Yogi Adityanath", "Jaishankar", 
  "Gadkari", "Rahul Gandhi", "RaGa", "Priyanka Gandhi", "Kharge",
  "Government of India", "GoI", "Parliament", "Lok Sabha", "Rajya Sabha", 
  "Election Commission", "ECI", "Supreme Court", "SC", "High Court",
  "Election", "Polls", "Vote", "Budget", "Reservation", "Caste Census", 
  "Manipur", "Farmers Protest", "Electoral Bonds", "UCC", "CAA", "NRC", 
  "Article 370", "Ram Mandir", "Ayodhya", "Inflation", "Unemployment", 
  "GDP", "Economy", "Adani", "Ambani",
  "Bhakts", "Andhbhakt", "Liberals", "Libtard", "Leftist", "Right Wing", 
  "RW", "LW", "Sanghi", "Pappu", "Feku", "Godi Media", "Lutyens")
pattern <- paste(keywords, collapse = "|")
political_news <- IndiaNewsThreads |>
  subset(
    grepl(pattern, title, ignore.case = TRUE) | 
      grepl(pattern, text, ignore.case = TRUE)
  )

bjp_keywords <- "Modi|BJP|Shah|Yogi|Hindutva|NDA|Amit|Shah|Jaishankar|Nirmala|Sitaraman|NDA"
congress_keywords <- "Rahul|Congress|Gandhi|INC|Kharge|I.N.D.I.A|Priyanka|Sonia|Indira"

IndiaNewsComments$comments$comment <- iconv(IndiaNewsComments$comments$comment, from = "UTF-8", to = "UTF-8", sub = "")
comments_data <- IndiaNewsComments$comments
comments_labeled <- merge(comments_data, 
                          political_news[, c("url", "party_focus")], 
                          by = "url")
final_news_data <- subset(political_news, party_focus != "General_Political")
final_comments_data <- subset(comments_labeled, party_focus != "General_Political")

library(syuzhet)

# --- ANALYSIS 1: NEWS THREAD SENTIMENT ---
# Calculate sentiment for the thread titles
final_news_data$sentiment_score <- get_sentiment(final_news_data$title, method = "afinn")

# Calculate the average sentiment per party
news_result <- aggregate(sentiment_score ~ party_focus, 
                         data = final_news_data, 
                         FUN = mean)
print("News Headline Sentiment:")
print(news_result)

# --- B. USER COMMENTS (The "Public" Sentiment) ---
# Calculate sentiment for comments
final_comments_data$sentiment_score <- get_sentiment(final_comments_data$comment, method = "afinn")

# Calculate the average sentiment per party
comment_result <- aggregate(sentiment_score ~ party_focus, 
                            data = final_comments_data, 
                            FUN = mean)
print("User Comment Sentiment:")
print(comment_result)

# Compare the spread of sentiment between parties
boxplot(sentiment_score ~ party_focus, 
        data = final_comments_data,
        col = c("orange", "blue"),    # BJP = Orange, Congress = Blue
        main = "Sentiment Distribution: BJP vs Congress",
        xlab = "Party",
        ylab = "Sentiment Score (Syuzhet)",
        border = "darkgrey",
        pch = 20) # Makes outlier dots small and neat
#VIOLIN PLOT 1
#1. Retrieving data
bjp_scores <- subset(final_comments_data, party_focus == "BJP")$sentiment_score
cong_scores <- subset(final_comments_data, party_focus == "Congress")$sentiment_score

# 2. Calculate density curves
d_bjp <- density(bjp_scores, na.rm = TRUE)
d_cong <- density(cong_scores, na.rm = TRUE)

# 3. Plot the first curve (BJP)
plot(d_bjp, 
     col = "orange", 
     lwd = 3,           # Line width
     main = "Sentiment Density Comparison (User Comments)",
     xlab = "Sentiment Score",
     ylab = "Density",
     xlim = c(-5, 5))   # Zoom in on the relevant range

# 4. Add the second curve (Congress)
lines(d_cong, col = "blue", lwd = 3)

# 5. Add a legend so we know which is which
legend("topright", 
       legend = c("BJP", "Congress"), 
       col = c("orange", "blue"), 
       lwd = 3)
# VIOLIN PLOT 2
#1. Retrieving data
bjp_scores <- subset(final_news_data, party_focus == "BJP")$sentiment_score
cong_scores <- subset(final_news_data, party_focus == "Congress")$sentiment_score

# 2. Calculate density curves
d_bjp <- density(bjp_scores, na.rm = TRUE)
d_cong <- density(cong_scores, na.rm = TRUE)

# 3. Plot the first curve (BJP)
plot(d_bjp, 
     col = "orange", 
     lwd = 3,           # Line width
     main = "Sentiment Density Comparison (Headlines)",
     xlab = "Sentiment Score",
     ylab = "Density",
     xlim = c(-5, 5))   # Zoom in on the relevant range

# 4. Add the second curve (Congress)
lines(d_cong, col = "blue", lwd = 3)

# 5. Add a legend so we know which is which
legend("topright", 
       legend = c("BJP", "Congress"), 
       col = c("orange", "blue"), 
       lwd = 3)


#Tracking Sentiment Over Time
# 1. Convert the date column (The critical fix)
# %Y = 2024 (4 digits), %m = 05 (Month), %d = 14 (Day)
final_comments_data$date_clean <- as.Date(final_comments_data$date, format = "%Y-%m-%d")

# 2. Aggregate sentiment by Date and Party
# This takes the average sentiment for "BJP" and "Congress" for every single day
daily_sentiment <- aggregate(sentiment_score ~ date_clean + party_focus, 
                             data = final_news_data, 
                             FUN = mean)

# 3. Set up the Plot
# We calculate the range (min and max) so the y-axis fits all the data points
y_limits <- range(daily_sentiment$sentiment_score)

plot(daily_sentiment$date_clean, daily_sentiment$sentiment_score, 
     type = "n",  # "n" means empty canvas (we draw lines next)
     main = "Daily Sentiment Trends: BJP vs Congress",
     xlab = "Date",
     ylab = "Average Sentiment Score",
     ylim = y_limits)

# 4. Draw the Lines
# Orange Line for BJP
bjp_data <- subset(daily_sentiment, party_focus == "BJP")
lines(bjp_data$date_clean, bjp_data$sentiment_score, 
      col = "orange", lwd = 2, type = "b", pch = 19)

# Blue Line for Congress
cong_data <- subset(daily_sentiment, party_focus == "Congress")
lines(cong_data$date_clean, cong_data$sentiment_score, 
      col = "blue", lwd = 2, type = "b", pch = 19)

# 5. Add the Legend
legend("topleft", 
       legend = c("BJP", "Congress"), 
       col = c("orange", "blue"), 
       lwd = 2, lty = 1, pch = 19)

#Line Fitting
# 1. Setup the Canvas
# Calculate range for y-axis
y_limits <- range(daily_sentiment$sentiment_score)

plot(daily_sentiment$date_clean, daily_sentiment$sentiment_score, 
     type = "n", 
     main = "Sentiment Trends with Regression Lines",
     xlab = "Date",
     ylab = "Average Sentiment Score",
     ylim = y_limits)

# --- BJP (Orange) ---
bjp_data <- subset(daily_sentiment, party_focus == "BJP")

# Plot the daily jagged line
lines(bjp_data$date_clean, bjp_data$sentiment_score, 
      col = "orange", type = "l", lwd = 1.5) # Thin line for daily data

# Calculate and Plot the Trend Line (Linear Regression)
if (nrow(bjp_data) > 1) {
  model_bjp <- lm(sentiment_score ~ date_clean, data = bjp_data)
  abline(model_bjp, col = "darkorange", lwd = 3, lty = 1) # Thick line for trend
}

# --- Congress (Blue) ---
cong_data <- subset(daily_sentiment, party_focus == "Congress")

# Plot the daily jagged line
lines(cong_data$date_clean, cong_data$sentiment_score, 
      col = "lightblue", type = "l", lwd = 1.5) # Thin line for daily data

# Calculate and Plot the Trend Line
if (nrow(cong_data) > 1) {
  model_cong <- lm(sentiment_score ~ date_clean, data = cong_data)
  abline(model_cong, col = "blue", lwd = 3, lty = 1) # Thick line for trend
}

# --- Legend ---
legend("topleft", 
       legend = c("BJP Trend", "Congress Trend"), 
       col = c("darkorange", "blue"), 
       lwd = 3, lty = 1)


library(xtable)
print(xtable(final_table), include.rownames = FALSE)

# 1. Calculate the Average Sentiment per Party
# We use aggregate() to find the mean sentiment for BJP and Congress
party_means <- aggregate(sentiment_score ~ party_focus, 
                         data = final_news_data, # Switch to 'final_comments_data' if you want comments
                         FUN = mean)

# 2. Create the Bar Plot
# We assign the plot to 'bp' to capture the X-coordinates for the labels
y_limits <- c(min(party_means$sentiment_score) - 0.5, max(party_means$sentiment_score) + 0.5)

bp <- barplot(party_means$sentiment_score,
              names.arg = party_means$party_focus,
              col = c("orange", "blue", "grey"), # BJP = Orange, Congress = Blue
              main = "Average Political Sentiment (News Headlines)",
              ylab = "Mean Sentiment Score (Syuzhet)",
              ylim = y_limits,
              border = "black")

# 3. Add the Data Labels on top of the bars
text(x = bp, 
     y = party_means$sentiment_score, 
     labels = round(party_means$sentiment_score, 2), 
     pos = 3,  # 3 means "Above" the bar
     cex = 1.2, 
     font = 2) # Bold font

# 4. Draw a reference line at 0 (Neutral)
abline(h = 0, lwd = 1)

# Extract scores for easy access
bjp_score <- party_means$sentiment_score[party_means$party_focus == "BJP"]
cong_score <- party_means$sentiment_score[party_means$party_focus == "Congress"]

# Determine who is higher
winner <- ifelse(bjp_score > cong_score, "BJP", "Congress")
loser <- ifelse(bjp_score > cong_score, "Congress", "BJP")
higher_val <- round(max(bjp_score, cong_score), 2)
lower_val <- round(min(bjp_score, cong_score), 2)

# Construct the observation sentence
observation <- paste0("Observation: \"", winner, " had a slightly higher positive sentiment average (", 
                      higher_val, ") compared to ", loser, " (", lower_val, ").\"")

# Print it to the console
print(observation)