library(ggplot2)
library(tidyverse)
library(dplyr)
library(corrplot)



getwd()
setwd("/Users/martinsenekowitsch/Documents/FH/Statistik/Project")
dir()
yt_raw <- read.csv("Global_YouTube_Statistics.csv", fileEncoding = "latin1")

head(yt_raw)

# Clean up data
yt_raw <- yt_raw[yt_raw$video.views != 0, ]
yt_raw <- yt_raw[yt_raw$highest_yearly_earnings !=0, ]
yt_raw <- yt_raw[yt_raw$Population !="NaN", ]
colnames(yt_raw)[colnames(yt_raw) == "video.views"] <- "video_views"

# Create new df with useful columns
yt <- yt_raw[c("rank", "Youtuber", "subscribers", "video_views", "category",
               "uploads", "Country", "lowest_yearly_earnings", "highest_yearly_earnings", 
               "created_year", "Population")]

# Most subscribed channels
most_subs <- yt[order(yt$subscribers, decreasing=TRUE), ]
top_ten_subs <- head(most_subs, 20)

plt01 <- ggplot(top_ten_subs, aes(x = reorder(Youtuber, -subscribers), y = subscribers))
plt01 <- plt01 + geom_bar(stat="identity", fill="#FF0000")
plt01 <- plt01 + theme(plot.title = element_text(size = 12, face="bold", hjust = 0.5))
plt01 <- plt01 + ggtitle("Most subscribed Youtube channels") + labs(x="Youtubers", y="Subscribers")
plt01 <- plt01 + theme(axis.text.x = element_text(angle = 45, hjust = 1))
plt01

# Most viewed channels
most_view <- yt[order(yt$video_views, decreasing=TRUE), ]
top_ten_subs <- head(most_view, 20)

plt02 <- ggplot(top_ten_subs, aes(x = reorder(Youtuber, -video_views), y = video_views))
plt02 <- plt02 + geom_bar(stat="identity", fill="#FF0000")
plt02 <- plt02 + theme(plot.title = element_text(size = 12, face="bold", hjust = 0.5))
plt02 <- plt02 + ggtitle("Most viewed Youtube channels") + labs(x="Youtubers", y="Views")
plt02 <- plt02 + theme(axis.text.x = element_text(angle = 45, hjust = 1))
plt02

grid.arrange(plt01, plt02, ncol = 2)


# Is the difference significant??


# Correlation analysis
cor_data <- select(yt, subscribers, video_views, uploads, created_year, Population, 
                   lowest_yearly_earnings, highest_yearly_earnings)
cor_data <- na.omit((cor_data))
cor_matrix <- cor(cor_data)
cor_matrix
# -> subscribers and video views are correlated
# -> subscribers and uploads are not
# -> video views and uploads are also not

# Visualize the correlation matrix
corrplot(cor_matrix, method = "color", type = "upper", 
         tl.col = "black", tl.cex = 0.8, 
         addCoef.col = "white", number.cex = 0.7)

cor_test <- cor.test(yt$video_views, yt$subscribers)
print(cor_test)


# Regression analysis, how many subscribers per views
model <- lm(video_views ~ subscribers, data = yt)
summary(model)

plot(yt$subscribers, yt$video_views, main = "Correlation between Video Views and Subscribers",
     xlab = "Subscribers", 
     ylab = "Video Views", 
     pch = 19, col="#FF0000")
# Adds the regression line to the plot
abline(model, col = "blue")  

# Add formula to the plot
coeffs <- coef(model)
formula <- paste0("y = ", round(coeffs[2], 2), "x + ", round(coeffs[1], 2))
legend("topleft", legend = formula, col = "blue", lwd = 2, bty = "n")

# The model is significant overall (p-value < 0.001).
# subscribers is a highly significant predictor of video_views.
# For every additional subscriber, the predicted video_views increases by approximately 708.7.
# The model explains about 68% of the variability in video_views. While this is a good fit, there is still some unexplained variability (residual standard error is large).

# Update the regression model
model <- lm(video_views ~ subscribers + highest_yearly_earnings + category, data = yt)

# View the updated model summary
summary(model)

ggplot(yt, aes(x = subscribers, y = video_views, color = highest_yearly_earnings)) +
  geom_point(size = 2, alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  labs(title = "Subscribers vs Video Views by Category",
       x = "Subscribers",
       y = "Video Views",
       color = "Yearly Earnings") +
  theme_minimal()

# T-test
shapiro.test(yt$video_views)
shapiro.test(yt$subscribers)

# Calculate z-scores for video_views and subscribers
yt$z_video_views <- scale(yt$video_views)
yt$z_subscribers <- scale(yt$subscribers)

z_video_views <- yt$z_video_views
z_subscribers <- yt$z_subscribers

# Check the first few rows of the new columns
head(yt[c("z_video_views", "z_subscribers")])

# Paired wilcox test on z-scores
u_test <- wilcox.test(yt$z_video_views, yt$z_subscribers, paired = TRUE)
print(u_test)


# Countries with most channels in top 1000
top_countries <- count(yt, Country)
top_countries <- top_countries[order(top_countries$n, decreasing = TRUE), ]
top_countries

plt03 <- ggplot(head(top_countries, 10), aes(x = reorder(Country, -n), y = n))
plt03 <- plt03 + geom_bar(stat="identity", fill="#FF0000")
plt03 <- plt03 + theme(plot.title = element_text(size = 12, face="bold", hjust = 0.5))
plt03 <- plt03 + ggtitle("Countries with most Youtubers in top 1000") + labs(x="Country", y="Youtubers in top 1000")
plt03 <- plt03 + theme(axis.text.x = element_text(angle = 45, hjust = 1))
plt03

# Countries with most youtubers in top 1000 per inhabitant
inhabitants <- yt[c("Country", "Population")]
inhabitants <- distinct(inhabitants, Country, .keep_all = TRUE)


per_inhab <- merge(top_countries, inhabitants, by = "Country")
per_inhab$by_pop <- NA
per_inhab$by_pop <- per_inhab$n / per_inhab$Population *1000000
per_inhab <- per_inhab[order(per_inhab$by_pop, decreasing = TRUE), ]

plt04 <- ggplot(head(per_inhab, 10), aes(x = reorder(Country, -by_pop), y = by_pop))
plt04 <- plt04 + geom_bar(stat="identity", fill="#FF0000")
plt04 <- plt04 + theme(plot.title = element_text(size = 12, face="bold", hjust = 0.5))
plt04 <- plt04 + ggtitle("Countries with Youtubers in top 1000 per 1M inhabitant") + labs(x="Country", y="Youtubers in top 1000 by 1M inhabitant")
plt04 <- plt04 + theme(axis.text.x = element_text(angle = 45, hjust = 1))
plt04

grid.arrange(plt03, plt04, ncol = 2)


# Are Barbados and Samoa outliers?
per_1M <- per_inhab$by_pop
names(per_1M) <- per_inhab$Country  # Assign country names as labels
summary(per_1M)

# Compute boxplot stats
box_stats <- boxplot.stats(per_1M)

# Create the boxplot
boxplot(per_1M, main="Youtubers per 1M inhabitants", ylab="Youtubers by 1M population", col="red")

# Identify the indices of the outliers
outlier_indices <- which(per_1M %in% box_stats$out)

# Add labels to the outliers
text(
  x = rep(1, length(box_stats$out)),  # X-coordinate for text (aligned with the boxplot position)
  y = box_stats$out,                  # Y-coordinate for text (outlier values)
  labels = names(per_1M)[outlier_indices],  # Labels (country names)
  pos = 4,                            # Position of labels (4 = to the right)
  col = "blue"                        # Color of the labels
)


# Years active, average earnings per year
current_y <- 2023
yt$years_active <- current_y - yt$created_year
yt$per_year_earnings <- (((yt$lowest_yearly_earnings + yt$highest_yearly_earnings) / 2))
earnings <- yt[, c("Youtuber", "lowest_yearly_earnings", "highest_yearly_earnings", "per_year_earnings")]
most_earning <- earnings[order(earnings$per_year_earnings, decreasing = TRUE), ]
plt09 <- ggplot(head(most_earning, 20), aes(x = reorder(Youtuber, -per_year_earnings), y = per_year_earnings))
plt09 <- plt09 + geom_bar(stat="identity", fill="#FF0000")
plt09 <- plt09 + theme(plot.title = element_text(size = 12, face="bold", hjust = 0.5))
plt09 <- plt09 + ggtitle("Most earning Youtubers") + labs(x="Youtuber", y="Earnings in 2023 ($)")
plt09 <- plt09 + theme(axis.text.x = element_text(angle = 45, hjust = 1))
plt09


# So far most earned youtuber
yt$total_earned <- yt$years_active * yt$per_year_earnings
earnings <- yt[, c("Youtuber", "lowest_yearly_earnings", "highest_yearly_earnings", "per_year_earnings", "total_earned")]
most_sofar <- earnings[order(earnings$total_earned, decreasing = TRUE), ]
plt05 <- ggplot(head(most_sofar, 20), aes(x = reorder(Youtuber, -total_earned), y = total_earned))
plt05 <- plt05 + geom_bar(stat="identity", fill="#FF0000")
plt05 <- plt05 + theme(plot.title = element_text(size = 12, face="bold", hjust = 0.5))
plt05 <- plt05 + ggtitle("Total earned by 2023") + labs(x="Youtuber", y="Total amount earned ($)")
plt05 <- plt05 + theme(axis.text.x = element_text(angle = 45, hjust = 1))
plt05

grid.arrange(plt09, plt05, ncol = 2)


model <- lm(yt$subscribers ~ yt$per_year_earnings)
summary(model)

plot(yt$per_year_earnings, yt$subscribers,
     main = "Subscribers vs. Yearly Earnings",
     xlab = "Yearly Earnings",
     ylab = "Subscribers",
     col = "blue", pch = 16)
abline(lm(yt$subscribers ~ yt$per_year_earnings), col = "#FF0000", lwd = 2)


# Earnings per sub
earnings <- yt[, c("Youtuber", "lowest_yearly_earnings", "highest_yearly_earnings", "per_year_earnings", "total_earned", 
                   "category", "subscribers")]
earnings <- earnings[earnings$category !="nan", ]
earnings$earnings_per_subscriber <- earnings$per_year_earnings / earnings$subscribers
# Group by category and calculate average earnings per subscriber
category_earnings <- aggregate(earnings$earnings_per_subscriber ~ earnings$category, data = earnings, FUN = mean)
colnames(category_earnings) <- c("category", "avg_earnings_per_subscriber")
category_earnings <- category_earnings[order(-category_earnings$avg_earnings_per_subscriber), ]
category_earnings

plt07 <- ggplot(category_earnings, aes(x = reorder(category, -avg_earnings_per_subscriber), y = avg_earnings_per_subscriber))
plt07 <- plt07 + geom_bar(stat="identity", fill="#FF0000")
plt07 <- plt07 + theme(plot.title = element_text(size = 12, face="bold", hjust = 0.5))
plt07 <- plt07 + ggtitle("Highest paying Categories") + labs(x="Category", y="Average earning per subscriber")
plt07 <- plt07 + theme(axis.text.x = element_text(angle = 45, hjust = 1))
plt07

# Had help with this part from ChatGPT
# Split the data by category
by_cat <- split(earnings, earnings$category)
by_cat
# Calculate mean and standard deviation for each category
cat_stats <- lapply(by_cat, function(df) {
  mean_earnings <- mean(df$earnings_per_subscriber)
  sd_earnings <- sd(df$earnings_per_subscriber)
  data.frame(mean = mean_earnings, sd = sd_earnings)
})
# Combine results into a single data frame
cat_stats_df <- do.call(rbind, cat_stats)
cat_stats_df <- cbind(category = rownames(cat_stats_df), cat_stats_df)
rownames(cat_stats_df) <- NULL
cat_stats_df

plt08 <- ggplot(cat_stats_df, aes(x = reorder(category, -mean), y = mean))
plt08 <- plt08 + geom_bar(stat="identity", fill="#FF0000")
plt08 <- plt08 + geom_errorbar(aes(ymin = mean - sd, ymax = mean + sd), width = 0.2)
plt08 <- plt08 + theme(plot.title = element_text(size = 12, face="bold", hjust = 0.5))
plt08 <- plt08 + ggtitle("Highest paying Categories") + labs(x="Category", y="Average earning per subscriber ($)")
plt08 <- plt08 + theme(axis.text.x = element_text(angle = 45, hjust = 1))
plt08

model <- lm(formula = earnings_per_subscriber ~ category, data = earnings)
summary(model)

shapiro.test(earnings$earnings_per_subscriber)

result <- kruskal.test(earnings_per_subscriber ~ category, data = earnings)
print(result)

