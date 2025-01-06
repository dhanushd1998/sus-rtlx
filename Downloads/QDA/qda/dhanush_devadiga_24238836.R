#sets the working directory
setwd('/cloud/project')

#Loads the csv file to 'susRtlx_score' variable for further analysis
susRtlx_score = read.csv ('SusRtlx.csv')

#explores the data, before analysis
summary(susRtlx_score)

#Views/Displays a few initial data values 
head(susRtlx_score)

#Views/Displays a few last data values 
tail(susRtlx_score)

#DATA CLEANING
# checks for null values 
#Nested two functions: any(is.na())
# 1. any(): Checks for any values that satisfies the inner condition and returns TRUE if satisfied.
# 2. is.na(): Checks for missing / null values and returns TRUE if satisfied

any(is.na(susRtlx_score)) #returns FALSE; No missing values
susRtlx_score$ID = NULL

# As per SUS & RTLX Scale, we know that, the range for SUS should fall [0 - 100] and [0 - 126] respectively. So anything outside this range should be an Abnormal value.
# which() method helps us to define the row in which the given condition satisfies
abnormal_rows = which(susRtlx_score$SUS.Score < 0 | susRtlx_score$SUS.Score > 100 | susRtlx_score$RTLX.Score < 0 | susRtlx_score$RTLX.Score > 126)

# Remove the abnormal value rows
susRtlx_score.clean = susRtlx_score[-abnormal_rows, ]

# Box plot for SUS & RTLX scores to check for possible outliers
boxplot(susRtlx_score$SUS.Score, ylab='Scores', main='Box plot of SUS Scores')
boxplot(susRtlx_score$RTLX.Score ,ylab='Scores', main='Box plot of RTLX Scores')

# Histogram for SUS & RTLX scores to check for Distribution and Skewness
hist (susRtlx_score.clean$RTLX.Score , main="Histogram of RTLX Scores", xlab='RTLX Scores', breaks=c (0,10, 20,30,40,50,60,70, 80,90,100))
hist (susRtlx_score.clean$SUS.Score, main="Histogram of SUS Scores", xlab='SUS Scores', breaks=c (0,10, 20,30,40,50, 60,70, 80,90,100))

# Descriptive statistical values for the cleaned data
summary(susRtlx_score.clean)

#IQR (Interquartile Range IQR = Q3 - Q1) & S.D (Standard Deviation) values for:

#1. SUS Scores
IQR(susRtlx_score.clean$SUS.Score)
sd(susRtlx_score.clean$SUS.Score)

#2. RTLX Scores
IQR(susRtlx_score.clean$RTLX.Score)
sd(susRtlx_score.clean$RTLX.Score)

# Use ggplot() to plot the scatter plot. 
# Install and use the library 
install.packages('ggplot2')
library(ggplot2)

# The degree of freedom, is highlighted in yellow.

ggplot(susRtlx_score.clean, aes(x = SUS.Score, y = RTLX.Score)) +
  geom_point(color = "blue", size = 1, alpha = 0.8) +
  geom_smooth(method = "lm", color = "red", fill = "lightblue", se = TRUE) +
  labs(title = "Scatter Plot of SUS and RTLX Scores",
       x = "SUS Score",
       y = "RTLX Score") +
  theme_minimal()

# Perform the Pearson's correlation test 
cor.test (susRtlx_score.clean$SUS.Score,susRtlx_score.clean$RTLX.Score)
